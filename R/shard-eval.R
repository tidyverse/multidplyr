# Worker-side functions -----------------------------------------------------
#
# worker_eval(), shard_own(), shard_slice(), shard_cast(), shard_keys(),
# shard_append(), shard_eval(), shard_eval_dual(), and cluster_map_eval() are
# evaluated on mizu workers, so their environments are reset to `globalenv()` in
# `.onLoad()`: a closure enclosed by the multidplyr namespace would make
# every worker load the namespace (or warn under `load_all()`), and misses
# mizu's compact closure codec. They may only use `::`-qualified calls; no
# multidplyr installation is needed on the workers.

worker_eval <- function(.x, .fn, .packages, ...) {
  for (pkg in .packages[!sprintf("package:%s", .packages) %in% search()]) {
    suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  }
  .fn(.x, ...)
}

# Each element read from a shared list is a view with its own finalizer: sending
# many small ones back costs far more than a copy, mostly in worker gc
shard_own <- function(data) {
  cols <- unclass(data)
  cols[] <- lapply(cols, function(col) {
    if (is.list(col) && utils::object.size(col) <= 4096 * length(col)) {
      rlang::duplicate(col)
    } else {
      col
    }
  })
  oldClass(cols) <- oldClass(data)
  cols
}

shard_slice <- function(i, data, rows, own) {
  own(vctrs::vec_slice(data, rows[[i]]))
}

shard_cast <- function(shard, ptype, own) {
  own(vctrs::vec_rbind(shard, .ptype = ptype))
}

shard_keys <- function(shard, ptype) {
  vctrs::vec_unique(vctrs::vec_cast(shard[names(ptype)], ptype))
}

shard_append <- function(i, xs, ys, targets, ptype, own) {
  pieces <- lapply(seq_along(ys), function(j) {
    vctrs::vec_slice(ys[[j]], which(targets[[j]] == i))
  })
  own(vctrs::vec_rbind(xs[[i]], !!!pieces, .ptype = ptype))
}

shard_eval <- function(
  i,
  shards,
  groups,
  rowwise,
  drop,
  verb,
  quos,
  args,
  bindings,
  own
) {
  shard <- shards[[i]]
  df <- shard
  if (rowwise) {
    df <- dplyr::rowwise(df, dplyr::all_of(groups))
  } else if (length(groups)) {
    df <- dplyr::group_by(df, !!!rlang::syms(groups), .drop = drop)
  }
  out <- rlang::with_bindings(
    rlang::eval_bare(rlang::call2(
      verb,
      quote(..multidplyr_shard..),
      !!!quos,
      !!!args,
      .ns = "dplyr"
    )),
    !!!bindings,
    ..multidplyr_shard.. = df,
    .env = globalenv()
  )
  data <- dplyr::ungroup(out)
  # Columns the verb passed through untouched are not sent back:
  # shard_restore() takes them from the host's own copy of the shard
  carried <- match(
    vapply(data, rlang::obj_address, character(1)),
    vapply(shard, rlang::obj_address, character(1))
  )
  # No dplyr_reconstruct(): a method can need a carried column (sf). The
  # attributes ride on the frame, as sent alone they can arrive as views
  fresh <- unclass(data)[is.na(carried)]
  attrib <- attributes(data)
  attrib$names <- names(fresh)
  attrib$row.names <- .row_names_info(data, 0L)
  attributes(fresh) <- attrib
  list(
    data = own(fresh),
    names = names(data),
    carried = carried,
    groups = dplyr::group_vars(out),
    rowwise = inherits(out, "rowwise_df"),
    drop = dplyr::group_by_drop_default(out)
  )
}

shard_eval_dual <- function(
  i,
  xs,
  ys,
  groups,
  rowwise,
  drop,
  verb,
  args,
  bindings,
  own
) {
  x <- xs[[i]]
  if (rowwise) {
    x <- dplyr::rowwise(x, dplyr::all_of(groups))
  } else if (length(groups)) {
    x <- dplyr::group_by(x, !!!rlang::syms(groups), .drop = drop)
  }
  y <- if (is.data.frame(ys)) ys else ys[[i]]
  out <- rlang::with_bindings(
    rlang::eval_bare(rlang::call2(verb, x, y, !!!args, .ns = "dplyr")),
    !!!bindings,
    .env = globalenv()
  )
  list(
    data = own(dplyr::ungroup(out)),
    groups = dplyr::group_vars(out),
    rowwise = inherits(out, "rowwise_df"),
    drop = dplyr::group_by_drop_default(out)
  )
}

cluster_map_eval <- function(x, f, args, bindings) {
  rlang::with_bindings(
    rlang::exec(f, x, !!!args),
    !!!bindings,
    .env = globalenv()
  )
}

# Host-side engine ----------------------------------------------------------

shard_call <- function(.data, .verb, dots, ...) {
  cl <- .data$cluster
  bindings <- cluster_bindings(cl)
  map <- pool_map(
    cl,
    .x = seq_along(.data$shards),
    .f = shard_eval,
    shards = .data$shards,
    groups = .data$groups,
    rowwise = .data$rowwise,
    drop = .data$drop,
    verb = .verb,
    quos = dots,
    args = list(...),
    bindings = bindings,
    own = shard_own
  )
  res <- collect_map(map)
  shards <- Map(shard_restore, res, .data$shards)
  meta <- result_meta(res)
  new_party_df(
    cl,
    shards,
    groups = meta$groups,
    rowwise = meta$rowwise,
    drop = meta$drop,
    # Without inherited owners only the returned columns can refer by name
    owners = result_owners(
      if (length(.data$owners)) shards else lapply(res, `[[`, "data"),
      .data$owners,
      .data$shards,
      bindings
    )
  )
}

# c() copies out of shared memory: a view kept here ends up in collect()ed
# results, which then serialise as a reference to its region
result_meta <- function(res) {
  lapply(res[[1]][c("groups", "rowwise", "drop")], c)
}

shard_restore <- function(res, shard) {
  fresh <- is.na(res$carried)
  cols <- vector("list", length(fresh))
  cols[fresh] <- unclass(res$data)
  cols[!fresh] <- unclass(shard)[res$carried[!fresh]]
  # c() copies the names out of shared memory, as in result_meta()
  attrib <- attributes(res$data)
  attrib$names <- c(res$names)
  attrib$row.names <- .row_names_info(res$data, 0L)
  attributes(cols) <- attrib
  cols
}

shard_call_dual <- function(.verb, .x, .y, ...) {
  cl <- .x$cluster
  if (is_party_df(.y)) {
    if (length(.x$shards) != length(.y$shards)) {
      cli::cli_abort(c(
        "`x` and `y` must have the same number of shards.",
        i = "`x` has {length(.x$shards)} shard{?s} and `y` has {length(.y$shards)}.",
        i = "Partition both data frames with the same `n_shards` and grouping."
      ))
    }
    ys <- .y$shards
  } else {
    # A mori-shared local data frame from auto_copy(): every worker maps the
    # same region
    ys <- .y
  }

  bindings <- cluster_bindings(cl)
  map <- pool_map(
    cl,
    .x = seq_along(.x$shards),
    .f = shard_eval_dual,
    xs = .x$shards,
    ys = ys,
    groups = .x$groups,
    rowwise = .x$rowwise,
    drop = .x$drop,
    verb = .verb,
    args = list(...),
    bindings = bindings,
    own = shard_own
  )
  res <- collect_map(map)
  shards <- lapply(res, `[[`, "data")
  meta <- result_meta(res)
  new_party_df(
    cl,
    shards,
    groups = meta$groups,
    rowwise = meta$rowwise,
    drop = meta$drop,
    owners = result_owners(
      shards,
      .x$owners,
      .x$shards,
      if (is_party_df(.y)) c(.y$owners, .y$shards) else list(.y),
      bindings
    )
  )
}

host_call_dual <- function(.verb, .x, .y, ...) {
  x <- bind_shards(.x)
  y <- if (is_party_df(.y)) bind_shards(.y) else .y
  out <- rlang::eval_bare(rlang::call2(.verb, x, y, ..., .ns = "dplyr"))

  result <- partition(out, .x$cluster, n_shards = length(.x$shards))
  result$drop <- dplyr::group_by_drop_default(out)
  result
}

share_snapshot <- function(x) {
  # Re-sharing a view does not keep regions referenced by name alive
  if (needs_materialise(x)) {
    x <- materialise(x)
  }
  mori::share(x)
}

needs_materialise <- function(x) {
  if (mori::is_shared(x) || is.environment(x) || is.function(x)) {
    return(TRUE)
  }
  if (any(vapply(attributes(x), needs_materialise, logical(1)))) {
    return(TRUE)
  }
  # unclass(): as.list() of a POSIXlt or a vctrs record returns the same class
  is.list(x) && any(vapply(unclass(x), needs_materialise, logical(1)))
}

# mori unlinks a region when the object share() returned is collected, even
# while list elements read back from the workers still refer to it by name
shared_owners <- function(...) {
  owners <- c(list(), ...)
  # A shard from shard_restore() is a plain list: its carried columns hold
  # the region, and a later verb can return a reference to one of them
  restored <- vapply(owners, is_restored, logical(1))
  owners <- c(
    owners[!restored],
    unlist(lapply(owners[restored], unclass), recursive = FALSE)
  )
  # No name: not shared, or shared and since modified in place. One view
  # holds its whole region, whose name is the part before the index path
  names(owners) <- sub("\\[.*$", "", vapply(owners, owner_name, character(1)))
  owners[!is.na(names(owners)) & !duplicated(names(owners))]
}

is_restored <- function(x) is.data.frame(x) && !mori::is_shared(x)

owner_name <- function(x) mori::shared_name(x) %||% NA_character_

# Shards can retain by-name references in lists, attributes, and shared columns
result_owners <- function(shards, ...) {
  if (any(vapply(shards, may_refer, logical(1)))) shared_owners(...) else list()
}

may_refer <- function(x) {
  if (is.environment(x) || is.function(x)) {
    return(TRUE)
  }
  if (any(vapply(attributes(x), may_refer, logical(1)))) {
    return(TRUE)
  }
  if (is.data.frame(x)) {
    any(vapply(x, may_refer, logical(1)))
  } else {
    is.list(x) || mori::is_shared(x)
  }
}

workers_alive <- function(pool) {
  mizu::mizu_pool_info(pool)$workers %in% c("live", "claiming")
}

pool_map <- function(cluster, .x, .f, ...) {
  pool <- cluster$pool
  if (!any(workers_alive(pool))) {
    cli::cli_abort(c(
      "Cluster has no live workers.",
      i = "Create a new cluster with {.fn new_cluster}."
    ))
  }

  mizu::mizu_map(
    pool,
    .x = .x,
    .f = worker_eval,
    .fn = .f,
    .packages = cluster_packages(cluster),
    ...
  )
}

collect_sliced <- function(map) {
  collect_map(
    map,
    hint = "A column whose class comes from a package needs that package on the workers: see {.fn cluster_library}."
  )
}

collect_map <- function(map, hint = NULL) {
  tryCatch(
    mizu::mizu_collect(map),
    error = function(e) {
      if (inherits(e, "mizu_error_worker_died")) {
        cli::cli_abort("Worker died while computing shards.", parent = e)
      }
      if (inherits(e, "mizu_error")) {
        cli::cli_abort("Cluster failed while computing shards.", parent = e)
      }
      idx <- e$mizu_map_index
      if (is.null(idx)) {
        cli::cli_abort(c("Remote computation failed.", i = hint), parent = e)
      }
      cli::cli_abort(
        c("Remote computation failed in shard {idx}.", i = hint),
        parent = e
      )
    }
  )
}
