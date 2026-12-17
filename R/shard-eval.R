# Worker-side functions -----------------------------------------------------
#
# worker_try(), shard_slice(), shard_cast(), shard_keys(), shard_append(),
# shard_eval(), shard_eval_dual(), and cluster_map_eval() are evaluated on
# mizu workers, so their environments are reset to `globalenv()` in
# `.onLoad()`: a closure enclosed by the multidplyr namespace would make
# every worker load the namespace (or warn under `load_all()`), and misses
# mizu's compact closure codec. They may only use `::`-qualified calls; no
# multidplyr installation is needed on the workers.
#
# worker_try() returns errors as values, giving up mizu's fail-fast: mizu's
# own error transport truncates a condition to the result slot, which loses
# the parent chain. The call is cut to its head because shard_eval() inlines
# the shard into it.

worker_try <- function(.x, .fn, .packages, ...) {
  tryCatch(
    {
      for (pkg in .packages) {
        suppressPackageStartupMessages(library(pkg, character.only = TRUE))
      }
      list(value = .fn(.x, ...))
    },
    error = function(cnd) {
      compact <- function(cnd) {
        cnd$call <- if (rlang::is_call_simple(cnd$call)) cnd$call[1]
        cnd$trace <- NULL
        if (inherits(cnd$parent, "condition")) {
          cnd$parent <- compact(cnd$parent)
        }
        cnd
      }
      structure(list(error = compact(cnd)), class = "multidplyr_worker_error")
    }
  )
}

shard_slice <- function(i, data, rows) {
  vctrs::vec_slice(data, rows[[i]])
}

shard_cast <- function(shard, ptype) {
  vctrs::vec_rbind(shard, .ptype = ptype)
}

shard_keys <- function(shard, ptype) {
  vctrs::vec_unique(vctrs::vec_cast(shard[names(ptype)], ptype))
}

shard_append <- function(i, xs, ys, targets, ptype) {
  pieces <- lapply(seq_along(ys), function(j) {
    vctrs::vec_slice(ys[[j]], which(targets[[j]] == i))
  })
  vctrs::vec_rbind(xs[[i]], !!!pieces, .ptype = ptype)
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
  bindings
) {
  shard <- shards[[i]]
  df <- shard
  if (rowwise) {
    df <- dplyr::rowwise(df, dplyr::all_of(groups))
  } else if (length(groups)) {
    df <- dplyr::group_by(df, !!!rlang::syms(groups), .drop = drop)
  }
  out <- rlang::with_bindings(
    rlang::eval_bare(rlang::call2(verb, df, !!!quos, !!!args, .ns = "dplyr")),
    !!!bindings,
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
    data = fresh,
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
  bindings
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
    data = dplyr::ungroup(out),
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
    bindings = bindings
  )
  res <- collect_map(map)
  shards <- Map(shard_restore, res, .data$shards)
  new_party_df(
    cl,
    shards,
    groups = res[[1]]$groups,
    rowwise = res[[1]]$rowwise,
    drop = res[[1]]$drop,
    owners = result_owners(shards, .data$owners, .data$shards, bindings)
  )
}

shard_restore <- function(res, shard) {
  fresh <- is.na(res$carried)
  cols <- vector("list", length(fresh))
  cols[fresh] <- unclass(res$data)
  cols[!fresh] <- unclass(shard)[res$carried[!fresh]]
  # c() copies the names out of shared memory: a view as the names attribute
  # makes mizu serialise every later result of the shard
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
    bindings = bindings
  )
  res <- collect_map(map)
  shards <- lapply(res, `[[`, "data")
  new_party_df(
    cl,
    shards,
    groups = res[[1]]$groups,
    rowwise = res[[1]]$rowwise,
    drop = res[[1]]$drop,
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

  # share() would store list elements still in shared memory by reference
  result <- partition(unshare(out), .x$cluster, n_shards = length(.x$shards))
  result$drop <- dplyr::group_by_drop_default(out)
  result
}

# mori unlinks a region when the object share() returned is collected, even
# while list elements read back from the workers still refer to it by name
shared_owners <- function(...) {
  owners <- Filter(mori::is_shared, c(list(), ...))
  names(owners) <- vapply(owners, mori::shared_name, character(1))
  owners[!duplicated(names(owners))]
}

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

  # Quosures captured under `load_all()`/testthat chain to the multidplyr
  # namespace, which makes R_Serialize warn "may not be available when loading"
  # at stage time. Real users' quosures chain to the global environment and
  # never trigger it.
  withCallingHandlers(
    mizu::mizu_map(
      pool,
      .x = .x,
      .f = worker_try,
      .fn = .f,
      .packages = cluster_packages(cluster),
      ...
    ),
    warning = function(w) {
      if (
        grepl(
          "may not be available when loading",
          conditionMessage(w),
          fixed = TRUE
        )
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

collect_sliced <- function(map) {
  collect_map(
    map,
    hint = "A column whose class comes from a package needs that package on the workers: see {.fn cluster_library}."
  )
}

collect_map <- function(map, hint = NULL) {
  res <- tryCatch(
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
        cli::cli_abort("Remote computation failed.", parent = e)
      }
      cli::cli_abort("Remote computation failed in shard {idx}.", parent = e)
    }
  )

  failed <- vapply(res, inherits, logical(1), "multidplyr_worker_error")
  if (any(failed)) {
    idx <- which(failed)[[1]]
    cli::cli_abort(
      c("Remote computation failed in shard {idx}.", i = hint),
      parent = res[[idx]]$error
    )
  }
  lapply(res, `[[`, "value")
}
