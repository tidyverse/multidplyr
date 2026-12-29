#' Partition data across workers in a cluster
#'
#' Partitioning ensures that all observations in a group end up in the same
#' shard. To keep the shards balanced, `partition()` uses a greedy algorithm
#' that iteratively assigns each group to the shard that currently has the
#' fewest rows.
#'
#' The data is copied once into shared memory (via [mori::share()]) and
#' sliced into shards in parallel on the workers, so it is never copied per
#' worker. The shared copy is released once the shards have been created,
#' unless the data has list-columns: it then stays in shared memory for as
#' long as the `party_df`, or one derived from it, exists.
#'
#' Because the workers do the slicing, a column whose class comes from a
#' package (e.g. an sf geometry or a lubridate period) needs that package on
#' the workers: register it with [cluster_library()] before partitioning.
#'
#' @param data Dataset to partition, typically grouped. When grouped, all
#'   observations in a group will be assigned to the same shard.
#' @param cluster Cluster to use.
#' @param n_shards Number of shards to create. The default creates up to 4
#'   shards per worker so that the pool can balance load dynamically.
#' @returns A [party_df].
#' @export
#' @examples
#' library(dplyr)
#' cl <- default_cluster()
#' cluster_library(cl, "dplyr")
#'
#' mtcars2 <- partition(mtcars, cl)
#' mtcars2 %>% mutate(cyl2 = 2 * cyl)
#' mtcars2 %>% filter(vs == 1)
#' mtcars2 %>% group_by(cyl) %>% summarise(n())
#' mtcars2 %>% select(-cyl)
partition <- function(data, cluster, n_shards = NULL) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  stopifnot(is_cluster(cluster))
  if (is.null(n_shards)) {
    n_shards <- max(1L, min(nrow(data), 4L * length(cluster)))
  } else {
    if (
      !is_scalar_integerish(n_shards, finite = TRUE) ||
        n_shards < 1 ||
        n_shards > .Machine$integer.max
    ) {
      cli::cli_abort("{.arg n_shards} must be a positive whole number.")
    }
    n_shards <- as.integer(n_shards)
  }

  rows <- shard_bins(data, n_shards)
  groups <- dplyr::group_vars(data)
  rowwise <- inherits(data, "rowwise_df")

  # Share once, then slice in parallel on the workers. `shared` must stay
  # alive in this frame until the workers have mapped it.
  shared <- share_snapshot(dplyr::ungroup(data))
  map <- pool_map(
    cluster,
    .x = seq_along(rows),
    .f = shard_slice,
    data = shared,
    rows = rows,
    own = shard_own
  )
  shards <- collect_sliced(map)

  new_party_df(
    cluster,
    shards,
    groups,
    rowwise,
    owners = result_owners(shards, list(shared))
  )
}

# Row-index assignment only: a list of integer vectors, one per shard
shard_bins <- function(data, n_shards) {
  n <- nrow(data)
  if (n == 0L) {
    return(list(integer()))
  }

  if (!dplyr::is_grouped_df(data)) {
    # Contiguous ranges preserve row order on collect()
    n_bins <- min(n, n_shards)
    sizes <- n %/% n_bins + (seq_len(n_bins) <= n %% n_bins)
    ends <- cumsum(sizes)
    return(Map(seq.int, ends - sizes + 1L, ends))
  }

  # Assign each group to the shard with fewest rows so far
  group_id <- dplyr::group_indices(data)
  counts <- tabulate(group_id)
  n_bins <- min(length(counts), n_shards)

  group_bin <- greedy_bins(counts, numeric(n_bins))
  unname(split(seq_along(group_id), group_bin[group_id]))
}

greedy_bins <- function(counts, bin_rows) {
  group_bin <- integer(length(counts))
  for (i in seq_along(counts)) {
    j <- which.min(bin_rows)
    group_bin[[i]] <- j
    bin_rows[[j]] <- bin_rows[[j]] + counts[[i]]
  }
  group_bin
}

# Constructor -------------------------------------------------------------

#' A `party_df` partitioned data frame
#'
#' This S3 class represents a data frame partitioned across a cluster. You
#' can use this constructor if you have already computed the shards yourself
#' (e.g. by reading one file per shard with [cluster_map()]). If not, start
#' with [partition()] instead.
#'
#' The shards are copied once into shared memory (via [mori::share()]), so
#' the workers read them without a copy per verb.
#'
#' Retrieved results may contain shared-memory views; use [materialise()] when
#' you need a private, portable copy.
#'
#' @param cluster A cluster.
#' @param shards A list of data frames, one per shard. All shards must have
#'   the same column names. Grouped and rowwise data frames are ungrouped
#'   and their group variables must agree.
#' @param groups A character vector of grouping variables, applied to every
#'   shard when a verb is evaluated. Defaults to the shards' own grouping.
#' @return An S3 object with class `multidplyr_party_df`.
#' @export
#' @examples
#' # Read one file per shard on the workers, then bind them into a party_df
#' # shards <- cluster_map(cl, files, vroom::vroom)
#' # df <- party_df(cl, shards)
party_df <- function(cluster, shards, groups = character()) {
  stopifnot(is_cluster(cluster))
  if (!is.list(shards) || length(shards) == 0L) {
    cli::cli_abort("{.arg shards} must be a non-empty list of data frames.")
  }
  is_df <- vapply(shards, is.data.frame, logical(1))
  if (!all(is_df)) {
    cli::cli_abort("All elements of {.arg shards} must be data frames.")
  }

  shard_names <- lapply(shards, names)
  if (length(unique(shard_names)) != 1L) {
    cli::cli_abort(
      "All elements of {.arg shards} must have the same column names."
    )
  }

  shard_groups <- unique(lapply(shards, dplyr::group_vars))
  if (length(shard_groups) > 1L) {
    cli::cli_abort(
      "All elements of {.arg shards} must have the same group variables."
    )
  }
  shard_groups <- if (length(shard_groups) == 1L) {
    shard_groups[[1]]
  } else {
    character()
  }
  groups <- groups %||% character()
  if (!is.character(groups) || anyDuplicated(groups) > 0L) {
    cli::cli_abort(
      "{.arg groups} must be a character vector of unique column names."
    )
  }
  groups <- unname(groups)
  if (length(groups) == 0L) {
    groups <- shard_groups
  } else if (length(shard_groups) > 0L && !identical(shard_groups, groups)) {
    cli::cli_abort(
      "{.arg groups} does not match the group variables of {.arg shards}."
    )
  }
  if (!all(groups %in% shard_names[[1]])) {
    cli::cli_abort("All {.arg groups} must be columns of {.arg shards}.")
  }

  is_rowwise <- vapply(shards, inherits, logical(1), "rowwise_df")
  if (any(is_rowwise) && !all(is_rowwise)) {
    cli::cli_abort("All elements of {.arg shards} must be rowwise, or none.")
  }

  drop <- dplyr::group_by_drop_default(shards[[1]])
  shards <- unname(lapply(shards, function(shard) {
    share_snapshot(dplyr::ungroup(shard))
  }))
  new_party_df(
    cluster,
    shards,
    groups,
    rowwise = is_rowwise[[1]],
    drop = drop
  )
}

new_party_df <- function(
  cluster,
  shards,
  groups = character(),
  rowwise = FALSE,
  drop = TRUE,
  owners = list()
) {
  stopifnot(is_cluster(cluster))
  structure(
    list(
      cluster = cluster,
      shards = shards,
      groups = groups,
      rowwise = rowwise,
      drop = drop,
      owners = owners
    ),
    class = "multidplyr_party_df"
  )
}

is_party_df <- function(x) inherits(x, "multidplyr_party_df")

shard_rows <- function(x) {
  vapply(x$shards, nrow, integer(1))
}

# Local metadata ----------------------------------------------------------

#' @importFrom tibble tbl_sum
#' @export
tbl_sum.multidplyr_party_df <- function(x) {
  character()
}

#' @importFrom dplyr tbl_vars
#' @export
tbl_vars.multidplyr_party_df <- function(x) {
  names(x$shards[[1]])
}

#' @importFrom dplyr group_vars
#' @export
group_vars.multidplyr_party_df <- function(x) {
  x$groups
}

#' @export
dim.multidplyr_party_df <- function(x) {
  c(sum(shard_rows(x)), ncol(x$shards[[1]]))
}

#' @importFrom utils head
#' @export
head.multidplyr_party_df <- function(x, n = 6L, ...) {
  regroup(head_rows(x, n), x)
}

head_rows <- function(x, n) {
  if (n < 0L) {
    n <- max(sum(shard_rows(x)) + n, 0L)
  }
  ptype <- shards_ptype(x$shards)
  if (n == 0L) {
    return(ptype)
  }

  pieces <- vector("list", length(x$shards))
  left <- n

  # Slice before binding so a view-backed shard is not materialised whole
  for (i in seq_along(x$shards)) {
    take <- min(left, nrow(x$shards[[i]]))
    if (take > 0) {
      pieces[[i]] <- vctrs::vec_slice(x$shards[[i]], seq_len(take))
      left <- left - take
    }
    if (left == 0) {
      break
    }
  }

  dplyr::bind_rows(ptype, pieces)
}

shards_ptype <- function(shards) {
  vctrs::vec_ptype_common(!!!shards)
}

bind_shards <- function(x) {
  regroup(dplyr::bind_rows(lapply(x$shards, read_strings)), x)
}

# Binding a string view materialises it in place, and every later verb then
# copies it to the workers; a slice reads the strings off the shared pages
read_strings <- function(x) {
  if (is.data.frame(x)) {
    out <- unclass(x)
    out[] <- lapply(out, read_strings)
    oldClass(out) <- oldClass(x)
    out
  } else if (is.character(x)) {
    vctrs::vec_slice(x, seq_len(vctrs::vec_size(x)))
  } else {
    x
  }
}

#' Materialise shared-memory results
#'
#' Results from `collect()`, `pull()`, `head()`, `as.data.frame()`, and
#' [cluster_map()] may contain shared-memory views. They can be used like
#' ordinary R objects in the current session, but are not guaranteed to be
#' copied out of shared memory. Whether a result is shared is an implementation
#' detail.
#'
#' Serialising a shared-memory view records its shared-memory reference rather
#' than a portable snapshot of its contents. Use `materialise()` to create a
#' private copy that you can save with [base::saveRDS()] for later use or send
#' to another machine. It recursively materialises shared values in vectors,
#' lists, calls, attributes, environments, and closures.
#'
#' `materialise()` is safe to call unconditionally: there is no need to test
#' whether `x` or any of its components are shared.
#'
#' @param x An R object, typically a multidplyr result.
#' @return An object equivalent to `x`, with shared-memory views replaced by
#'   private copies.
#' @export
#' @examples
#' cl <- default_cluster()
#' pf <- partition(mtcars, cl)
#' out <- dplyr::collect(pf)
#' saveRDS(materialise(out), tempfile(fileext = ".rds"))
materialise <- function(x) {
  unshare_impl(x, new.env(parent = emptyenv()))
}

unshare_attributes <- function(x, seen) {
  out <- attributes(x)
  out[] <- lapply(out, unshare_impl, seen = seen)
  out
}

# A binding that cannot be read (a missing argument, a promise that errors)
# keeps the copy env_clone() made; a promise restarted after an error warns
unshare_binding <- function(name, x, seen) {
  result <- tryCatch(
    list(value = suppressWarnings(get(name, x, inherits = FALSE))),
    error = function(e) list(error = e)
  )
  if (!is.null(result$error)) {
    if (grepl("^Obsolete data mask\\.", conditionMessage(result$error))) {
      return(list(value = NULL))
    }
    return(result)
  }
  list(value = unshare_impl(result$value, seen))
}

unshare_impl <- function(x, seen) {
  # The empty symbol (an element of formals() or alist()) can't be bound
  if (is.null(x) || is.symbol(x)) {
    return(x)
  }
  if (is.environment(x)) {
    return(unshare_env(x, seen))
  }
  if (is.function(x)) {
    out <- duplicate(x)
    if (!is.null(environment(x))) {
      environment(out) <- unshare_impl(environment(x), seen)
    }
    attributes(out) <- unshare_attributes(x, seen)
    return(out)
  }
  if (is.list(x)) {
    out <- unclass(x)
    out[] <- lapply(out, unshare_impl, seen = seen)
    if (is.pairlist(x)) {
      out <- as.pairlist(out)
    }
    attributes(out) <- unshare_attributes(x, seen)
    return(out)
  }

  out <- if (mori::is_shared(x) || is.language(x)) duplicate(x) else x
  attributes(out) <- unshare_attributes(x, seen)
  out
}

unshare_env <- function(x, seen) {
  if (
    identical(x, globalenv()) ||
      identical(x, baseenv()) ||
      identical(x, emptyenv()) ||
      isNamespace(x) ||
      startsWith(environmentName(x), "package:") ||
      startsWith(environmentName(x), "imports:")
  ) {
    return(x)
  }

  address <- rlang::obj_address(x)
  if (exists(address, seen, inherits = FALSE)) {
    return(get(address, seen, inherits = FALSE))
  }

  out <- rlang::env_clone(x, parent = emptyenv())
  assign(address, out, seen)
  parent.env(out) <- unshare_impl(parent.env(x), seen)
  attributes(out) <- unshare_attributes(x, seen)
  for (name in ls(x, all.names = TRUE)) {
    if (bindingIsActive(name, x)) {
      binding <- unshare_impl(activeBindingFunction(name, x), seen)
      makeActiveBinding(name, binding, out)
    } else {
      result <- unshare_binding(name, x, seen)
      if (is.null(result$error)) {
        assign(name, result$value, out)
      }
    }
    if (bindingIsLocked(name, x)) {
      lockBinding(name, out)
    }
  }
  if (environmentIsLocked(x)) {
    lockEnvironment(out)
  }
  out
}

regroup <- function(data, x) {
  if (x$rowwise) {
    dplyr::rowwise(data, dplyr::all_of(x$groups))
  } else if (length(x$groups)) {
    dplyr::grouped_df(data, x$groups, drop = x$drop)
  } else {
    data
  }
}

#' @export
print.multidplyr_party_df <- function(x, ..., n = NULL, width = NULL) {
  cat("Source: party_df ", dplyr::dim_desc(x), "\n", sep = "")

  groups <- group_vars(x)
  if (length(groups) > 0) {
    cat("Groups: ", paste0(groups, collapse = ", "), "\n", sep = "")
  }

  shards <- shard_rows(x)
  cat(
    "Shards: ",
    length(shards),
    " [",
    big_mark(min(shards)),
    "--",
    big_mark(max(shards)),
    " rows]\n",
    sep = ""
  )
  cat("\n")
  n <- n %||% 6L
  print(tibble::trunc_mat(x, n = n, width = width))

  invisible(x)
}

#' @export
as.data.frame.multidplyr_party_df <- function(x, row.names, optional, ...) {
  as.data.frame(dplyr::bind_rows(lapply(x$shards, read_strings)))
}

#' @importFrom dplyr collect
#' @export
collect.multidplyr_party_df <- function(x, ...) {
  bind_shards(x)
}

#' @importFrom dplyr pull
#' @export
pull.multidplyr_party_df <- function(.data, var = -1, ...) {
  var <- tidyselect::vars_pull(tbl_vars(.data), {{ var }})
  cols <- lapply(.data$shards, function(shard) read_strings(shard[[var]]))
  vctrs::vec_c(!!!cols)
}

#' @importFrom dplyr ungroup
#' @export
ungroup.multidplyr_party_df <- function(x, ...) {
  if (x$rowwise || length(x$groups) == 0L) {
    check_dots_empty()
  }
  vars <- enquos(...)
  if (length(vars) == 0L) {
    groups <- character()
  } else {
    drop <- tidyselect::eval_select(
      expr(c(!!!vars)),
      x$shards[[1]],
      allow_rename = FALSE
    )
    groups <- setdiff(x$groups, names(drop))
  }
  new_party_df(
    x$cluster,
    x$shards,
    groups,
    drop = length(groups) == 0L || x$drop,
    owners = x$owners
  )
}
