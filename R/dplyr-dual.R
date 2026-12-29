#' @importFrom dplyr same_src
#' @export
same_src.multidplyr_party_df <- function(x, y) {
  is_party_df(y) && identical(x$cluster, y$cluster)
}

#' @importFrom dplyr auto_copy
#' @export
auto_copy.multidplyr_party_df <- function(x, y, copy = FALSE, ...) {
  # Only reached when `y` is not a same-cluster party_df and `copy = TRUE`
  # (dplyr's auto_copy() front-end checks both first)
  if (is_party_df(y)) {
    y <- collect(y)
  }
  if (!is.data.frame(y)) {
    cli::cli_abort(
      "{.arg y} must be a data frame or a {.cls party_df}.",
      call = caller_env()
    )
  }
  # One shared region: every worker maps the same pages
  share_snapshot(y)
}

# joins -------------------------------------------------------------------

#' @importFrom dplyr left_join
#' @export
left_join.multidplyr_party_df <- function(
  x,
  y,
  ...,
  by = NULL,
  copy = FALSE,
  suffix = c(".x", ".y")
) {
  y <- auto_copy(x, y, copy = copy)
  shard_call_dual("left_join", x, y, ..., by = by, suffix = suffix)
}

#' @importFrom dplyr right_join
#' @export
right_join.multidplyr_party_df <- function(
  x,
  y,
  ...,
  by = NULL,
  copy = FALSE,
  suffix = c(".x", ".y")
) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("right_join", x, y, ..., by = by, suffix = suffix)
}

#' @importFrom dplyr inner_join
#' @export
inner_join.multidplyr_party_df <- function(
  x,
  y,
  ...,
  by = NULL,
  copy = FALSE,
  suffix = c(".x", ".y")
) {
  y <- auto_copy(x, y, copy = copy)
  shard_call_dual("inner_join", x, y, ..., by = by, suffix = suffix)
}

#' @importFrom dplyr full_join
#' @export
full_join.multidplyr_party_df <- function(
  x,
  y,
  ...,
  by = NULL,
  copy = FALSE,
  suffix = c(".x", ".y")
) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("full_join", x, y, ..., by = by, suffix = suffix)
}

#' @importFrom dplyr anti_join
#' @export
anti_join.multidplyr_party_df <- function(x, y, ..., by = NULL, copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  shard_call_dual("anti_join", x, y, ..., by = by)
}

#' @importFrom dplyr semi_join
#' @export
semi_join.multidplyr_party_df <- function(x, y, ..., by = NULL, copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  shard_call_dual("semi_join", x, y, ..., by = by)
}

# setops ------------------------------------------------------------------

#' @importFrom dplyr intersect
#' @export
intersect.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("intersect", x, y, ...)
}

#' @importFrom dplyr union
#' @export
union.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("union", x, y, ...)
}

#' @importFrom dplyr union_all
#' @export
union_all.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  check_dots_empty()
  y <- auto_copy(x, y, copy = copy)
  y_shards <- if (is_party_df(y)) y$shards else list(y)

  x_ptype <- shards_ptype(x$shards)
  y_ptype <- shards_ptype(y_shards)
  if (!identical(sort(names(x_ptype)), sort(names(y_ptype)))) {
    dplyr::union_all(x_ptype, y_ptype)
  }
  ptype <- shards_ptype(c(x$shards, y_shards))

  shards <- if (length(x$groups) && !x$rowwise) {
    union_all_routed(x, y_shards, ptype)
  } else {
    union_all_appended(x, y_shards, ptype)
  }
  new_party_df(
    x$cluster,
    shards,
    groups = x$groups,
    rowwise = x$rowwise,
    drop = x$drop,
    owners = result_owners(
      shards,
      x$owners,
      x$shards,
      if (is_party_df(y)) y$owners,
      y_shards
    )
  )
}

matches_ptype <- function(shards, ptype) {
  vapply(
    shards,
    function(shard) identical(vctrs::vec_ptype(shard), ptype),
    logical(1)
  )
}

union_all_appended <- function(x, y_shards, ptype) {
  shards <- c(x$shards, y_shards)

  cast <- !matches_ptype(shards, ptype)
  if (any(cast)) {
    map <- pool_map(
      x$cluster,
      .x = shards[cast],
      .f = shard_cast,
      ptype = ptype,
      own = shard_own
    )
    shards[cast] <- collect_sliced(map)
  }
  shards
}

# Appending y's shards would split x's groups across shards, so each row of y
# goes to the shard of x that holds its group
union_all_routed <- function(x, y_shards, ptype) {
  cl <- x$cluster
  n <- length(x$shards)
  key_ptype <- ptype[x$groups]

  map <- pool_map(cl, .x = x$shards, .f = shard_keys, ptype = key_ptype)
  x_keys <- collect_sliced(map)
  key_shard <- rep(seq_len(n), vapply(x_keys, nrow, integer(1)))
  x_keys <- vctrs::vec_rbind(!!!x_keys, .ptype = key_ptype)

  y_keys <- lapply(y_shards, function(shard) read_strings(shard[x$groups]))
  y_keys <- vctrs::vec_rbind(!!!y_keys, .ptype = key_ptype)
  target <- key_shard[vctrs::vec_match(y_keys, x_keys)]

  new <- is.na(target)
  if (any(new)) {
    new_id <- vctrs::vec_group_id(vctrs::vec_slice(y_keys, new))
    rows <- shard_rows(x) + tabulate(target, n)
    target[new] <- greedy_bins(tabulate(new_id), rows)[new_id]
  }

  shards <- x$shards
  todo <- which(tabulate(target, n) > 0L | !matches_ptype(shards, ptype))
  if (length(todo)) {
    y_rows <- vapply(y_shards, nrow, integer(1))
    y_shard <- rep(factor(seq_along(y_shards)), y_rows)
    map <- pool_map(
      cl,
      .x = todo,
      .f = shard_append,
      xs = shards,
      ys = y_shards,
      targets = unname(split(target, y_shard)),
      ptype = ptype,
      own = shard_own
    )
    shards[todo] <- collect_sliced(map)
  }
  shards
}

#' @importFrom dplyr setdiff
#' @export
setdiff.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("setdiff", x, y, ...)
}
