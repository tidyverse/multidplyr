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
  # One shared region: every worker maps the same pages
  mori::share(y)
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
  shard_call_dual("left_join", x, y, enquos(...), by = by, suffix = suffix)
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
  host_call_dual("right_join", x, y, enquos(...), by = by, suffix = suffix)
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
  shard_call_dual("inner_join", x, y, enquos(...), by = by, suffix = suffix)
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
  host_call_dual("full_join", x, y, enquos(...), by = by, suffix = suffix)
}

#' @importFrom dplyr anti_join
#' @export
anti_join.multidplyr_party_df <- function(x, y, ..., by = NULL, copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  shard_call_dual("anti_join", x, y, enquos(...), by = by)
}

#' @importFrom dplyr semi_join
#' @export
semi_join.multidplyr_party_df <- function(x, y, ..., by = NULL, copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  shard_call_dual("semi_join", x, y, enquos(...), by = by)
}

# setops ------------------------------------------------------------------

#' @importFrom dplyr intersect
# Exported onload
intersect.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("intersect", x, y, enquos(...))
}

#' @importFrom dplyr union
# Exported onload
union.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("union", x, y, enquos(...))
}

#' @importFrom dplyr union_all
#' @export
union_all.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  check_dots_empty()
  y <- auto_copy(x, y, copy = copy)
  shards <- union_all_shards(x, y)
  new_party_df(x$cluster, shards, groups = x$groups)
}

union_all_shards <- function(x, y) {
  y_shards <- if (is_party_df(y)) y$shards else list(y)
  shards <- c(x$shards, y_shards)

  x_ptype <- dplyr::bind_rows(lapply(x$shards, vctrs::vec_slice, integer()))
  y_ptype <- dplyr::bind_rows(lapply(y_shards, vctrs::vec_slice, integer()))
  ptype <- dplyr::union_all(x_ptype, y_ptype)

  matches <- vapply(
    shards,
    function(shard) identical(vctrs::vec_ptype(shard), ptype),
    logical(1)
  )
  if (!all(matches)) {
    shards[!matches] <- cluster_map(
      x$cluster,
      shards[!matches],
      function(shard, ptype) vctrs::vec_rbind(shard, .ptype = ptype),
      ptype = ptype
    )
  }
  shards
}

#' @importFrom dplyr setdiff
# Exported onload
setdiff.multidplyr_party_df <- function(x, y, ..., copy = FALSE) {
  y <- auto_copy(x, y, copy = copy)
  host_call_dual("setdiff", x, y, enquos(...))
}
