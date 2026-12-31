#' @importFrom dplyr arrange
#' @export
arrange.multidplyr_party_df <- function(.data, ..., .by_group = FALSE) {
  shard_call(.data, "arrange", enquos(...), .by_group = .by_group)
}

#' @importFrom dplyr filter
#' @export
filter.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "filter", enquos(...))
}

#' @importFrom dplyr group_by
#' @export
group_by.multidplyr_party_df <- function(
  .data,
  ...,
  .add = FALSE,
  .drop = .data$drop
) {
  dots <- enquos(...)
  vars <- group_by_vars(.data, dots, .add, .drop)
  if (is.null(vars)) {
    return(shard_call(.data, "group_by", dots, .add = .add, .drop = .drop))
  }
  new_party_df(
    .data$cluster,
    .data$shards,
    vars,
    drop = .drop,
    owners = .data$owners
  )
}

# Grouping by existing columns changes no data, so it needs no workers. `NULL`
# means dplyr has to decide: any other call may add columns or raise an error
group_by_vars <- function(.data, dots, .add, .drop) {
  if (
    length(dots) == 0L ||
      !is_bool(.add) ||
      !is_bool(.drop) ||
      any(have_name(dots)) ||
      any(vapply(dots, quo_is_missing, logical(1))) ||
      !all(vapply(dots, quo_is_symbol, logical(1)))
  ) {
    return(NULL)
  }
  vars <- vapply(dots, as_name, character(1), USE.NAMES = FALSE)
  if (anyDuplicated(vars) > 0L) {
    return(NULL)
  }
  for (shard in .data$shards) {
    if (!is_plain_tibble(shard) || !all(vars %in% names(shard))) {
      return(NULL)
    }
  }
  if (.add) union(.data$groups, vars) else vars
}

# The workers return a plain tibble from any other data frame: one with a
# subclass, other attributes or named rows has to go to them to become one
is_plain_tibble <- function(x) {
  identical(oldClass(x), c("tbl_df", "tbl", "data.frame")) &&
    length(attributes(x)) == 3L &&
    !is.character(.row_names_info(x, 0L))
}

#' @importFrom dplyr mutate
#' @export
mutate.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "mutate", enquos(...))
}

#' @importFrom dplyr rename
#' @export
rename.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "rename", enquos(...))
}

#' @importFrom dplyr select
#' @export
select.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "select", enquos(...))
}

#' @importFrom dplyr slice
#' @export
slice.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "slice", enquos(...))
}

#' @importFrom dplyr summarise
#' @export
summarise.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "summarise", enquos(...))
}

#' @importFrom dplyr do
#' @export
do.multidplyr_party_df <- function(.data, ...) {
  shard_call(.data, "do", enquos(...))
}
