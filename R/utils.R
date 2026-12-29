#' @importFrom magrittr %>%
#' @export
magrittr::`%>%`

big_mark <- function(x, ...) {
  mark <- if (identical(getOption("OutDec"), ",")) "." else ","
  formatC(x, big.mark = mark, ...)
}

cat_line <- function(...) {
  cat(paste(..., "\n", collapse = "", sep = ""))
}

as_count <- function(x, arg = caller_arg(x), call = caller_env()) {
  if (
    !is_scalar_integerish(x, finite = TRUE) ||
      x < 1 ||
      x > .Machine$integer.max
  ) {
    cli::cli_abort("{.arg {arg}} must be a positive whole number.", call = call)
  }
  as.integer(x)
}
