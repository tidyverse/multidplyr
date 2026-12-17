#' Create a new cluster with sensible defaults.
#'
#' A cluster is a pool of worker R processes managed by
#' \href{https://shikokuchuo.net/mizu/}{mizu}. Work is submitted to the pool
#' as a whole and stolen by idle workers, so there is no way (or need) to
#' address individual workers. Workers are torn down when the cluster is
#' garbage collected.
#'
#' @param n Number of workers to create, at most 64. Avoid setting this
#'   higher than the number of cores in your computer as it will degrade
#'   performance.
#' @export
#' @returns A `multidplyr_cluster` object.
#' @examples
#' cluster <- new_cluster(2)
#' cluster
new_cluster <- function(n) {
  if (
    !is_scalar_integerish(n, finite = TRUE) ||
      n < 1 ||
      n > .Machine$integer.max
  ) {
    cli::cli_abort("{.arg n} must be a positive whole number.")
  }
  n <- as.integer(n)

  env <- new.env(parent = emptyenv())
  env$bindings <- list()
  env$packages <- character()

  pool <- withCallingHandlers(
    mizu::mizu_pool(
      n_workers = n,
      launcher = mizu::mizu_launcher(stdout = FALSE, stderr = FALSE)
    ),
    error = function(e) {
      cli::cli_abort("Can't create a cluster of {n} worker{?s}.", parent = e)
    }
  )

  structure(
    list(pool = pool, n = n, env = env),
    class = "multidplyr_cluster"
  )
}

#' @export
length.multidplyr_cluster <- function(x) {
  x$n
}

#' @export
print.multidplyr_cluster <- function(x, ...) {
  state_abbr <- ifelse(workers_alive(x$pool), cli::col_green("."), "F")

  cat_line(x$n, " session cluster [", paste(state_abbr, collapse = ""), "]")
}

is_cluster <- function(x) inherits(x, "multidplyr_cluster")

cluster_bindings <- function(cluster) cluster$env$bindings

cluster_packages <- function(cluster) cluster$env$packages

#' Default cluster
#'
#' Setting up a cluster is relatively expensive, so it's best to use a single
#' cluster throughout a session. This function lazily creates a 2-worker
#' cluster for use in examples and test.
#'
#' @param n Number of workers to use; defaults to 2 because this is the maximum
#'   allowed by CRAN.
#' @keywords internal
#' @returns A cached cluster of workers.
#' @export
#' @examples
#' default_cluster()
default_cluster <- function(n = 2) {
  if (!env_has(cluster_env, "cluster")) {
    message("Initialising default cluster of size ", n)
    env_bind(cluster_env, cluster = new_cluster(n))
  } else {
    if (!missing(n)) {
      abort("Can not supply `n` when cluster has already been initiated")
    }
  }

  env_get(cluster_env, "cluster")
}

cluster_env <- env()
