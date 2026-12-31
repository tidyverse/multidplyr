# nocov start
.onLoad <- function(libname, pkgname) {
  # Workers need no multidplyr namespace. `environment<-` at load, not at the
  # definitions, also drops the compiled body mizu's closure codec declines
  ns <- asNamespace(pkgname)
  for (fn in c(
    "worker_eval",
    "shard_own",
    "shard_slice",
    "shard_cast",
    "shard_keys",
    "shard_append",
    "shard_eval",
    "shard_eval_dual",
    "cluster_map_eval"
  )) {
    assign(fn, `environment<-`(get(fn, envir = ns), globalenv()), envir = ns)
  }
}
# nocov end
