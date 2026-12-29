# nocov start
.onLoad <- function(libname, pkgname) {
  # Worker-side functions must not carry the multidplyr namespace: workers
  # don't have the package installed (and under load_all() the namespace
  # can't be serialised without a warning). Assign into the namespace
  # explicitly: `environment(fn) <- globalenv()` alone would create a local
  # copy in .onLoad's frame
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
