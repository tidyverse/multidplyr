# multidplyr (development version)

* multidplyr has been rewritten on top of
  [mizu](https://shikokuchuo.net/mizu/) and
  [mori](https://mori.r-lib.org/). Workers now form a single pool that
  balances load dynamically, and data lives in shared memory, so it is
  shared with the workers rather than copied to them.

* Breaking changes:

  * `cluster_call()`, `cluster_send()`, `cluster_assign_each()`,
    `cluster_assign_partition()`, and subsetting of clusters with `[` have
    been removed, as work is no longer assigned to specific workers. Use
    the new `cluster_map()` to evaluate a function over a vector of inputs
    on the workers (e.g. reading one file per shard).
  * `party_df()` now takes a list of data frames (the shards) rather than
    the name of a data frame that exists on every worker. It no longer has
    an `auto_rm` argument: shards are cleaned up automatically.
  * `partition()` gains an `n_shards` argument; by default it creates up to
    4 shards per worker so that load can be balanced across workers.
  * `cluster_assign()`, `cluster_copy()`, `cluster_library()`, and
    `cluster_rm()` no longer modify worker environments. The values and
    packages are instead made available to every verb and `cluster_map()`
    call.

# multidplyr 0.1.4

* Switch to qs2, as qs is being archived (@traversc, #159).

# multidplyr 0.1.3

* Fix for R CMD check failure.

# multidplyr 0.1.2

* `cluster_call()` gains a `simplify` argument - use this to request that
  the result should be simplified (#136).

# multidplyr 0.1.1

* Fixed problems identified as part of working on dplyr 1.0.8.

# multidplyr 0.1.0

* Added a `NEWS.md` file to track changes to the package.
