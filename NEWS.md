# multidplyr (development version)

* multidplyr has been rewritten on top of
  [mizu](https://shikokuchuo.net/mizu/) and
  [mori](https://mori.r-lib.org/). Workers now form a single pool that
  balances load dynamically, and data lives in shared memory, so it is
  shared with the workers rather than copied to them.

## Breaking changes

* multidplyr now requires R 4.3.

* `cluster_call()`, `cluster_send()`, `cluster_assign_each()`,
  `cluster_assign_partition()`, and subsetting of clusters with `[` have
  been removed, as work is no longer assigned to specific workers. Use
  the new `cluster_map()` to evaluate a function over a vector of inputs
  on the workers (e.g. reading one file per shard).

* `new_cluster()` now creates at most 64 workers, the capacity of a mizu
  pool.

* `party_df()` now takes a list of data frames (the shards) rather than
  the name of a data frame that exists on every worker. It gains a
  `groups` argument and no longer has an `auto_rm` argument: shards are
  cleaned up automatically.

* `partition()` gains an `n_shards` argument; by default it creates up to
  4 shards per worker so that load can be balanced across workers. Verbs
  are applied to each shard, so on ungrouped data `summarise()`,
  `slice()`, `arrange()`, and `do()` now give one result per shard rather
  than one per worker, and window and summary functions in `mutate()` and
  `filter()` are computed within each shard.

* `cluster_assign()`, `cluster_copy()`, `cluster_library()`, and
  `cluster_rm()` no longer modify worker environments. The values and
  packages are instead made available to every verb and `cluster_map()`
  call.

* `right_join()`, `full_join()`, `intersect()`, `union()`, and
  `setdiff()` now return the same rows as dplyr, rather than one result
  per worker. They need the complete data to fit in the memory of your
  session.

* `left_join()`, `inner_join()`, `semi_join()`, and `anti_join()` of two
  `party_df`s now require both to have the same number of shards.

* `collect()` on ungrouped data now returns a data frame of the same
  class as the one you partitioned, rather than always a tibble, and keeps
  rowwise data rowwise, including the result of `do()` with named
  arguments. `as.data.frame()` always returns a bare data frame.

* Results are no longer guaranteed to be copied out of shared memory. Use
  the new `materialise()` when a private, portable copy is required.

* `partition()` no longer preserves `group_by(.drop = FALSE)`: empty
  groups are dropped.

* `partition()` now needs the package that defines a column's class (e.g.
  sf or lubridate) to be registered with `cluster_library()` first, as
  the data is sliced on the workers.

* Worker errors now identify the shard rather than the worker, and may
  carry less detail. To see an error in full, run the same verb locally,
  e.g. on `collect(head(x))`.

## Minor improvements and bug fixes

* `collect()` and `pull()` now return the rows of ungrouped data in their
  original order.

* `group_by()` gains a `.drop` argument.

* `head()` now returns the correct rows when `n` is negative.

* `new_cluster()` and `partition()` now check their arguments.
  `new_cluster(0)` previously created a cluster with no workers.

* `partition()` now works on a data frame with no rows.

* `print()` for a `party_df` now respects `n`.

* Two-table verbs with `copy = TRUE` now accept a `party_df` from another
  cluster.

* `union_all()` with `copy = TRUE` no longer repeats the rows of `y` once
  per worker.

* If a worker dies during a computation, this is now reported as such and
  the cluster carries on with the remaining workers. A cluster with no
  live workers gives an informative error.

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
