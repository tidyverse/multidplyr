# default cluster only creates once

    Can not supply `n` when cluster has already been initiated

# new_cluster validates the number of workers

    Code
      new_cluster(1.5)
    Condition
      Error in `new_cluster()`:
      ! `n` must be a positive whole number.
    Code
      new_cluster(0)
    Condition
      Error in `new_cluster()`:
      ! `n` must be a positive whole number.
    Code
      new_cluster("a")
    Condition
      Error in `new_cluster()`:
      ! `n` must be a positive whole number.
    Code
      new_cluster(2^31)
    Condition
      Error in `new_cluster()`:
      ! `n` must be a positive whole number.

# cluster has useful print method

    Code
      default_cluster()
    Output
      2 session cluster [..]

# a worker death is reported as such and a dead cluster errors

    Code
      cluster_map(cl, 1, identity)
    Condition
      Error in `pool_map()`:
      ! Cluster has no live workers.
      i Create a new cluster with `new_cluster()`.

