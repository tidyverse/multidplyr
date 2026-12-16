# default cluster only creates once

    Can not supply `n` when cluster has already been initiated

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

