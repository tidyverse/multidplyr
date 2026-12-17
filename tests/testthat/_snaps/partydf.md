# n_shards controls the shard count

    Code
      partition(df, cl, n_shards = 0)
    Condition
      Error in `partition()`:
      ! `n_shards` must be a positive whole number.

# party_df validates its shards

    Code
      party_df(cl, list(1))
    Condition
      Error in `party_df()`:
      ! All elements of `shards` must be data frames.
    Code
      party_df(cl, list(tibble(x = 1), tibble(y = 1)))
    Condition
      Error in `party_df()`:
      ! All elements of `shards` must have the same column names.
    Code
      party_df(cl, list(group_by(tibble(g = 1), g), tibble(g = 1)))
    Condition
      Error in `party_df()`:
      ! All elements of `shards` must have the same group variables.
    Code
      party_df(cl, list(group_by(tibble(g = 1), g)), groups = "x")
    Condition
      Error in `party_df()`:
      ! `groups` does not match the group variables of `shards`.
    Code
      party_df(cl, list(tibble(x = 1)), groups = "g")
    Condition
      Error in `party_df()`:
      ! All `groups` must be columns of `shards`.
    Code
      party_df(cl, list(dplyr::rowwise(tibble(x = 1)), tibble(x = 1)))
    Condition
      Error in `party_df()`:
      ! All elements of `shards` must be rowwise, or none.

# ungroup ignores columns that are not grouping variables

    Code
      ungroup(pf, new = x)
    Condition
      Error in `ungroup()`:
      ! Can't rename variables in this context.

# partition points to cluster_library() when slicing fails

    Code
      partition(df, cl, n_shards = 1)
    Condition
      Error in `collect_map()`:
      ! Remote computation failed in shard 1.
      i A column whose class comes from a package needs that package on the workers: see `cluster_library()`.
      Caused by error in `vec_size()`:
      ! `x` must be a vector, not a <multidplyr_unknown> object.
      ✖ Detected incompatible scalar S3 list. To be treated as a vector, the object must explicitly inherit from <list> or should implement a `vec_proxy()` method. Class: <multidplyr_unknown>.
      ℹ If this object comes from a package, please report this error to the package author.
      ℹ Read our FAQ about creating vector types (`?vctrs::howto_faq_fix_scalar_type_error`) to learn more.

# can print partydf

    Code
      pf
    Output
      Source: party_df [20 x 1]
      Shards: 8 [2--3 rows]
      
    Condition
      Warning:
      `trunc_mat()` was deprecated in tibble 3.1.0.
      i Printing has moved to the pillar package.
    Output
      # A data frame: 20 x 1
            y
        <int>
      1     1
      2     2
      3     3
      4     4
      5     5
      6     6
      # i 14 more rows

---

    Code
      pf %>% group_by(y)
    Output
      Source: party_df [20 x 1]
      Groups: y
      Shards: 8 [2--3 rows]
      
    Condition
      Warning:
      `trunc_mat()` was deprecated in tibble 3.1.0.
      i Printing has moved to the pillar package.
    Output
      # A data frame: 20 x 1
            y
        <int>
      1     1
      2     2
      3     3
      4     4
      5     5
      6     6
      # i 14 more rows

