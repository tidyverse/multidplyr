test_that("can partition and re-collect", {
  cl <- default_cluster()

  df1 <- tibble::tibble(x = 1:10, y = letters[1:10])
  df2 <- partition(df1, cl)

  expect_s3_class(df2, "multidplyr_party_df")
  expect_equal(df2$cluster, cl)

  # contiguous shards preserve row order
  expect_equal(collect(df2), df1)
  expect_equal(pull(df2, x), df1$x)
})

test_that("groups stay within a single shard", {
  cl <- default_cluster()

  df1 <- tibble(g = rep(1:3, c(2, 1, 1)), x = 1:4)
  pf <- df1 %>% group_by(g) %>% partition(cl)

  expect_equal(length(unique(unlist(lapply(pf$shards, function(s) s$g)))), 3)
  expect_equal(
    collect(pf %>% summarise(m = mean(x))) %>% arrange(g),
    df1 %>% group_by(g) %>% summarise(m = mean(x)) %>% arrange(g)
  )
})

test_that("n_shards controls the shard count", {
  cl <- default_cluster()
  df <- tibble(x = 1:100)

  expect_equal(length(partition(df, cl)$shards), 4 * length(cl))
  expect_equal(length(partition(df, cl, n_shards = 3)$shards), 3)
  expect_equal(length(partition(df, cl, n_shards = 1)$shards), 1)
  expect_equal(length(partition(df, cl, n_shards = 200)$shards), 100)
  expect_snapshot(partition(df, cl, n_shards = 0), error = TRUE)
})

test_that("n_shards must be a positive whole number", {
  cl <- default_cluster()
  df <- tibble(x = 1:3)

  expect_error(partition(df, cl, n_shards = 1.9), "positive whole number")
  expect_error(partition(df, cl, n_shards = NA_real_), "positive whole number")
  expect_error(partition(df, cl, n_shards = NaN), "positive whole number")
  expect_error(partition(df, cl, n_shards = Inf), "positive whole number")
  expect_error(partition(df, cl, n_shards = 3e9), "positive whole number")
})

test_that("zero-row frames keep their columns", {
  cl <- default_cluster()
  df <- tibble(x = integer(), y = character())

  pf <- partition(df, cl)
  expect_equal(dim(pf), c(0, 2))
  expect_equal(names(collect(pf)), c("x", "y"))
})

test_that("party_df validates its shards", {
  cl <- default_cluster()

  expect_snapshot(error = TRUE, {
    party_df(cl, list(1))
    party_df(cl, list(tibble(x = 1), tibble(y = 1)))
    party_df(cl, list(group_by(tibble(g = 1), g), tibble(g = 1)))
    party_df(cl, list(group_by(tibble(g = 1), g)), groups = "x")
    party_df(cl, list(tibble(x = 1)), groups = "g")
    party_df(cl, list(dplyr::rowwise(tibble(x = 1)), tibble(x = 1)))
  })
})

test_that("party_df validates groups", {
  cl <- default_cluster()
  shards <- list(tibble(g = 1, x = 2))

  expect_error(
    party_df(cl, shards, groups = c("g", "g")),
    "character vector of unique column names"
  )
  expect_error(
    party_df(cl, shards, groups = factor("g")),
    "character vector of unique column names"
  )
  expect_equal(group_vars(party_df(cl, shards, groups = NULL)), character())
})

test_that("party_df drops the names of its shards", {
  cl <- default_cluster()

  shards <- cluster_map(cl, c(a = 1L, b = 2L), function(i) {
    data.frame(x = rep(i, 2))
  })
  pf <- party_df(cl, shards)
  expect_equal(pull(pf, x), c(1L, 1L, 2L, 2L))
})

test_that("party_df inherits rowwise from rowwise shards", {
  cl <- default_cluster()

  pf <- party_df(cl, list(dplyr::rowwise(tibble(a = 1:2, b = 2:1))))
  expect_equal(pf %>% mutate(m = max(a, b)) %>% pull(m), c(2L, 2L))
})

test_that("party_df inherits grouping from grouped shards", {
  cl <- default_cluster()

  pf <- party_df(cl, list(group_by(tibble(g = 1, x = 1), g)))
  expect_equal(group_vars(pf), "g")
})

test_that("metadata is computed locally", {
  cl <- default_cluster()

  pf <- partition(tibble(x = 1:10, y = 2), cl)
  expect_equal(dim(pf), c(10, 2))
  expect_equal(as.character(tbl_vars(pf)), c("x", "y"))
  expect_equal(as.data.frame(pf), data.frame(x = 1:10, y = rep(2, 10)))

  pf2 <- pf %>% group_by(x)
  expect_equal(group_vars(pf2), "x")
  expect_equal(group_vars(ungroup(pf2)), character())
  expect_equal(group_vars(ungroup(pf %>% group_by(x, y), y)), "x")
  expect_error(ungroup(pf, x), class = "rlib_error_dots_nonempty")
})

test_that("ungroup ignores columns that are not grouping variables", {
  cl <- default_cluster()
  pf <- partition(tibble(x = 1:10, y = 2), cl) %>% group_by(x)

  expect_equal(group_vars(ungroup(pf, y)), "x")
  expect_error(ungroup(pf, z), class = "vctrs_error_subscript_oob")
  expect_snapshot(ungroup(pf, new = x), error = TRUE)
})

test_that("head slices shards before binding", {
  cl <- default_cluster()
  df <- tibble(x = 1:100)

  pf <- partition(df, cl)
  expect_equal(head(pf), head(df))
  expect_equal(head(pf, 0), head(df, 0))
  expect_equal(head(pf, 15), head(df, 15))
  expect_equal(head(pf, 200), df)
  expect_equal(head(pf, -15), head(df, -15))
  expect_equal(head(pf, -200), head(df, -200))
})

test_that("collecting leaves the string views of shards unmaterialised", {
  cl <- default_cluster()
  df <- tibble(
    g = rep(c("a", "b"), each = 5e3),
    s = sprintf("%05d", 1:1e4),
    d = tibble(k = s)
  )
  # A view serialises as a reference until it is materialised, after which
  # every later verb copies it to the workers
  is_view <- function(x) length(serialize(x, NULL)) < 1e3
  views <- function(pf) {
    shard <- pf$shards[[1]]
    c(is_view(shard$g), is_view(shard$s), is_view(shard$d$k))
  }

  pf <- partition(group_by(df, g), cl, n_shards = 1)
  expect_true(all(views(pf)))

  expect_equal(collect(pf), group_by(df, g))
  expect_equal(pull(pf, s), df$s)
  expect_equal(pull(pf, d), df$d)
  expect_equal(as.data.frame(pf), as.data.frame(df))
  few <- partition(group_by(df[1:10, ], g), cl, n_shards = 1)
  expect_equal(nrow(union_all(few, pf)), 10010)
  expect_true(all(views(pf)))
})

test_that("head and print keep the columns when every shard is empty", {
  cl <- default_cluster()
  df <- tibble(g = c("a", "b", "a"), x = 1:3)

  pf <- partition(df, cl) %>% filter(x > 3)
  expect_equal(head(pf), df[0, ])
  expect_output(
    suppressWarnings(print(pf)),
    "# A data frame: 0 x 2",
    fixed = TRUE
  )

  grouped <- partition(group_by(df, g), cl) %>% filter(x > 3)
  expect_equal(head(grouped), group_by(df[0, ], g))
})

test_that("materialise() copies results out of shared memory", {
  cl <- default_cluster()
  any_shared <- function(x) {
    mori::is_shared(x) || (is.list(x) && any(vapply(x, any_shared, logical(1))))
  }
  df <- tibble(
    g = 1:8,
    l = lapply(1:8, function(i) c(i, numeric(1000))),
    d = tibble(m = lapply(letters[1:8], rep, 1000))
  )
  pf <- partition(df, cl, n_shards = 2)
  expect_true(any_shared(pf$shards))

  expect_true(any_shared(collect(pf)))
  expect_false(any_shared(materialise(collect(pf))))
  expect_equal(collect(pf), df)
  expect_false(any_shared(materialise(as.data.frame(pf))))
  expect_false(any_shared(materialise(head(pf))))
  expect_false(any_shared(materialise(pull(pf, l))))
  expect_false(any_shared(materialise(pull(pf, d))))
  expect_false(any_shared(materialise(collect(group_by(pf, g)))))

  wrapped <- pf %>% mutate(w = lapply(l, list))
  expect_true(any_shared(wrapped$shards))
  expect_false(any_shared(materialise(collect(wrapped))))

  joined <- partition(tibble(g = 1:8), cl) %>%
    left_join(df, by = "g", copy = TRUE)
  expect_true(any_shared(joined$shards))
  expect_false(any_shared(materialise(collect(joined))))
  expect_equal(collect(joined), df)
})

test_that("a worker result's list element first resolves after its inputs are dropped", {
  cl <- new_cluster(1)
  probe <- new_cluster(1)
  lookup <- list(as.numeric(1:100))
  cluster_assign(cl, lookup = lookup)
  pf <- partition(tibble(g = 1), cl, n_shards = 1) %>%
    mutate(l = lookup[g])
  cluster_rm(cl, "lookup")
  rm(lookup)
  gc()

  expect_equal(
    cluster_map(probe, pf$shards, function(shard) sum(shard$l[[1]])),
    list(5050)
  )
})

test_that("re-sharing a worker-produced view keeps a fresh consumer readable", {
  cl <- new_cluster(1)
  probe <- new_cluster(1)
  shards <- cluster_map(cl, 1, function(i) {
    tibble::tibble(x = 1, l = list(mori::share(as.numeric(1:100))))
  })
  pf <- party_df(cl, shards)
  rm(shards)
  invisible(cluster_map(cl, 1, function(i) gc()))
  gc()

  expect_equal(
    cluster_map(probe, pf$shards, function(shard) sum(shard$l[[1]])),
    list(5050)
  )
})

test_that("workers copy lists of small elements and share large ones", {
  cl <- default_cluster()
  shared <- function(pf) {
    unlist(lapply(pf$shards, function(shard) {
      vapply(shard$l, mori::is_shared, logical(1))
    }))
  }
  small <- tibble(g = 1:4, l = lapply(1:4, seq_len))
  large <- tibble(g = 1:4, l = lapply(1:4 * 5000, seq_len))

  expect_false(any(shared(partition(small, cl))))
  expect_false(any(shared(party_df(cl, list(small)) %>% filter(g > 1))))
  expect_true(all(shared(partition(large, cl))))
  expect_true(all(shared(party_df(cl, list(large)) %>% filter(g > 1))))
})

test_that("list elements outlive the shared object they came from", {
  cl <- default_cluster()
  other <- new_cluster(1)
  # A process that has never mapped the regions has to open them by name
  probe <- new_cluster(1)
  expect_readable <- function(pf) {
    force(pf)
    gc()
    expect_equal(
      unlist(cluster_map(probe, pf$shards, function(shard) lengths(shard$l))),
      lengths(pull(pf, l))
    )
  }
  # Small elements are copied by the workers and never refer to a region
  df <- tibble(g = 1:4, l = lapply(1:4 * 5000, seq_len))
  keys <- tibble(g = 1:4)

  expect_readable(partition(df, cl))
  expect_readable(partition(df, cl) %>% filter(g > 1))
  expect_readable(partition(keys, cl) %>% left_join(df, by = "g", copy = TRUE))
  expect_readable(partition(keys, cl) %>% full_join(df, by = "g", copy = TRUE))
  expect_readable(
    partition(group_by(df, g), cl) %>% union_all(df, copy = TRUE)
  )
  expect_readable(
    partition(keys, other) %>%
      inner_join(partition(df, cl), by = "g", copy = TRUE)
  )

  expect_readable(party_df(cl, list(df)) %>% filter(g > 1))
  expect_readable(party_df(cl, list(keys)) %>% summarise(l = list(g)))

  # The shard that carried the column is gone by the time it is read
  carried <- function() party_df(cl, list(df)) %>% mutate(y = 1)
  expect_readable(carried() %>% filter(g > 1))
  expect_readable(carried() %>% summarise(l = list(g)))
  expect_readable(carried() %>% left_join(keys, by = "g", copy = TRUE))

  cluster_assign(cl, lookup = df$l)
  pf <- partition(keys, cl) %>% mutate(l = lookup[g])
  cluster_rm(cl, "lookup")
  expect_readable(pf)
})

test_that("party_df keeps raw shared shards readable when re-sharing them", {
  cl <- new_cluster(1)
  probe <- new_cluster(1)
  cluster_assign(cl, big = 1:100)
  on.exit(cluster_rm(cl, "big"))

  shards <- cluster_map(cl, 1:2, function(i) {
    tibble(x = i, l = list(big))
  })
  pf <- party_df(cl, shards)
  rm(shards)
  cluster_rm(cl, "big")
  gc()

  expect_equal(
    cluster_map(probe, pf$shards, function(shard) length(shard$l[[1]])),
    list(100L, 100L)
  )
})

test_that("partition keeps collected shared values alive", {
  cl <- new_cluster(1)
  probe <- new_cluster(1)
  cluster_assign(cl, big = 1:100)
  on.exit(cluster_rm(cl, "big"))

  pf <- partition(tibble(x = 1), cl, n_shards = 1) %>%
    mutate(l = list(big))
  out <- collect(pf)
  repartitioned <- partition(out, cl, n_shards = 1)
  rm(pf, out)
  cluster_rm(cl, "big")
  gc()

  expect_equal(
    cluster_map(probe, repartitioned$shards, function(shard) {
      length(shard$l[[1]])
    }),
    list(100L)
  )
})

test_that("party_df shares its shards and releases them when unused", {
  cl <- default_cluster()
  df <- tibble(g = c(1, 1, 2, 2), x = 1:4)
  pf <- party_df(cl, list(df[1:2, ], df[3:4, ]))

  expect_true(all(vapply(pf$shards, mori::is_shared, logical(1))))
  expect_equal(collect(mutate(pf, y = x * 2L)), mutate(df, y = x * 2L))

  expect_length(mutate(pf, y = x * 2L)$owners, 0)
  expect_length(filter(pf, x > 1)$owners, 0)
  expect_length(summarise(pf, l = list(x))$owners, 2)
  expect_length(select(summarise(pf, l = list(x), n = dplyr::n()), n)$owners, 0)
})

test_that("a shared object modified in place is not an owner", {
  kept <- mori::share(c(1, 2, 3))
  edited <- mori::share(c(1, 2, 3))
  edited[1] <- 0

  expect_named(shared_owners(list(edited, kept)), mori::shared_name(kept))
})

test_that("partition loads registered packages before slicing", {
  skip_if_not_installed("lubridate")
  cl <- new_cluster(1)
  cluster_library(cl, "lubridate")
  df <- tibble(g = 1:4, p = lubridate::period(1:4, "days"))

  expect_equal(collect(partition(df, cl, n_shards = 2)), df)
})

test_that("partition points to cluster_library() when slicing fails", {
  cl <- default_cluster()
  df <- data.frame(g = 1:2)
  df$x <- structure(list(1, 2), class = "multidplyr_unknown")

  expect_snapshot(partition(df, cl, n_shards = 1), error = TRUE)
})

test_that("collect restores grouping and rowwise metadata", {
  cl <- default_cluster()

  grouped <- group_by(tibble(g = c(1, 1, 2), x = 1:3), g)
  expect_equal(collect(partition(grouped, cl, n_shards = 2)), grouped)

  rowwise <- dplyr::rowwise(tibble(id = 1:4, x = 1:4), id)
  expect_equal(collect(partition(rowwise, cl, n_shards = 2)), rowwise)
})

test_that("head preserves grouping and rowwise metadata", {
  cl <- default_cluster()

  grouped <- group_by(tibble(g = c(1, 1, 2), x = 1:3), g) %>%
    partition(cl, n_shards = 2)
  expect_equal(head(grouped), head(collect(grouped)))
  expect_equal(head(grouped, 0), head(collect(grouped), 0))

  rowwise <- dplyr::rowwise(tibble(id = 1:4, x = 1:4), id) %>%
    partition(cl, n_shards = 2)
  expect_equal(head(rowwise), head(collect(rowwise)))
  expect_equal(head(rowwise, 0), head(collect(rowwise), 0))
})

test_that("can print partydf", {
  cl <- default_cluster()
  pf <- partition(tibble(y = 1:20), cl)

  expect_snapshot(pf)
  expect_snapshot(pf %>% group_by(y))
  expect_output(
    suppressWarnings(print(pf, n = 2)),
    "18 more rows",
    fixed = TRUE
  )
})

test_that("factor, Date and POSIXct columns round-trip", {
  cl <- default_cluster()

  df <- tibble(
    f = factor(rep(letters[1:2], 50)),
    d = rep(as.Date("2020-01-01") + 0:1, 50),
    t = rep(as.POSIXct("2020-01-01", tz = "UTC") + 0:1 * 3600, 50),
    x = rnorm(100)
  )
  pf <- partition(df, cl)
  expect_equal(collect(pf), df)
  expect_equal(collect(pf %>% mutate(y = x + 1)), df %>% mutate(y = x + 1))
})

test_that("POSIXlt and record columns can be partitioned", {
  cl <- default_cluster()
  lt <- as.POSIXlt(as.POSIXct("2020-01-01", tz = "UTC") + 0:3 * 3600)
  df <- tibble(g = 1:4, lt = lt, r = vctrs::new_rcrd(list(a = 1:4, b = 4:1)))
  local <- dplyr::bind_rows(df[1:2, ], df[3:4, ])

  expect_equal(collect(partition(df, cl, n_shards = 2)), local)

  pf <- party_df(cl, list(df[1:2, ], df[3:4, ]))
  expect_equal(collect(pf), local)
  expect_equal(pull(pf, lt), local$lt)
  expect_equal(pull(mutate(pf, h = lt$hour), h), 0:3)
  expect_equal(
    collect(left_join(pf, df[c("g", "lt")], by = "g", copy = TRUE))$lt.y,
    local$lt
  )
})

test_that("character-keyed grouped pipeline matches local", {
  cl <- default_cluster()

  df <- tibble(g = rep(letters[1:5], 20), x = rnorm(100))
  pf <- df %>% group_by(g) %>% partition(cl)
  expect_equal(
    collect(pf %>% mutate(y = x * 2) %>% summarise(m = mean(y))) %>% arrange(g),
    df %>%
      group_by(g) %>%
      mutate(y = x * 2) %>%
      summarise(m = mean(y)) %>%
      arrange(g)
  )
})

test_that("head reconciles all-NA columns across shards", {
  cl <- default_cluster()
  pf <- party_df(cl, list(tibble(x = NA), tibble(x = "a")))

  expect_equal(head(pf, 2), head(collect(pf), 2))
  expect_equal(head(pf, 0), head(collect(pf), 0))
})

test_that("grouped shards keep their drop option", {
  cl <- default_cluster()
  df <- tibble(g = factor("a", levels = c("a", "b")))
  grouped <- group_by(df, g, .drop = FALSE)
  pf <- party_df(cl, list(grouped))

  expect_equal(dplyr::group_data(collect(pf)), dplyr::group_data(grouped))
  expect_equal(
    collect(summarise(pf, n = dplyr::n())),
    summarise(grouped, n = dplyr::n())
  )
  expect_equal(
    collect(summarise(group_by(ungroup(pf), g), n = dplyr::n())),
    summarise(group_by(ungroup(grouped), g), n = dplyr::n())
  )
})

test_that("named groups do not rename columns", {
  cl <- default_cluster()
  pf <- party_df(
    cl,
    list(tibble(g = c(1, 1, 2), x = 1:3)),
    groups = c(key = "g")
  )

  out <- collect(summarise(pf, n = dplyr::n()))
  expect_named(out, c("g", "n"))
  expect_equal(out$g, c(1, 2))
})

test_that("attributes keep registry values alive", {
  cl <- new_cluster(1)
  probe <- new_cluster(1)
  cluster_assign(cl, big = 1:100)
  on.exit(cluster_rm(cl, "big"))

  pf <- partition(tibble(x = 1), cl, n_shards = 1) %>%
    do({
      attr(., "meta") <- big
      .
    })

  cluster_rm(cl, "big")
  gc()
  expect_equal(
    cluster_map(probe, pf$shards, function(shard) attr(shard, "meta")[1]),
    list(1L)
  )
})

test_that("materialise() handles collected environments", {
  cl <- new_cluster(1)
  probe <- new_cluster(1)
  cluster_assign(cl, big = runif(100))
  on.exit(cluster_rm(cl, "big"))

  pf <- partition(tibble(x = 1), cl, n_shards = 1) %>%
    mutate(
      e = list({
        e <- new.env()
        e$big <- big
        e
      })
    )
  out <- materialise(collect(pf))

  expect_false(mori::is_shared(out$e[[1]]$big))
  rm(pf)
  cluster_rm(cl, "big")
  gc()
  expect_equal(
    cluster_map(probe, list(out$e[[1]]), function(e) length(e$big)),
    list(100)
  )
})

test_that("materialise() copies shared values inlined in calls", {
  big <- mori::share(runif(100))
  inlined <- function(x) mori::is_shared(x[[2]])
  bare <- call("sum", big)
  quo <- rlang::quo(sum(!!big))
  env <- new.env()
  env$call <- bare
  expect_true(inlined(bare))

  expect_false(inlined(materialise(bare)))
  expect_false(inlined(rlang::quo_get_expr(materialise(quo))))
  expect_false(inlined(materialise(env)$call))
  expect_false(inlined(materialise(list(bare))[[1]]))
  expect_equal(eval(materialise(bare)), sum(big))
  expect_identical(materialise(quote(f(x, 1))), quote(f(x, 1)))
  expect_identical(materialise(as.name("x")), as.name("x"))
})

test_that("materialise() keeps empty symbols", {
  args <- formals(function(x, y = 1) NULL)
  expect_identical(materialise(args), args)
  expect_identical(materialise(list(alist(a = ))), list(alist(a = )))

  big <- mori::share(runif(100))
  out <- materialise(list(alist(a = ), big = big))
  expect_identical(out[[1]], alist(a = ))
  expect_false(mori::is_shared(out$big))
})

test_that("dropping a party_df leaves the pool healthy", {
  cl <- default_cluster()

  pf <- partition(data.frame(x = runif(1e5)), cl)
  rm(pf)
  gc()

  pf2 <- partition(tibble(x = 1:4), cl) %>% mutate(y = x + 1)
  expect_equal(collect(pf2)$y, 2:5)
})

test_that("many live party_dfs still compute correctly", {
  cl <- default_cluster()

  dfs <- lapply(1:6, function(i) data.frame(x = runif(1e3) + i))
  pfs <- lapply(dfs, function(d) partition(d, cl) %>% mutate(y = x * 2))
  for (i in seq_along(pfs)) {
    expect_equal(collect(pfs[[i]])$y, dfs[[i]]$x * 2)
  }
})
