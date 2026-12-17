test_that("joining data frame requires explicit copy", {
  x <- data.frame(x = 1:6)
  pf <- partition(x, default_cluster())
  df <- data.frame(x = 1:3, y = 3:1)

  expect_snapshot(error = TRUE, {
    left_join(pf, df)
  })
  expect_equal(
    pf %>% left_join(df, by = "x", copy = TRUE) %>% collect(),
    left_join(x, df, by = "x")
  )
})

test_that("copying requires a data frame", {
  pf <- partition(tibble(x = 1:6), default_cluster())

  expect_snapshot(left_join(pf, 1:3, copy = TRUE), error = TRUE)
})

test_that("grouped joins can copy a party_df from another cluster", {
  x <- party_df(
    default_cluster(),
    list(tibble(g = "a", x = 1:2), tibble(g = "b", x = 3:4)),
    groups = "g"
  )
  y_df <- tibble(x = c(2L, 4L, 5L), z = c("two", "four", "five"))
  y <- partition(y_df, new_cluster(1), n_shards = 2)

  expect_false(same_src(x, y))
  out <- left_join(x, y, by = "x", copy = TRUE)

  expect_equal(group_vars(out), "g")
  expect_equal(collect(out), left_join(collect(x), y_df, by = "x"))
})

test_that("joins match local results", {
  pf1 <- partition(tibble(x = c(1, 2)), default_cluster())
  pf2 <- partition(tibble(x = c(1, 3)), default_cluster())

  # primarily testing that basic infrastructure works and that
  # I haven't accidentally typed the wrong verb name somewhere
  expect_equal(pf1 %>% inner_join(pf2, by = "x") %>% pull(x), 1)
  expect_equal(pf1 %>% left_join(pf2, by = "x") %>% pull(x), c(1, 2))
  expect_equal(pf1 %>% right_join(pf2, by = "x") %>% pull(x), c(1, 3))
  expect_equal(pf1 %>% full_join(pf2, by = "x") %>% pull(x), c(1, 2, 3))

  expect_equal(pf1 %>% semi_join(pf2, by = "x") %>% pull(x), 1)
  expect_equal(pf1 %>% anti_join(pf2, by = "x") %>% pull(x), 2)
})

test_that("joins forward extra arguments", {
  x <- tibble(x = 1:4, a = letters[1:4])
  y <- tibble(x = c(2L, 2L, NA), b = c("two", "deux", "na"))
  pf <- partition(x, default_cluster(), n_shards = 2)

  expect_equal(
    pf %>%
      left_join(y, by = "x", copy = TRUE, keep = TRUE, multiple = "first") %>%
      collect(),
    left_join(x, y, by = "x", keep = TRUE, multiple = "first")
  )
  expect_equal(
    pf %>%
      full_join(y, by = "x", copy = TRUE, na_matches = "never") %>%
      collect(),
    full_join(x, y, by = "x", na_matches = "never")
  )
})

test_that("host-side verbs keep groups within a single shard", {
  x <- tibble(g = rep(letters[1:4], each = 3), x = 1:12)
  y <- tibble(x = c(2L, 20L), z = c("two", "twenty"))
  pf <- x %>% group_by(g) %>% partition(default_cluster(), n_shards = 2)

  local <- x %>% group_by(g) %>% full_join(y, by = "x")
  out <- pf %>% full_join(y, by = "x", copy = TRUE)
  expect_equal(group_vars(out), "g")
  expect_equal(
    out %>% summarise(n = dplyr::n()) %>% collect() %>% arrange(g),
    local %>% summarise(n = dplyr::n())
  )

  expect_equal(
    pf %>%
      union_all(pf) %>%
      summarise(n = dplyr::n()) %>%
      collect() %>%
      arrange(g),
    x %>% dplyr::count(g) %>% mutate(n = 2L * n)
  )
  expect_equal(
    pf %>%
      union_all(x, copy = TRUE) %>%
      summarise(n = dplyr::n()) %>%
      collect() %>%
      arrange(g),
    x %>% dplyr::count(g) %>% mutate(n = 2L * n)
  )
})

test_that("grouped union_all routes rows to the shard holding their group", {
  cl <- default_cluster()
  x <- tibble(g = rep(letters[1:4], each = 3), x = 1:12)
  pf <- x %>% group_by(g) %>% partition(cl, n_shards = 4)
  shard_groups <- function(pf) lapply(pf$shards, function(s) unique(s$g))

  y <- tibble(x = c(20, 21.5, 22), g = factor(c("b", "e", "e")))
  out <- union_all(pf, y, copy = TRUE)
  expect_equal(group_vars(out), "g")
  expect_length(out$shards, 4)
  expect_equal(anyDuplicated(unlist(shard_groups(out))), 0)
  expect_equal(
    collect(out) %>% arrange(g, x),
    union_all(group_by(x, g), y) %>% arrange(g, x)
  )

  y_pf <- partition(tibble(g = c("d", "a", "f", "a"), x = 31:34), cl)
  out <- union_all(pf, y_pf)
  expect_equal(anyDuplicated(unlist(shard_groups(out))), 0)
  expect_equal(
    collect(out) %>% arrange(g, x),
    union_all(group_by(x, g), collect(y_pf)) %>% arrange(g, x)
  )

  out <- union_all(pf, tibble(g = "a", x = 40L), copy = TRUE)
  untouched <- vapply(shard_groups(pf), function(g) g != "a", TRUE)
  expect_identical(out$shards[untouched], pf$shards[untouched])
})

test_that("copied right and full joins match local results across shards", {
  x <- tibble(x = 1:4, a = letters[1:4])
  y <- tibble(x = c(2L, 5L), b = c("two", "five"))
  pf <- partition(x, default_cluster(), n_shards = 2)

  expect_equal(
    pf %>% right_join(y, by = "x", copy = TRUE) %>% collect(),
    right_join(x, y, by = "x")
  )
  expect_equal(
    pf %>% full_join(y, by = "x", copy = TRUE) %>% collect(),
    full_join(x, y, by = "x")
  )
})

test_that("copied set operations match local results across shards", {
  x <- tibble(x = c(1L, 2L, 3L, 3L, 2L))
  y <- tibble(x = c(2L, 2L, 4L))
  pf <- partition(x, default_cluster(), n_shards = 2)

  expect_equal(
    pf %>% intersect(y, copy = TRUE) %>% collect(),
    intersect(x, y)
  )
  expect_equal(
    pf %>% union(y, copy = TRUE) %>% collect(),
    union(x, y)
  )
  expect_equal(
    pf %>% union_all(y, copy = TRUE) %>% collect(),
    union_all(x, y)
  )
  expect_equal(
    pf %>% setdiff(y, copy = TRUE) %>% collect(),
    setdiff(x, y)
  )
})

test_that("union_all reconciles columns and types across all shards", {
  cl <- default_cluster()
  pf <- party_df(
    cl,
    list(
      tibble(x = 1L, value = "a"),
      tibble(x = 2.5, value = "b")
    ),
    groups = "value"
  )
  y <- tibble(value = "c", x = 3L)

  out <- union_all(pf, y, copy = TRUE)
  expect_equal(group_vars(out), "value")
  expect_equal(
    collect(out) %>% arrange(value),
    union_all(collect(pf), y)
  )

  y_pf <- party_df(
    cl,
    list(
      tibble(value = "c", x = 3L),
      tibble(value = "d", x = 4.5)
    )
  )
  expect_equal(
    collect(union_all(ungroup(pf), y_pf)),
    union_all(ungroup(collect(pf)), collect(y_pf))
  )
})

test_that("set operations match local results", {
  pf1 <- partition(tibble(x = c(1, 2)), default_cluster())
  pf2 <- partition(tibble(x = c(1, 3)), default_cluster())

  expect_equal(pf1 %>% intersect(pf2) %>% pull(), 1)
  expect_setequal(pf1 %>% union(pf2) %>% pull(), c(1, 2, 3))
  expect_equal(pf1 %>% union_all(pf2) %>% pull() %>% sort(), c(1, 1, 2, 3))
  expect_equal(pf1 %>% setdiff(pf2) %>% pull(), 2)
})

test_that("joining party_dfs needs matching shard counts", {
  pf1 <- partition(tibble(x = 1:6), default_cluster(), n_shards = 2)
  pf2 <- partition(tibble(x = 1:6), default_cluster(), n_shards = 3)

  expect_snapshot(error = TRUE, inner_join(pf1, pf2, by = "x"))
})

test_that("union_all treats all-NA columns as unspecified", {
  cl <- default_cluster()
  x <- tibble(x = NA)
  y <- tibble(x = "a")
  pf <- partition(x, cl, n_shards = 1)

  expect_equal(
    collect(union_all(pf, y, copy = TRUE)),
    union_all(x, y)
  )
})

test_that("union_all loads registered packages before slicing", {
  skip_if_not_installed("lubridate")
  cl <- new_cluster(1)
  cluster_library(cl, "lubridate")
  df <- tibble(g = 1:4, p = lubridate::period(1:4, "days"))
  pf <- party_df(cl, list(group_by(df, g)))

  out <- pf %>% union_all(df, copy = TRUE) %>% collect()
  expect_equal(arrange(out, g), arrange(union_all(group_by(df, g), df), g))
})
