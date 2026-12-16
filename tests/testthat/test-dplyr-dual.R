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
  expect_equal(collect(out), union_all(collect(pf), y))

  y_pf <- party_df(
    cl,
    list(
      tibble(value = "c", x = 3L),
      tibble(value = "d", x = 4.5)
    )
  )
  expect_equal(
    collect(union_all(pf, y_pf)),
    union_all(collect(pf), collect(y_pf))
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
