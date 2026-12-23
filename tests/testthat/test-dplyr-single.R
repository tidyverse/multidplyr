test_that("test that pass through workds", {
  cl <- default_cluster()
  cluster_assign_each(
    cl,
    x = list(
      tibble(g = 1, x = 1:2),
      tibble(g = 2, x = 3:4)
    )
  )
  on.exit(cluster_rm(cl, "x"))
  pf <- party_df(cl, "x")

  expect_equal(pf %>% arrange(desc(x)) %>% collect() %>% pull(x), c(2, 1, 4, 3))
  expect_equal(pf %>% filter(x %% 2 == 0) %>% collect() %>% pull(x), c(2, 4))
  expect_equal(pf %>% mutate(y = x + 1) %>% collect() %>% pull(y), 2:5)
  expect_equal(pf %>% rename(z = x) %>% collect() %>% pull(z), 1:4)
  expect_equal(pf %>% slice(1) %>% collect() %>% pull(x), c(1, 3))

  expect_equal(pf %>% select(x) %>% collect(), tibble(x = 1:4))

  expect_equal(pf %>% do(y = 1) %>% collect(), tibble(y = list(1, 1)))

  expect_equal(
    pf %>% group_by(g) %>% summarise(x = sum(x)) %>% collect(),
    tibble(g = c(1, 2), x = c(3L, 7L))
  )
})

test_that("summarise() forwards .groups", {
  cl <- default_cluster()
  pf <- tibble(
    a = c(1, 1, 1, 1, 2, 2, 2, 2),
    b = c(1, 1, 2, 2, 1, 1, 2, 2),
    x = 1:8
  ) %>%
    group_by(a, b) %>%
    partition(cl)

  res_drop_last <- pf %>%
    summarise(.groups = "drop_last", x = sum(x)) %>%
    collect()
  expect_equal(group_vars(res_drop_last), "a")
  expect_equal(
    arrange(res_drop_last, a, b),
    group_by(
      tibble(a = c(1, 1, 2, 2), b = c(1, 2, 1, 2), x = c(3L, 7L, 11L, 15L)),
      a
    )
  )

  res_drop <- pf %>%
    summarise(x = sum(x), .groups = "drop") %>%
    collect()
  expect_equal(group_vars(res_drop), character())

  res_keep <- pf %>%
    summarise(x = sum(x), .groups = "keep") %>%
    collect()
  expect_equal(group_vars(res_keep), c("a", "b"))
})
