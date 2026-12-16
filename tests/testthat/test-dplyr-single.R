test_that("verbs pass through to shards", {
  cl <- default_cluster()
  cluster_library(cl, "dplyr")

  pf <- party_df(cl, list(tibble(g = 1, x = 1:2), tibble(g = 2, x = 3:4)))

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

test_that("grouping options and metadata survive shard evaluation", {
  pf <- party_df(
    default_cluster(),
    list(
      tibble(g = c(1, 1), h = c(1, 2), x = 1:2),
      tibble(g = c(2, 2), h = c(1, 2), x = 3:4)
    )
  )

  grouped <- pf %>% group_by(g) %>% group_by(h, .add = TRUE)
  expect_equal(group_vars(grouped), c("g", "h"))

  out <- grouped %>% summarise(total = sum(x))
  expect_equal(group_vars(out), "g")
  expect_equal(
    collect(out) %>% arrange(g, h),
    collect(pf) %>%
      group_by(g, h) %>%
      summarise(total = sum(x)) %>%
      arrange(g, h)
  )
})

test_that("rowwise data stays rowwise across verbs", {
  cl <- default_cluster()
  df <- tibble(a = 1:10, b = 10:1)

  pf <- partition(rowwise(df), cl, n_shards = 2)
  expect_equal(
    pf %>% mutate(m = max(a, b)) %>% mutate(m2 = max(m, 8L)) %>% collect(),
    rowwise(df) %>% mutate(m = max(a, b), m2 = max(m, 8L))
  )
  expect_equal(
    ungroup(pf) %>% mutate(m = max(a, b)) %>% pull(m),
    rep(10L, 10)
  )

  out <- partition(group_by(df, a), cl) %>%
    do(mod = sum(.$b)) %>%
    mutate(total = mod + 1L) %>%
    collect()
  expect_equal(sort(out$total), 2:11)
})

test_that("rowwise ungroup rejects variables", {
  pf <- partition(rowwise(tibble(x = 1:4)), default_cluster())
  expect_error(ungroup(pf, x), "`...` must be empty")
})

test_that("ungroup is local and verbs follow", {
  cl <- default_cluster()

  pf <- party_df(
    cl,
    list(tibble(g = 1, x = 1:2), tibble(g = 2, x = 3:4)),
    groups = "g"
  )
  pf2 <- ungroup(pf)
  expect_equal(group_vars(pf2), character())
  expect_equal(collect(pf2 %>% mutate(y = x + 1))$y, 2:5)
})

test_that("an error in one shard aborts the verb", {
  cl <- default_cluster()

  pf <- partition(tibble(x = 1:10), cl)
  expect_snapshot(pf %>% mutate(y = stop("boom")), error = TRUE)
})

test_that("remote errors keep their full cause chain", {
  cl <- default_cluster()
  pf <- partition(tibble(x = 1:10), cl)

  cluster_assign(cl, msg = strrep("x", 5000))
  on.exit(cluster_rm(cl, "msg"))
  err <- expect_error(pf %>% mutate(y = stop(msg)))
  expect_equal(conditionMessage(err$parent$parent), strrep("x", 5000))

  err <- expect_error(
    pf %>% mutate(y = vctrs::vec_c(x, "a", .ptype = integer()))
  )
  expect_s3_class(err$parent, "dplyr:::mutate_error")
  expect_s3_class(err$parent$parent, "vctrs_error_cast")
})

test_that("tryCatch inside verb expressions works", {
  cl <- default_cluster()

  # regression: rlang errors inside a handler corrupted on workers before
  # mizu's srcref-strip fix (arrived as "bad value")
  pf <- partition(tibble(x = 1:4), cl)
  out <- pf %>%
    mutate(
      y = tryCatch(
        {
          rlang::abort("boom")
        },
        error = function(e) 0
      )
    )
  expect_equal(collect(out)$y, rep(0, 4))
})
