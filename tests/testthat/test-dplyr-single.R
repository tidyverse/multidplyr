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

test_that("large results keep plain names and row names", {
  cl <- default_cluster()
  pf <- partition(tibble(x = runif(1e4)), cl, n_shards = 1)
  shard <- (pf %>% mutate(y = x + 1))$shards[[1]]
  # A result this size returns in shared memory, where a view serialises as
  # a reference instead of its values
  expect_identical(serialize(names(shard), NULL), serialize(c("x", "y"), NULL))
  expect_identical(attr(shard, "row.names"), 1:10000)
})

test_that("large grouped results collect without shared-memory references", {
  skip_on_cran()
  cl <- default_cluster()
  df <- tibble(g = rep(1:2, each = 5e3), x = runif(1e4))
  pf <- partition(group_by(df, g), cl, n_shards = 1)
  plain <- function(x, value) {
    identical(serialize(x, NULL), serialize(value, NULL))
  }
  drop <- function(x) attr(dplyr::group_data(collect(x)), ".drop")

  out <- pf %>% mutate(y = x + 1)
  expect_true(plain(group_vars(out), "g"))
  expect_true(plain(drop(out), TRUE))
  expect_true(plain(drop(head(out)), TRUE))

  joined <- pf %>% left_join(tibble(g = 1:2, z = 1:2), by = "g", copy = TRUE)
  expect_true(plain(group_vars(joined), "g"))
  expect_true(plain(drop(joined), TRUE))
})

test_that("columns a verb leaves untouched are not sent back", {
  cl <- default_cluster()
  df <- tibble(g = rep(c("a", "b", "c"), 4), x = 1:12, y = x * 2)
  pf <- partition(group_by(df, g), cl)
  same <- function(new, old) {
    all(mapply(rlang::is_reference, new, old))
  }
  col <- function(pf, name) lapply(pf$shards, `[[`, name)

  out <- pf %>% mutate(x = x + 1L, z = x - mean(x))
  expect_true(same(col(out, "g"), col(pf, "g")))
  expect_true(same(col(out, "y"), col(pf, "y")))
  expect_false(same(col(out, "x"), col(pf, "x")))
  expect_equal(
    out %>% collect() %>% arrange(g, y),
    df %>% group_by(g) %>% mutate(x = x + 1L, z = x - mean(x)) %>% arrange(g, y)
  )

  out <- pf %>% select(key = g, y, x) %>% rename(why = y)
  expect_true(same(col(out, "key"), col(pf, "g")))
  expect_true(same(col(out, "why"), col(pf, "y")))
  expect_equal(group_vars(out), "key")
  expect_equal(
    out %>% collect() %>% arrange(key, x),
    df %>% group_by(g) %>% select(key = g, why = y, x) %>% arrange(key, x)
  )

  out <- ungroup(pf) %>% mutate(y2 = y) %>% select(-g)
  expect_equal(
    out %>% collect() %>% arrange(x),
    df %>% mutate(y2 = y) %>% select(-g)
  )
})

test_that("verbs keep the class of the data when no column is new", {
  cl <- default_cluster()
  df <- data.frame(g = c("a", "b", "a"), x = 1:3)

  out <- partition(df, cl) %>% select(x, g)
  expect_identical(collect(out), df[c("x", "g")])
  expect_identical(collect(filter(out, x > 3)), df[0, c("x", "g")])
})

test_that("verbs keep a class whose reconstruct method needs a carried column", {
  cl <- new_cluster(1)
  cluster_map(cl, 1, function(i) {
    registerS3method(
      "dplyr_reconstruct",
      "keyed_df",
      function(data, template) {
        if ("key" %in% names(data)) {
          class(data) <- class(template)
        }
        data
      },
      envir = asNamespace("dplyr")
    )
  })
  df <- structure(
    data.frame(key = 1:4, x = 4:1),
    class = c("keyed_df", "data.frame")
  )
  pf <- partition(df, cl)

  for (out in list(mutate(pf, y = x * 2), rename(pf, z = x), select(pf, x))) {
    expect_s3_class(out$shards[[1]], "keyed_df")
  }
})

test_that("verbs keep row names", {
  pf <- partition(mtcars, default_cluster())

  expect_identical(collect(select(pf, mpg, cyl)), select(mtcars, mpg, cyl))
  expect_identical(collect(rename(pf, m = mpg)), rename(mtcars, m = mpg))
  expect_identical(
    collect(mutate(pf, mpg = mpg * 2, kpl = mpg / 2.35)),
    mutate(mtcars, mpg = mpg * 2, kpl = mpg / 2.35)
  )
  expect_identical(collect(filter(pf, cyl == 4)), filter(mtcars, cyl == 4))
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

test_that("grouping by existing columns does not use the workers", {
  cl <- default_cluster()
  df <- tibble(
    g = c(1, 1, 2, 2),
    f = factor(c("a", "a", "b", "b"), levels = c("a", "b", "c")),
    x = 1:4
  )
  pf <- partition(df, cl)
  local_mocked_bindings(shard_call = function(...) abort("Used the workers."))

  grouped <- group_by(pf, g)
  expect_identical(grouped$shards, pf$shards)
  expect_equal(group_vars(grouped), "g")
  expect_equal(group_vars(group_by(grouped, f)), "f")
  expect_equal(group_vars(group_by(grouped, f, .add = TRUE)), c("g", "f"))
  expect_equal(collect(group_by(pf, g, f)), group_by(df, g, f))
  expect_equal(
    collect(group_by(pf, f, .drop = FALSE)),
    group_by(df, f, .drop = FALSE)
  )

  rowwise <- partition(dplyr::rowwise(df, x), cl)
  expect_equal(collect(group_by(rowwise, g)), group_by(df, g))
  expect_equal(
    collect(group_by(rowwise, g, .add = TRUE)),
    group_by(dplyr::rowwise(df, x), g, .add = TRUE)
  )
})

test_that("any other grouping is left to dplyr on the workers", {
  cl <- default_cluster()
  df <- tibble(g = c(1, 1, 2, 2), x = 1:4)
  pf <- partition(df, cl)

  expect_equal(collect(group_by(pf, big = x > 2)), group_by(df, big = x > 2))
  expect_equal(collect(group_by(pf, .data$g)), group_by(df, .data$g))
  expect_equal(collect(group_by(pf, g, , x)), group_by(df, g, , x))
  expect_equal(collect(group_by(group_by(pf, g))), df)
  expect_error(group_by(pf, g, g), "must not be duplicated")

  # Only the workers turn these shards into the plain tibbles dplyr returns
  cars <- partition(mtcars, cl, n_shards = 1)
  expect_s3_class(collect(ungroup(group_by(cars, cyl))), "tbl_df")
  tagged <- party_df(cl, list(structure(df, tag = "x")))
  expect_null(attr(collect(ungroup(group_by(tagged, g))), "tag"))
})

test_that("grouping drop option survives subsequent verbs", {
  cl <- default_cluster()
  df <- tibble(g = factor("a", levels = c("a", "b")))

  pf <- partition(df, cl, n_shards = 1) %>%
    group_by(g, .drop = FALSE)

  expect_equal(
    collect(summarise(pf, n = dplyr::n())),
    summarise(group_by(df, g, .drop = FALSE), n = dplyr::n())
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

  err <- expect_error(pf %>% mutate(y = stop("boom")))
  expect_equal(conditionMessage(err$parent$parent), "boom")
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
