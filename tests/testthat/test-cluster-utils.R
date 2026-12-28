test_that("cluster_assign values are visible inside verbs", {
  cl <- default_cluster()
  cluster_assign(cl, a = 100)
  on.exit(cluster_rm(cl, "a"))

  pf <- partition(tibble(x = 1:4), cl)
  expect_equal(collect(pf %>% mutate(y = x + a))$y, 101:104)
})

test_that("cluster_copy copies values from an environment", {
  cl <- default_cluster()
  f <- function(x) x * 2
  cluster_copy(cl, "f")
  on.exit(cluster_rm(cl, "f"))

  pf <- partition(tibble(x = 1:4), cl)
  expect_equal(collect(pf %>% mutate(y = f(x)))$y, c(2, 4, 6, 8))
})

test_that("registered values can't shadow functions the engine uses", {
  cl <- default_cluster()
  shadow <- function(...) stop("shadowed")
  engine <- c(
    "list",
    "names",
    "match",
    "length",
    "vapply",
    "unclass",
    "inherits",
    "is.na",
    "is.data.frame"
  )
  cluster_assign(cl, !!!set_names(rep(list(shadow), length(engine)), engine))
  on.exit(cluster_rm(cl, engine))

  df <- tibble(g = c(1, 1, 2), x = 1:3)
  pf <- partition(group_by(df, g), cl)
  expect_equal(collect(pf %>% mutate(y = x + 1L))$y, 2:4)
  expect_equal(
    collect(pf %>% left_join(tibble(g = 1, z = 2), by = "g", copy = TRUE))$z,
    c(2, 2, NA)
  )
  expect_equal(cluster_map(cl, 1:2, function(i) i + 1L), list(2L, 3L))
})

test_that("cluster_assign accepts POSIXlt, record and version values", {
  cl <- default_cluster()
  values <- list(
    lt = as.POSIXlt(as.POSIXct("2020-01-01", tz = "UTC") + 0:3 * 3600),
    r = vctrs::new_rcrd(list(a = 1:4, b = 4:1)),
    v = package_version("1.2.3")
  )
  cluster_assign(cl, !!!values)
  on.exit(cluster_rm(cl, names(values)))

  expect_equal(
    cluster_map(cl, 1, function(i) list(lt = lt, r = r, v = v)),
    list(values)
  )
  expect_equal(
    cluster_map(cl, 1, function(i) format(lt[2])),
    list(format(values$lt[2]))
  )
})

test_that("cluster_rm removes values again", {
  cl <- default_cluster()
  cluster_assign(cl, a = 1)
  cluster_rm(cl, "a")

  pf <- partition(tibble(x = 1), cl)
  expect_snapshot(pf %>% mutate(y = x + a), error = TRUE)
})

test_that("cluster_library checks its cluster", {
  expect_error(cluster_library(NULL, "stats"), "is_cluster")
})

test_that("cluster_library makes package functions available in verbs", {
  cl <- default_cluster()
  cluster_library(cl, "tools")

  pf <- partition(tibble(x = "hello world"), cl)
  expect_equal(collect(pf %>% mutate(y = toTitleCase(x)))$y, "Hello World")
})

test_that("cluster_assign snapshots environments", {
  cl <- default_cluster()
  e <- new.env()
  e$x <- 1
  cluster_assign(cl, e = e)
  on.exit(cluster_rm(cl, "e"))

  e$x <- 2
  f <- function(i) e$x
  environment(f) <- globalenv()
  expect_equal(cluster_map(cl, 1, f), list(1))
})

test_that("cluster_assign snapshots shared results", {
  source <- new_cluster(1)
  probe <- new_cluster(1)
  cluster_assign(source, big = 1:100)
  on.exit(cluster_rm(source, "big"))

  shared <- cluster_map(source, 1, function(i) big)[[1]]
  cluster_assign(probe, copy = shared)
  rm(shared)
  cluster_rm(source, "big")
  gc()

  expect_equal(
    cluster_map(probe, 1, function(i) length(copy)),
    list(100L)
  )
})

test_that("cluster_assign snapshots worker-produced attributes", {
  source <- new_cluster(1)
  probe <- new_cluster(1)
  value <- cluster_map(source, 1, function(i) {
    structure(1, value = mori::share(as.numeric(1:100)))
  })[[1]]
  cluster_assign(probe, copy = value)
  rm(value)
  invisible(cluster_map(source, 1, function(i) gc()))
  gc()

  expect_equal(
    cluster_map(probe, 1, function(i) sum(attr(copy, "value"))),
    list(5050)
  )
})

test_that("cluster_assign snapshots worker-produced environments", {
  source <- new_cluster(1)
  probe <- new_cluster(1)
  value <- cluster_map(source, 1, function(i) {
    e <- new.env()
    e$value <- mori::share(as.numeric(1:100))
    e
  })[[1]]
  cluster_assign(probe, copy = value)
  rm(value)
  invisible(cluster_map(source, 1, function(i) gc()))
  gc()

  expect_equal(
    cluster_map(probe, 1, function(i) sum(copy$value)),
    list(5050)
  )
})

test_that("cluster_assign snapshots worker-produced closures", {
  source <- new_cluster(1)
  probe <- new_cluster(1)
  value <- cluster_map(source, 1, function(i) {
    x <- mori::share(as.numeric(1:100))
    function() x
  })[[1]]
  # Source references would otherwise trigger the environment guard
  attributes(value) <- NULL
  cluster_assign(probe, copy = value)
  rm(value)
  invisible(cluster_map(source, 1, function(i) gc()))
  gc()

  expect_equal(
    cluster_map(probe, 1, function(i) sum(copy())),
    list(5050)
  )
})

test_that("cluster_assign snapshots closure environments", {
  cl <- default_cluster()
  f <- local({
    x <- 1
    function() x
  })
  cluster_assign(cl, f = f)
  on.exit(cluster_rm(cl, "f"))

  environment(f)$x <- 2
  g <- function(i) f()
  environment(g) <- globalenv()
  expect_equal(cluster_map(cl, 1, g), list(1))
})

test_that("values assigned together keep a shared environment", {
  cl <- default_cluster()
  counter <- local({
    n <- 0
    list(inc = function() n <<- n + 1, get = function() n)
  })
  cluster_assign(cl, inc = counter$inc, get = counter$get)
  on.exit(cluster_rm(cl, c("inc", "get")))

  f <- function(i) {
    inc()
    get()
  }
  environment(f) <- globalenv()
  expect_equal(cluster_map(cl, 1, f), list(1))
})

test_that("cluster_assign preserves lazy binding errors", {
  cl <- default_cluster()
  e <- new.env()
  delayedAssign("x", stop("boom"), assign.env = e)
  cluster_assign(cl, e = e)
  on.exit(cluster_rm(cl, "e"))

  f <- function(i) tryCatch(e$x, error = conditionMessage)
  environment(f) <- globalenv()
  expect_equal(cluster_map(cl, 1, f), list("boom"))
})

test_that("cluster_assign keeps missing arguments in closure environments", {
  cl <- default_cluster()
  adder <- function(a, b) function(x) x + a
  cluster_assign(cl, add = adder(1))
  on.exit(cluster_rm(cl, "add"))

  f <- function(i) add(i)
  environment(f) <- globalenv()
  expect_equal(cluster_map(cl, 1, f), list(2))
})

test_that("cluster_assign does not warn when it reads a failed promise again", {
  cl <- default_cluster()
  e <- new.env()
  delayedAssign("x", stop("boom"), assign.env = e)
  on.exit(cluster_rm(cl, "e"))

  cluster_assign(cl, e = e)
  expect_no_warning(cluster_assign(cl, e = e))
})
