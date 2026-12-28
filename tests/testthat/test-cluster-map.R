test_that("results come back in input order", {
  cl <- default_cluster()
  expect_equal(cluster_map(cl, 4:1, function(x) x^2), list(16, 9, 4, 1))
})

test_that("list inputs and additional arguments are supported", {
  cl <- default_cluster()

  expect_equal(
    cluster_map(
      cl,
      list(1:2, 3:4),
      function(x, scale, offset) x * scale + offset,
      scale = 2,
      offset = 1
    ),
    list(c(3, 5), c(7, 9))
  )
})

test_that("empty input returns an empty list", {
  expect_equal(cluster_map(default_cluster(), integer(), identity), list())
})

test_that("errors carry the element index", {
  cl <- default_cluster()
  expect_snapshot(
    cluster_map(cl, 1:3, function(x) if (x == 2) stop("boom") else x),
    error = TRUE
  )
})

test_that("results resembling worker errors are returned unchanged", {
  expected <- structure(
    list(error = NULL),
    class = "multidplyr_worker_error"
  )
  out <- cluster_map(default_cluster(), 1, function(x) expected)
  expect_identical(out, list(expected))
})

test_that("registry values are visible inside .f", {
  cl <- default_cluster()
  cluster_assign(cl, y = 10)
  on.exit(cluster_rm(cl, "y"))

  expect_equal(cluster_map(cl, 1:2, function(x) x + y), list(11, 12))
})

test_that("registry packages are visible inside .f", {
  cl <- default_cluster()
  cluster_library(cl, "tools")

  expect_equal(
    cluster_map(cl, "hello world", function(x) toTitleCase(x)),
    list("Hello World")
  )
})

test_that("results can be materialised for serialisation", {
  cl <- default_cluster()
  cluster_assign(cl, big = runif(1e5))
  on.exit(cluster_rm(cl, "big"))
  # Shared values serialise as only the name of their region
  in_full <- function(x) length(serialize(materialise(x), NULL)) > 8e5

  expect_true(in_full(cluster_map(cl, 1, function(i) runif(1e5))))
  expect_true(in_full(cluster_map(cl, 1, function(i) {
    data.frame(x = runif(1e5))
  })))
  shared <- cluster_map(cl, 1, function(i) big)
  expect_true(mori::is_shared(shared[[1]]))
  expect_false(mori::is_shared(materialise(shared)[[1]]))
  expect_true(in_full(shared))
  expect_true(in_full(cluster_map(cl, 1, function(i) list(big))))
})

test_that("environment and closure results can be materialised", {
  cl <- default_cluster()
  probe <- new_cluster(1)
  cluster_assign(cl, big = runif(100))
  on.exit(cluster_rm(cl, "big"))

  out <- materialise(cluster_map(cl, 1, function(i) {
    e <- new.env()
    e$x <- big
    e
  }))[[1]]

  closure <- materialise(cluster_map(cl, 1, function(i) {
    x <- big
    function() x
  }))[[1]]

  expect_false(mori::is_shared(out$x))
  expect_false(mori::is_shared(environment(closure)$x))
  cluster_rm(cl, "big")
  gc()
  expect_equal(
    cluster_map(probe, list(out), function(e) length(e$x)),
    list(100)
  )
  expect_equal(
    cluster_map(probe, list(closure), function(f) length(f())),
    list(100)
  )
})
