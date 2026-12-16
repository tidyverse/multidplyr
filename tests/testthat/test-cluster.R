test_that("default cluster only creates once", {
  skip_if_no_mizu()
  cl1 <- default_cluster()
  cl2 <- default_cluster()

  expect_identical(cl1, cl2)

  # and errors if you attempt to set n the second time
  expect_snapshot_error(default_cluster(10))
})

test_that("length returns the number of workers", {
  skip_if_no_mizu()
  expect_equal(length(default_cluster()), 2)
})

test_that("cluster has useful print method", {
  skip_if_no_mizu()
  expect_snapshot(default_cluster())
})

test_that("a worker death is reported as such and a dead cluster errors", {
  skip_if_no_mizu()
  cl <- new_cluster(1)

  err <- expect_error(
    cluster_map(cl, 1, function(x) {
      tools::pskill(Sys.getpid(), tools::SIGKILL)
    }),
    "Worker died while computing shards"
  )
  expect_s3_class(err$parent, "mizu_error_worker_died")

  expect_snapshot(cluster_map(cl, 1, identity), error = TRUE)
})

test_that("cluster failures are not reported as remote", {
  skip_if_no_mizu()
  cl <- default_cluster()

  map <- pool_map(cl$pool, .x = 1, .f = mizu_probe)
  mizu::mizu_cancel(map)

  err <- expect_error(collect_map(map), "Cluster failed while computing shards")
  expect_s3_class(err$parent, "mizu_error_cancelled")
})
