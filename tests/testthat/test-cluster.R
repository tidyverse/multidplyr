test_that("default cluster only creates once", {
  cl1 <- default_cluster()
  cl2 <- default_cluster()

  expect_identical(cl1, cl2)

  # and errors if you attempt to set n the second time
  expect_snapshot_error(default_cluster(10))
})

test_that("length returns the number of workers", {
  expect_equal(length(default_cluster()), 2)
})

test_that("new_cluster validates the number of workers", {
  expect_snapshot(error = TRUE, {
    new_cluster(1.5)
    new_cluster(0)
    new_cluster("a")
    new_cluster(2^31)
  })
  expect_error(new_cluster(65), "Can't create a cluster of 65 workers")
})

test_that("cluster has useful print method", {
  expect_snapshot(default_cluster())
})

test_that("a worker death is reported as such and a dead cluster errors", {
  skip_on_cran()
  cl <- new_cluster(1)

  err <- expect_error(
    cluster_map(cl, 1, function(x) {
      # SIGKILL is NA on Windows, where pskill() then does nothing; any
      # non-NA signal there is a hard TerminateProcess
      signal <- if (is.na(tools::SIGKILL)) tools::SIGTERM else tools::SIGKILL
      tools::pskill(Sys.getpid(), signal)
    }),
    "Worker died while computing shards"
  )
  expect_s3_class(err$parent, "mizu_error_worker_died")

  expect_snapshot(cluster_map(cl, 1, identity), error = TRUE)
})

test_that("cluster failures are not reported as remote", {
  cl <- default_cluster()

  map <- pool_map(cl$pool, .x = 1, .f = identity)
  mizu::mizu_cancel(map)

  err <- expect_error(collect_map(map), "Cluster failed while computing shards")
  expect_s3_class(err$parent, "mizu_error_cancelled")
})
