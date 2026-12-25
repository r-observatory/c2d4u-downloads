# The monthly update and the backfill run the suite before they start. A column
# without a description must fail a pull request there, and never stop them.
.workflow <- function(file) {
  yaml::read_yaml(normalizePath(file.path("..", "..", ".github", "workflows", file)))
}
.suite_step <- function(steps) {
  suite <- Filter(function(x) identical(x$run, "Rscript tests/testthat.R"), steps)
  expect_length(suite, 1L)
  suite[[1]]
}
.packages <- function(steps) {
  Filter(function(x) isTRUE(grepl("setup-r-dependencies", x$uses)), steps)[[1]]$with$packages
}

test_that("a missing description fails a pull request, not the update or the backfill", {
  monthly <- .workflow("update.yml")$jobs$update$steps
  backfill <- .workflow("backfill.yml")$jobs$enumerate$steps
  expect_equal(.suite_step(monthly)$env$SKIP_DICTIONARY_TEST, "true")
  expect_equal(.suite_step(backfill)$env$SKIP_DICTIONARY_TEST, "true")

  wf <- .workflow("test.yml")
  on <- if (!is.null(wf[["on"]])) wf[["on"]] else wf[["TRUE"]]
  expect_setequal(names(on), c("pull_request", "push"))
  expect_equal(on$push$branches, "main")
  expect_null(.suite_step(wf$jobs$test$steps)$env)
  # The same packages as the two jobs that publish.
  expect_equal(.packages(wf$jobs$test$steps), .packages(monthly))
  expect_equal(.packages(wf$jobs$test$steps), .packages(backfill))
})
