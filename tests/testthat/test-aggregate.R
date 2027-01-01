test_that("aggregate_counts sums to package/date via identity", {
  counts <- data.frame(
    binary_name = c("r-cran-ggplot2","r-cran-ggplot2","r-cran-ggplot2","gsl-bin"),
    version = c("v2204","v2004","v2204","x"),
    day = c("2026-05-01","2026-05-01","2026-05-02","2026-05-01"),
    count = c(3L, 4L, 5L, 9L), stringsAsFactors = FALSE)
  ident <- resolve_identities(counts$binary_name, mk_maps(c(ggplot2 = "ggplot2")))
  agg <- aggregate_counts(counts, ident)
  expect_identical(agg$package, c("ggplot2", "ggplot2"))
  expect_identical(agg$date, c("2026-05-01", "2026-05-02"))
  expect_identical(agg$count, c(7L, 5L))  # gsl-bin dropped
})

test_that("aggregate_counts adds up the CRAN and the Bioconductor binaries of one package", {
  counts <- data.frame(
    binary_name = c("r-cran-rbgl", "r-bioc-rbgl", "r-bioc-rbgl"), version = "v",
    day = c("2012-05-16", "2012-05-16", "2026-05-01"), count = c(2L, 3L, 4L),
    stringsAsFactors = FALSE)
  ident <- resolve_identities(counts$binary_name, mk_maps(c(rbgl = "RBGL"), both = c(rbgl = "bioc")))
  agg <- aggregate_counts(counts, ident)
  expect_identical(agg$package, c("rbgl", "rbgl"))
  expect_identical(agg$count, c(5L, 4L))
})

test_that("aggregate_counts warns and drops NA day/count rows instead of silently losing them", {
  counts <- data.frame(binary_name = c("r-cran-a", "r-cran-a"),
                       version = "v", day = c("2026-05-01", NA),
                       count = c(3L, 7L), stringsAsFactors = FALSE)
  ident <- resolve_identities("r-cran-a", mk_maps(c(a = "a")))
  expect_warning(agg <- aggregate_counts(counts, ident), "NA day/count")
  expect_identical(agg$date, "2026-05-01")
  expect_identical(agg$count, 3L)
})
