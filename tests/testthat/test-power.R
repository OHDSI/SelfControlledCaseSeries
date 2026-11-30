library(testthat)

test_that("computeMdrr supports the proportion method", {
  object <- methods::new("SccsIntervalData")
  attr(object, "metaData") <- list(covariateStatistics = tibble::tibble(
    covariateId = 1,
    dayCount = 10,
    observedDayCount = 100,
    observedOutcomeCount = 20
  ))

  result <- computeMdrr(object, exposureCovariateId = 1, method = "proportion")

  expect_named(
    result,
    c("timeExposed", "timeTotal", "propTimeExposed", "events", "mdrr")
  )
  expect_true(is.finite(result$mdrr))
  expect_gt(result$mdrr, 1)
})
