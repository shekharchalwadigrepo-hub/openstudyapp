library(testthat)
library(openstudyapp)

test_that("example_issues returns a data frame", {
  df <- example_issues()
  expect_s3_class(df, "data.frame")
  expect_true(nrow(df) > 0)
  expect_true("severity" %in% names(df))
})

test_that("read_osv_report standardizes columns", {
  path <- system.file("extdata", "example_issues.csv", package = "openstudyapp")
  df <- read_osv_report(path)
  expect_true(all(c("severity", "rule_id", "domain", "message") %in% names(df)))
})
