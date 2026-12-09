library(tidyverse)
library(testthat)

source("R/reliability_analysis.R")

#testing if reliability is calculated correctly
test_that("Reliability is calculated correct", {
  delays <- c(2, 4, 7, 1, 12)
  expect_equal(calculate_reliability(delays), 0.6)
})

#edge cases testing
test_that("Edge cases are handled correctly", {
  expect_equal(calculate_reliability(c(5)), 1)
  expect_equal(calculate_reliability(c(6)), 0)
  expect_equal(calculate_reliability(c(-2)), 1)
})

#creating a small dataset to test reliability summaries
test_data <- tibble(
  route = c(1, 1, 2, 2),
  delay = c(2, 8, 1, 3),
  delay_change = c(1, 4, -1, 2))

#testing if reliability summaries are correct with a small dataset
test_that("Reliability summaries are correct", {
  results <- summarize_reliability(test_data, "route")
  expect_equal(results$n_trips, c(2, 2))
  expect_equal(results$mean_delay, c(5, 2))
  expect_equal(results$on_time_rate, c(0.5, 1))
  expect_equal(results$mean_delay_change, c(2.5, 0.5))
})