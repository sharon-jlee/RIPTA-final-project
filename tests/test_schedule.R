library(tidyverse)
library(testthat)

source("R/reliability_analysis.R")
source("R/schedule_model.R")

#small test dataset
test_data <- tibble(
  date = as.Date(c("2024-01-01", "2024-01-01","2024-01-02", "2024-01-02")),
  route = c(1, 1, 1, 1),
  direction = rep("Outbound", 4),
  time_period = rep("Afternoon", 4),
  day_type = rep("Weekday", 4),
  delay = c(0, 2, 7, 10)
)

#test that the recommendation buffer is correct
test_that("Recommended buffer is correct", {
  result <- recommend_buffer(test_data,
                             target = 0.75,
                             min_trips = 1)
  expect_equal(result$buffer, 2)
})

#test that training and testing data are separated correctly
test_that("Datasets are split correctly", {
  split <- split_data(test_data, as.Date("2024-01-01"))
  expect_equal(nrow(split$training), 2)
  expect_equal(nrow(split$testing), 2)
})

#test that schedule adjustments work correctly
test_that("Schedule adjustments increase reliability", {
  recommendations <- recommend_buffer(test_data, target = 0.75, min_trips = 1)
  adjusted <- adjust_schedule(test_data, recommendations)
  expect_equal(adjusted$adjusted_delay, c(-2, 0, 5, 8))
  result <- evaluate_adjustment(adjusted)
  expect_equal(result$original_reliability, 0.50)
  expect_equal(result$adjusted_reliability, 0.75)
  expect_equal(result$improvement, 0.25)
})