library(tidyverse)
library(lubridate)
library(testthat)

source("R/data_preparation.R")

#want to test how I categorized the time categories

test_that("Time categories are correctly allocated", {
  expect_equal(categorize_time(3), "Overnight")
  expect_equal(categorize_time(8), "Morning")
  expect_equal(categorize_time(12), "Mid day")
  expect_equal(categorize_time(16), "Afternoon")
  expect_equal(categorize_time(21), "Evening")
})

#also testing that the way I categorized weekday/weekend is correct

test_that("Categorized days are correct", {
  expect_equal(categorize_day(as.Date("2024-01-01")),
               "Weekday")
  expect_equal(categorize_day(as.Date("2024-01-06")),
               "Weekend")
})