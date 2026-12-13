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

#testing with a smaller dataset (created data points for this)
# Create a small dataset with known values

test_data <- tibble(
  Date = as.Date(rep("2024-01-01", 5)),
  Route = c(1, 1, 1, 2, 2),
  Trip = c(100, 100, 100, 200, 200),
  Direction = rep("South", 5),
  Stop = c("A", "B", "C", "A", "B"),
  Stop.Sequence = c(1, 2, 3, 1, 2),
  Scheduled.Time = ymd_hms(c("2024-01-01 08:00:00",
                             "2024-01-01 08:10:00",
                             "2024-01-01 08:20:00",
                             "2024-01-01 09:00:00",
                             "2024-01-01 09:10:00"),
                           tz = "America/New_York"),
  Delay.Sec = c(60, 180, 300, 120, 60))

test_data <- test_data %>%
  mutate(Actual.Arrival.Time = Scheduled.Time + Delay.Sec)

#testing whether the validate_data works
test_that("Valid data is accepted", {
  expect_equal(validate_data(test_data), TRUE)
})

#testing whether missing columns are detected
test_that("Missing columns have been detected", {
  missing_column <- test_data %>%
    select(-Route)
  expect_error(validate_data(missing_column))
})

#testing whether function can properly see missing variables
test_that("Missing values have been detected", {
  missing_value <- test_data
  missing_value$Delay.Sec[1] <- NA
  expect_error(validate_data(missing_value))
})

#testing whether empty datasets are detected
test_that("Empty datasets have been detected", {
  empty_data <- test_data[0, ]
  expect_error(validate_data(empty_data))
})

#test clean_data
test_that("Data is cleaned accurately", {
  cleaned <- clean_data(test_data)
  expect_equal(nrow(cleaned), 5)
  expect_equal(cleaned$delay, c(1, 3, 5, 2, 1))
  expect_equal(cleaned$day_type, rep("Weekday", 5))
  expect_equal(cleaned$time_period, rep("Morning", 5))
})

#test timepoints grouped into trips is accurate
test_that("Trip grouped data is correct", {
  cleaned <- clean_data(test_data)
  trips <- create_trip_data(cleaned)
  expect_equal(nrow(trips), 2)
  expect_equal(trips$start_delay, c(1, 2))
  expect_equal(trips$end_delay, c(5, 1))
  expect_equal(trips$delay_change, c(4, -1))
  expect_equal(trips$n_timepoints, c(3, 2))
})

#testing whether duplicate timepoints are identified
test_that("Duplicate timepoints produce an error", {
  duplicate_data <- bind_rows(test_data, test_data[1, ])
  expect_error(validate_data(duplicate_data),
               "Duplicate timepoints found")
})