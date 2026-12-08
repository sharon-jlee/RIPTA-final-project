library(tidyverse)
library(lubridate)

source("R/data_preparation.R")

#loading in the data
raw_data <- load_data()

#validating the data
validate_data(raw_data)

#cleaning the data
cleaned_data <- clean_data(raw_data)

#creating data for each trip (not each timepoint)
trip_data <- create_trip_data(cleaned_data)

#running reliability tests
source("R/reliability_analysis.R")

#testing reliability by route
route_results <- summarize_reliability(trip_data, "route")

route_results <- route_results %>%
  arrange(on_time_rate)

print(route_results)

#testing reliability by what time of day it is
time_results <- summarize_reliability(trip_data, "time_period")

print(time_results)

#testing reliability by what day of the week it is
day_results <- summarize_reliability(trip_data, "day")

print(day_results)

#testing reliability by weekday vs weekend
day_type_results <- summarize_reliability(trip_data, "day_type")

print(day_type_results)

#testing reliability with all of these conbimed
combined_results <- summarize_reliability(
  trip_data,
  c("route", "direction", "time_period", "day_type"))

print(combined_results)

#identifying the 5 least reliable groupings from testing
worst_groups <- combined_results %>%
  filter(n_trips >= 20) %>%
  arrange(on_time_rate) %>%
  head(5)

print(worst_groups)