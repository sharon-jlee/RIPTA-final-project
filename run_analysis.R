library(tidyverse)
library(lubridate)

source("R/data_preparation.R")
source("R/visualizations.R")
source("R/schedule_model.R")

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

#had to add this so bars in the bar graph are chronological (not alphabetical)
time_results <- time_results %>%
  mutate(time_period = factor(
    time_period,
    levels = c("Overnight", "Morning", "Mid day",
               "Afternoon", "Evening")))

#plotting reliability based on what time of day
plot_reliability(time_results, "time_period")

#plotting reliability based on weekday vs weekend
plot_reliability(day_type_results, "day_type")

#plotting reliability based on which day of the week
plot_reliability(day_results, "day")

#plotting the delays of trips in a boxplot
plot_delays(trip_data)

#splitting the data into training and testing
split <- split_data(trip_data, as.Date("2024-01-24"))

training <- split$training
testing <- split$testing

#calculating recommended schedule adjustments
recommendations <- recommend_buffer(training)
print(recommendations)

#schedule adjustments to testing data based on recommendations
adjusted_data <- adjust_schedule(testing, recommendations)
head(adjusted_data)

#evaluate the schedule adjustments
evaluation <- evaluate_adjustment(adjusted_data)
print(evaluation)

#comparing different reliability levels (75/80/90) from R/schedule_model.R
test_75 <- compare_scenarios(training, testing, 0.75)
test_80 <- compare_scenarios(training, testing, 0.80)
test_90 <- compare_scenarios(training, testing, 0.90)

#combines the results 
test_results <- bind_rows(
  test_75,
  test_80,
  test_90
)
print(test_results)

#visualization of schedule adjustments
print(plot_adjustment(evaluation))

#compare schedule adjustment scenarios
print(plot_scenarios(test_results))

#identify route groups that need the most schedule adjustments
#sorting from largest to smallest buffer
largest_adjustments <- recommendations %>%
  arrange(desc(buffer), desc(target_delay)) %>%
  head(10)
print(largest_adjustments)