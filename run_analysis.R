library(tidyverse)
library(lubridate)

source("R/data_preparation.R")
source("R/visualizations.R")
source("R/schedule_model.R")
source("R/reliability_analysis.R")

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

#the main function that runs the entire RIPTA reliability analysis
analysis <- function(raw_data, cutoff, target = 0.80) {
  #prepping the data
  cleaned_data <- clean_data(raw_data)
  trip_data <- create_trip_data(cleaned_data)
  
  #analyze reliability
  route_results <- summarize_reliability(trip_data, "route")
  time_results <- summarize_reliability(trip_data, "time_period")
  day_results <- summarize_reliability(trip_data, "day")
  day_type_results <- summarize_reliability(trip_data, "day_type")
  
  combined_results <- summarize_reliability(
    trip_data,
    c("route", "direction", "time_period", "day_type"))
  
  worst_groups <- combined_results %>%
    filter(n_trips >= 20) %>%
    arrange(on_time_rate) %>%
    head(5)
  
  #split the data into training/testing
  split <- split_data(trip_data, cutoff)
  training <- split$training
  testing <- split$testing
  
  #recommendations for schedule adjustments
  recommendations <- recommend_buffer(training, target = target)
  
  #then evaluate the schedule adjustments
  adjusted_data <- adjust_schedule(testing, recommendations)
  evaluation <- evaluate_adjustment(adjusted_data)
  
  #compare different reliability values
  test_results <- bind_rows(
    compare_scenarios(training, testing, 0.75),
    compare_scenarios(training, testing, 0.80),
    compare_scenarios(training, testing, 0.90))
  
  #check which are the largest recommendation changes
  largest_adjustments <- recommendations %>%
    arrange(desc(buffer), desc(target_delay)) %>%
    head(10)
  
  #all results
  return(list(
    trip_data = trip_data,
    route_results = route_results,
    time_results = time_results,
    day_results = day_results,
    day_type_results = day_type_results,
    combined_results = combined_results,
    worst_groups = worst_groups,
    training = training,
    testing = testing,
    recommendations = recommendations,
    adjusted_data = adjusted_data,
    evaluation = evaluation,
    test_results = test_results,
    largest_adjustments = largest_adjustments
  ))
}

#load the data
raw_data <- load_data()

#run the entire RIPTA analysis
#after testing just january, changed the dataset to go up to april
results <- analysis(raw_data, as.Date("2024-04-30"))

#before combining all visualizations make time-period chronological
time_results <- results$time_results %>%
  mutate(time_period = factor(
    time_period,
    levels = c("Overnight", "Morning", "Mid day",
               "Afternoon", "Evening")))

#visualize reliability
print(plot_reliability(time_results, "time_period"))
print(plot_reliability(results$day_type_results, "day_type"))
print(plot_reliability(results$day_results, "day"))

#visualize delay
print(plot_delays(results$trip_data))

#visualize schedule adjustment
print(plot_adjustment(results$evaluation))

#visualize the reliability
print(plot_scenarios(results$test_results))

#checks to make sure functions all work properly and data wasn't lost
#no trips were lost when data was split
nrow(results$training) + nrow(results$testing) == nrow(results$trip_data)

#training and testing dates/data are separate
max(results$training$date) < min(results$testing$date)

#buffers are between 0-10 inclusive
all(results$recommendations$buffer >= 0 & results$recommendations$buffer <= 10)