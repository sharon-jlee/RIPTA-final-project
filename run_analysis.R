library(tidyverse)
library(lubridate)

source("R/data_preparation.R")
source("R/visualizations.R")
source("R/schedule_model.R")
source("R/reliability_analysis.R")
source("R/analysis.R")

#settings
cutoff <- as.Date("2024-04-30")
target <- 0.80

#load raw data
raw_data <- load_data()

#run the whole analysis
results <- analysis(raw_data, cutoff, target)

#display reliability results
print(results$route_results)
print(results$time_results)
print(results$day_results)
print(results$day_type_results)
print(results$combined_results)
print(results$worst_groups)

#displaying schedule adjustment results
print(results$recommendations)
print(results$evaluation)
print(results$test_results)
print(results$largest_adjustments)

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