#' run the RIPTA analysis
#'
#' @description connects data preparation, reliability analysis, schedule 
#' recommendations, and schedule evaluation into one reusable function
#'
#' @param raw_data data frame containing original RIPTA observations.
#' @param cutoff date separating training and testing observations.
#' @param target proportion for desired reliability in the main schedule 
#' adjustment default is 0.80
#'
#' @return list with trip_data, route_results, time_results, day_results, 
#' day_type_results, combined_results, worst_groups, training, testing,
#' recommendations, adjusted_data, evaluation, test_results,
#' and largest_adjustments
#'
#' @examples
#' raw_data <- load_data()
#' results <- analysis(raw_data, as.Date("2024-04-30"))
#' results$evaluation
analysis <- function(raw_data, cutoff, target = 0.80) {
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
