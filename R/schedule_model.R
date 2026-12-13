#' split the data
#'
#' @description splits trip data chronologically into training and testing 
#' datasets
#'
#' @param data df for trip observations
#' @param cutoff date separating the training and testing data
#'
#' @return a list containing two dfs: training and testing,
#' both keep the original trip-level columns
#'
#' @examples
#' split_data(trip_data, as.Date("2024-04-30"))
split_data <- function(data, cutoff) {
  training <- data %>%
    filter(date <= cutoff)
  testing <- data %>%
    filter(date > cutoff)
  if (nrow(training) == 0 | nrow(testing) == 0) {
    stop("The training/testing data is empty")
  }
  return(list(training = training, testing = testing))
}

#' recommend schedule buffers
#'
#' @description uses delay percentiles to calculate additional scheduled minutes 
#' for each group of bus trips.
#'
#' @param data df with training trip observations
#' @param target proportion for desired reliability default is 0.80
#' @param threshold maximum acceptable lateness in minutes default is 5
#' @param max_buffer maximum additional scheduled minutes default is 10
#' @param min_trips minimum number of past trips required default is 20
#'
#' @return df containing route, direction, time_period, day_type, n_trips, 
#' target_delay, and buffer
#'
#' @examples
#' recommend_buffer(training, target = 0.80)
recommend_buffer <- function(data, target = 0.80,
                             threshold = 5,
                             max_buffer = 10,
                             min_trips = 20) {
  
  recommendations <- data %>%
    group_by(route, direction, time_period, day_type) %>%
    summarize(
      n_trips = n(),
      target_delay = quantile(delay, target, type = 1, names = FALSE)) %>%
    ungroup() %>%
    filter(n_trips >= min_trips) %>%
    mutate(
      buffer = ceiling(target_delay - threshold),
      buffer = pmax(buffer, 0),
      buffer = pmin(buffer, max_buffer))
  return(recommendations)
}

#' apply schedule adjustments
#'
#' @description match trips with their recommended buffers amounts
#' and calculate hypothetical adjusted delays while assuming
#' actual arrival times are unchanged
#'
#' @param data df with testing trip observations
#' @param recommendations df with recommended buffers.
#'
#' @return df with the original trip columns, n_trips, target_delay, buffer, 
#' has_recommendation, and adjusted_delay
#'
#' @examples
#' adjusted_data <- adjust_schedule(testing, recommendations)
adjust_schedule <- function(data, recommendations) {
  adjusted_data <- data %>%
    left_join(recommendations,
              by = c("route", "direction","time_period", "day_type")) %>%
    mutate(has_recommendation = !is.na(buffer),
           #coalesce function replaces missing buffer values with 0
           buffer = coalesce(buffer, 0),
      adjusted_delay = delay - buffer)
  return(adjusted_data)
}

#' evaluate schedule adjustments
#'
#' @description compares reliability and early arrival rates
#' before and after applying schedule buffers
#'
#' @param data df containing delay, adjusted_delay, and buffer
#' @param threshold value for maximum acceptable lateness in minutes where 
#' default = 5
#'
#' @return df with n_trips, original_reliability, adjusted_reliability, 
#' improvement, average_buffer, original_early_rate, adjusted_early_rate,
#' original_window_rate, and adjusted_window_rate
#'
#' @examples
#' evaluate_adjustment(adjusted_data)
evaluate_adjustment <- function(data, threshold = 5) {
  results <- data %>%
    summarize(
      n_trips = n(),
      original_reliability = calculate_reliability(delay, threshold),
      adjusted_reliability = calculate_reliability(adjusted_delay, threshold),
      improvement = adjusted_reliability - original_reliability,
      average_buffer = mean(buffer),
      #calculate early arrival rates
      original_early_rate = mean(delay < -1),
      adjusted_early_rate = mean(adjusted_delay < -1),
      #calculate reliability within a window
      original_window_rate = mean(delay >= -1 & delay <= threshold),
      adjusted_window_rate = mean(adjusted_delay >= -1 &
                                    adjusted_delay <= threshold))
  return(results)
}

#' evaluate a reliability target
#'
#' @description recommends and evaluates schedule buffers for a selected 
#' reliability target
#'
#' @param training df containing training trip observations
#' @param testing df containing testing trip observations
#' @param target proportion for desired reliability
#'
#' @return a one-row df containing n_trips, original_reliability, 
#' adjusted_reliability, improvement, average_buffer, and target
#'
#' @examples
#' compare_scenarios(training, testing, 0.75)
#' compare_scenarios(training, testing, 0.90)
compare_scenarios <- function(training, testing, target) {
  recommendations <- recommend_buffer(training, target = target)
  adjusted <- adjust_schedule(testing, recommendations)
  results <- evaluate_adjustment(adjusted) %>%
    mutate(target = target)
  return(results)
}