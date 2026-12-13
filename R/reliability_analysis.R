#' calculate bus reliability
#'
#' @description calculates the proportion of trips arriving less than a 
#' specific number of minutes late.
#'
#' @param delay vector of delays in minutes
#' @param threshold maximum acceptable lateness in minutes with 5 as default
#'
#' @return proportion of trips meeting this threshold
#'
#' @examples
#' calculate_reliability(c(2, 4, 7, 1, 12))
calculate_reliability <- function(delay, threshold = 5) {
  reliability <- mean(delay <= threshold)
  return(reliability)
}

#' summarize reliability across different factors
#'
#' @description calculates reliability for individual factors or groupings
#'of factors.
#'
#' @param data df containing trip observations
#' @param group_vars vector of grouping column names
#' @param threshold maximum acceptable lateness in minutes default is 5
#'
#' @return df containing the grouping columns, n_trips, mean_delay, median_delay,
#' sd_delay, on_time_rate, severe_delay_rate, and mean_delay_change
#'
#' @examples
#' summarize_reliability(trip_data, "route")
#' summarize_reliability(trip_data, "time_period")
summarize_reliability <- function(data, group_vars, threshold = 5) {
  results <- data %>%
    group_by(across(all_of(group_vars))) %>%
    summarize(n_trips = n(),
              mean_delay = mean(delay),
              median_delay = median(delay),
              sd_delay = sd(delay),
              on_time_rate = calculate_reliability(delay, threshold),
              severe_delay_rate = mean(delay > 10),
              mean_delay_change = mean(delay_change)) %>%
    ungroup()
  return(results)
}