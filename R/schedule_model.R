#separate the data into training and testing data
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

#recommendation: x amount of minutes for each group
recommend_buffer <- function(data, target = 0.80,
                             threshold = 5,
                             max_buffer = 10,
                             min_trips = 20) {
  
  recommendations <- data %>%
    group_by(route, direction, time_period, day_type) %>%
    summarize(
      n_trips = n(),
      target_delay = quantile(delay, target, type = 1)) %>%
    ungroup() %>%
    filter(n_trips >= min_trips) %>%
    mutate(
      buffer = ceiling(target_delay - threshold),
      buffer = pmax(buffer, 0),
      buffer = pmin(buffer, max_buffer))
  return(recommendations)
}