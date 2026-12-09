#calculating the proportion of bus trips that arrive on time
calculate_reliability <- function(delay, threshold = 5) {
  reliability <- mean(delay <= threshold)
  return(reliability)
}

#summarizes the reliability of a trip based on some variables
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

#reliability bar graph

plot_reliability <- function(data, group_var) {
  ggplot(data, aes(x = .data[[group_var]], 
                   y = on_time_rate)) +
    geom_col(fill = "blue") +
    labs(title = "RIPTA Reliability",
         x = group_var,
         y = "Rate of On-Time") +
    scale_y_continuous(labels = scales::label_percent()) +
    theme_minimal()
}