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

#boxplot to show delays
plot_delays <- function(data) {
  ggplot(data, aes(x = time_period, y = delay)) +
    geom_boxplot(fill = "red") +
    scale_x_discrete(limits = c("Overnight", "Morning", "Mid day","Afternoon", 
                                "Evening")) +
    coord_cartesian(ylim = c(-10, 25)) +
    labs(title = "Distribution of delays depending on time of day",
         x = "Time of day",
      y = "Delay (minutes)") +
    theme_minimal()
}