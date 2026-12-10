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

#plot to compare reliability before and after schedule is adjusted
plot_adjustment <- function(data) {
  plot_data <- tibble(
    schedule = c("Original", "Adjusted"),
    reliability = c(data$original_reliability,
                    data$adjusted_reliability))

  ggplot(plot_data, aes(x = schedule, y = reliability)) +
    geom_col(fill = "blue") +
    scale_y_continuous(labels = scales::label_percent(),
                       limits = c(0, 1)) +
    labs(title = "Reliability Before and After Schedule Adjustments",
         x = "Schedule",
         y = "Rate of On-Time") +
    theme_minimal()
}

#visualization for the trade-off between reliability and added time based on
#recommendations
plot_scenarios <- function(data) {
  ggplot(data, aes(x = average_buffer,
                   y = adjusted_reliability)) +
    geom_line(color = "blue") +
    geom_point(color = "blue", size = 3) +
    #vjust positions the labels above each respective reliability point
    geom_text(aes(label = scales::percent(target)), vjust = -1) +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(title = "Trade-Off between Reliability and Added Time",
         x = "Average Additional Minutes Added",
         y = "Reliability") +
    theme_minimal()
}