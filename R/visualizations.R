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