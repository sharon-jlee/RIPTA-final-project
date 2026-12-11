#loads the RIPTA dataset
#after testing for just january loaded the whole dataset
load_data <- function() {
  data <- read_csv(
    "data/otp_simulated.csv",
    locale = locale(tz = "America/New_York"))
  return(data)
}

#checking if the data is valid for this project
validate_data <- function(data) {
  required_columns <- c("Date", "Route", "Trip", "Direction","Stop",
                        "Stop.Sequence", "Scheduled.Time","Actual.Arrival.Time",
                        "Delay.Sec")
  if (!all(required_columns %in% names(data))) {
    stop("Missing the required columns")
  }
  if (nrow(data) == 0) {
    stop("The dataset is empty")
  }
  if (any(is.na(data[required_columns]))) {
    stop("Missing values in required columns")
  }
  return(TRUE)
}

#turning each hour into time periods that i pre-determined
categorize_time <- function(hour) {
  time_period <- case_when(
    hour < 6 ~ "Overnight",
    hour < 10 ~ "Morning",
    hour < 15 ~ "Mid day",
    hour < 19 ~ "Afternoon",
    hour < 24 ~ "Evening"
  )
  return(time_period)
}

#categorizing days as weekday/weekend
#start each week on Monday so if it's less than 5 it is a weekday, if not
#it is a weekend
categorize_day <- function(date) {
  day <- wday(date, week_start = 1)
  day_type <- if_else(
    day <= 5, "Weekday", "Weekend")
  return(day_type)
}

#cleaning the data
clean_data <- function(data) {
  #using validate_data function
  validate_data(data)
  
  cleaned_data <- data %>%
    select(date = Date,
           route = Route,
           trip = Trip,
           direction = Direction,
           stop = Stop,
           stop_sequence = Stop.Sequence,
           scheduled_time = Scheduled.Time,
           actual_time = Actual.Arrival.Time,
           delay_sec = Delay.Sec) %>%
    mutate(delay = delay_sec / 60,
           day = wday(date, label = TRUE, week_start = 1),
           day_type = categorize_day(date),
           hour = hour(scheduled_time),
           time_period = categorize_time(hour))
  return(cleaned_data)
}

#want to convert data points from one row per recorded time to 
#one row per bus ride (entirety of bus trips)
create_trip_data <- function(data) {
  
  trip_data <- data %>%
    arrange(stop_sequence) %>%
    group_by(date, route, trip, direction) %>%
    summarize(
      start_time = first(scheduled_time),
      end_time = last(scheduled_time),
      start_stop = first(stop),
      end_stop = last(stop),
      start_delay = first(delay),
      end_delay = last(delay),
      n_timepoints = n()
    ) %>%
    ungroup() %>%
    mutate(
      delay_change = end_delay - start_delay,
      delay = end_delay,
      hour = hour(start_time),
      day = wday(date, label = TRUE, week_start = 1),
      day_type = categorize_day(date),
      time_period = categorize_time(hour)
    )
  
  return(trip_data)
}