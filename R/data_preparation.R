#' load RIPTA data
#'
#' @description this function loads the entire January-May RIPTA dataset
#'
#' @return df that contains the original timepoint observations
#'
#' @examples
#' raw_data <- load_data()
load_data <- function() {
  data <- read_csv(
    "data/otp_simulated.csv",
    locale = locale(tz = "America/New_York"))
  return(data)
}

#' validate RIPTA data
#'
#' @description checks whether the dataset contains the required columns, 
#' has observations, and has no missing required values or duplicate timepoints
#'
#' @param data is a data frame containing the original RIPTA data
#'
#' @return TRUE if the dataset passes the checks
#' stops with an error if a check fails
#'
#' @examples
#' validate_data(raw_data)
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
  #check for duplicate timepoints
  if (anyDuplicated(data[c("Date", "Route", "Trip",
                           "Stop.Sequence")]) > 0) {
    stop("Duplicate timepoints found")
  }
  return(TRUE)
}

#' categorize the time of day
#'
#' @description categorizes hours into five different time periods
#'
#' @param hour vector of hours from 0 to 23
#'
#' @return character vector containing Overnight, Morning,
#' Mid day, Afternoon, or Evening
#'
#' @examples
#' categorize_time(c(3, 8, 12, 16, 21))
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

#' categorize the day type
#'
#' @description determines whether a date is a weekday or weekend
#'
#' @param date a cector of date values
#'
#' @return character vector containing Weekday or Weekend
#'
#' @examples
#' categorize_day(as.Date("2024-01-01"))
categorize_day <- function(date) {
  day <- wday(date, week_start = 1)
  day_type <- if_else(
    day <= 5, "Weekday", "Weekend")
  return(day_type)
}

#' cleaning RIPTA data
#'
#' @description validates the data, chooses relevant columns,
#' converts delays into minutes, and categorizes observations
#' by time of day and day type
#'
#' @param data data frame containing the original RIPTA data
#'
#' @return df containing date, route, trip, direction,
#' stop, stop_sequence, scheduled_time, actual_time,
#' delay_sec, delay, day, day_type, hour, and time_period
#'
#' @examples
#' cleaned_data <- clean_data(raw_data)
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

#' transform timepoint observations into trips
#'
#' @description groups the timepoint observations into individual
#' bus trips and calculates starting and ending delays
#'
#' @param data df of cleaned timepoint observations
#'
#' @return df with a row per trip, date, route, trip, direction, start_time, 
#' end_time, start_stop, end_stop, start_delay, end_delay, n_timepoints,
#' delay_change, delay, hour, day, day_type, and time_period
#'
#' @examples
#' trip_data <- create_trip_data(cleaned_data)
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