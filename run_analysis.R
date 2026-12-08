library(tidyverse)
library(lubridate)

source("R/data_preparation.R")

#loading in the data
raw_data <- load_data()

#validating the data
validate_data(raw_data)

#cleaning the data
cleaned_data <- clean_data(raw_data)

#creating data for each trip (not each timepoint)
trip_data <- create_trip_data(cleaned_data)