# RIPTA Bus Reliability & Schedule Optimization

**Sharon Lee STAT 1560 Brown University Fall 2026**

## Project Overview

Public transportation is an important community resource that provides individuals with access to education, employment, and everyday necessities. However, inconsistent arrival times can make public transportation unreliable for its passengers.

This project analyzes the reliability of the Rhode Island Public Transit Authority (RIPTA) bus system across different routes, directions, times of day, and days of the week. The project also develops a reusable R analysis function that uses historical delay patterns to recommend and evaluate potential schedule adjustments.

## Research Question

How does RIPTA bus reliability vary across routes, times of day, and days of the week, and how can historical delay patterns be used to recommend and evaluate schedule adjustments that improve on-time performance?

## Dataset

This project uses the provided simulated RIPTA on-time performance dataset covering January 1 through May 31, 2024.

The original dataset contains approximately 2.29 million timepoint observations. These observations are transformed into 337,153 individual bus trips across 57 routes.

The January dataset was initially used to develop and test the functions before running the complete analysis on the January–May dataset.

## Components of the Repository

If these libraries aren't already installed, run:

```         
install.packages(c("tidyverse", "lubridate", "testthat"))
```

R/data_preparation.R -\> loads, validates, cleans, and transforms time data points into trip level data

R/reliability_analysis.R -\> calculates and summarizes reliability across different factors

R/schedule_model.R -\> splits the data, recommends schedule buffers, adjusts, and evaluates different reliability \#'s

R/visualizations.R -\> displays visualizations of reliability and schedule adjustments

tests/test_preparation.R -\> tests data preparation and trip transformation

tests/test_reliability.R -\> tests reliability calc. and summaries

tests/test_schedule.R -\> tests schedule recommendations and schedule adjustments

exploratory_analysis.R -\> initial analysis of January dataset

run_analysis.R -\> holds the main analysis function

## How to run the analysis

put the `otp_simulated.csv` dataset inside a folder called `data`

run:

```         
source("run_analysis.R")
```

and insividual results can be found through:

```         
results$route_results
results$time_results
results$day_type_results
results$worst_groups
results$recommendations
results$evaluation
results$test_results
results$largest_adjustments
```

#### Reproducibility

The main analysis function can also be run with different cutoff dates and reliability %s. For example, to use a 90% reliability:

```         
results <- analysis(raw_data, as.Date("2024-04-30"), target = 0.90)
```

This allows users to evaluate different schedule adjustments without having to change the individual functions.

## Methodology

### Preparing data

Cleaning data:

The original dataset is validated for missing required columns, missing values, and duplicate timepoints. Delays are converted from seconds to minutes, and observations are categorized by time of day and weekday or weekend (to use these categories to analyze later).

Timepoint observations are grouped into individual bus trips to avoid counting multiple stops from the same trip as independent trips.

### Reliability Analysis

Reliability is the proportion of trips arriving at their final recorded timepoint less than or equal to five minutes late.

Reliability statistics are calculated across different selected factors and also combinations of them. Like route, direction, time period, and type of day.

### Schedule Recommendation Model

The dataset is divided chronologically into training data from January - April and testing data from May.

Historical delay percentiles were used to determine the additional scheduled minutes needed to reach a selected reliability %.

Recommendations are only for groups with at least 20 historical trips and also the max additional minutes is 10 minutes.

The recommended buffers are applied to the testing dataset to calculate hypothetical adjusted delays and evaluate changes in reliability.

Three reliability %s are compared: 75%, 80%, and 90%.

## Testing

Run the tests using:

```         
source("tests/test_preparation.R")
source("tests/test_reliability.R")
source("tests/test_schedule.R")
```

The tests verify data categorization, validation, delay conversion, trip-level transformation, reliability calculations, schedule recommendations, and schedule adjustment calculations.

I also used small test datasets where I already knew what the expected outputs should be. This allowed me to check whether the functions were calculating the correct values rather than just checking if the code ran without errors.

One issue I encountered while testing the schedule recommendation function was that `quantile()` returned a named numerical value, which caused the test to fail even though the numerical answer was correct. I fixed this by adding `names = FALSE` to the function.

Additional checks were used to make sure that trips were not lost or duplicated, training and testing dates did not overlap, and schedule buffers stayed within the specified range.

## Main conclusions

- Afternoon trips had the lowest reliability at 64.3%, with an average delay of 4.35 minutes.

- Weekday trips were less reliable than weekend trips, with rates of being on time of 76.2% and 82.8%.

- Route 35 outbound appeared in 4 of the 5 least reliable route-direction-time-day groupings.

- Using an 80% reliability %, the model increased measured reliability on the testing dataset from 77.4% to 86.0%, with an average additional scheduled time of 1.46 minutes per trip.

- Comparing different reliability targets revealed less returns as more scheduled time was added.

## Limitations

The dataset is simulated and therefore can't be used to report actual RIPTA performance statistics.

The five-minute lateness threshold, minimum group size of 20 trips, and maximum buffer of 10 minutes are analytical decisions that I made and not official RIPTA scheduling standards.

The model doesn't consider passenger demand, operating costs, bus availability, or other factors.

## Work Process

The project was developed using a top-down programming approach. The overall analysis was divided into data preparation, reliability analysis, schedule modeling, evaluation, and visualization.

My initial proposal was more focused on identifying which factors were associated with bus delays. After receiving feedback on my proposal, I decided to expand the project to include a schedule recommendation model so that my analysis could produce potential solutions rather than just identify existing problems.

I started by working with the smaller January dataset to make it easier to develop and troubleshoot my functions. I tested individual functions using smaller datasets with known expected outputs before combining them into one main analysis function.
