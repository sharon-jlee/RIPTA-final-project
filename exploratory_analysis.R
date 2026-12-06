# STAT 1560 Final Project
# Sharon Lee
# setting up before data analysis

library(tidyverse)
library(lubridate)

# 1. loading january OTP dataset
ripta <- read_csv("data/otp_simulated_january.csv")

# 2. inspecting dataset
dim(ripta)
names(ripta)
glimpse(ripta)
head(ripta)
summary(ripta)
colSums(is.na(ripta))

# 3. arrival delays?
summary(ripta$Delay.Sec)

# converting delay from seconds to minutes
ripta <- ripta %>%
  mutate(delay_min = Delay.Sec / 60)

summary(ripta$delay_min)

# 4. ggplot to visualize the distribution of delays

ggplot(ripta, aes(x = delay_min)) +
  geom_histogram(binwidth = 1) +
  labs(
    title = "The Distribution of RIPTA arrival delays",
    x = "delay (minutes)",
    y = "# of observations"
  ) +
  theme_minimal()
