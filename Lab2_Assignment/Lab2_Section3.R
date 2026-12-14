rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(dbplyr)
setwd("/path/to/dir")
dir()

df.uber <- read.csv("uber_ride_booking.csv")

df.uber_clean <- df.uber %>%
  # remove date and time columns
  select(c(-date, -time)) %>%
  # drop data points with missing values (N/A)
  drop_na(avg_VTAT, avg_CTAT, ride_distance, driver_rating, customer_rating, vehicle_type, booking_value, payment_method, hour_of_day)

describe(df.uber_clean)

# set random seed
set.seed(1234)

# sampling 10000 observations (rows) from uber_clean
uber_sample <- sample_n(df.uber_clean, size = 10000)

describe(uber_sample)

#3.1-c: Conduct the test at the 5% significance level and report the test statistic, degrees of freedom, and p-value.

t.test(uber_sample$ride_distance, mu = 25, alternative = "two.sided")

#3.2 


# new dataframe with only cash and credit card payment methods
head(uber_sample)
uber_payment <- uber_sample %>%
  filter(payment_method == "cash" | payment_method == "credit card")

# statistical test 🤪

Cash <- uber_payment %>%
  filter(payment_method == "cash") %>%
  select(booking_value)

Credit <- uber_payment %>%
  filter(payment_method == "credit card") %>%
  select(booking_value)

t.test(Cash, Credit)

# Investigate booking value difference across 3 vehicle categories

###  ggplot2 -- boxplot of customer rating (customer_rating) by vehicle type (vehicle_type) ###
ggplot(data=df.uber_clean, aes(x=vehicle_type, y=booking_value, color=vehicle_type)) + 
  geom_boxplot() +
  labs(x = "Vehicle Type", y = "Booking Value", color = "Vehicle Type") +
  ggtitle("Boxplot of Booking Value by Vehicle Type") + 
  expand_limits(y = 0) +
  scale_x_discrete(
    limits = c("compact SUV", "sedan", "others"),
    labels = c("compact SUV" = "Compact SUV",
               "sedan" = "Sedan",
               "others" = "Others")
  ) +
  scale_color_discrete(
    limits = c("compact SUV", "sedan", "others"),
    labels = c("compact SUV" = "Compact SUV",
               "sedan" = "Sedan",
               "others" = "Others" 
    )
  ) +
  stat_summary(
    fun="median", geom="text", aes(label=format(round(after_stat(y), 4), nsmall = 4)), vjust=-0.5
  )

anova.veh <- aov(booking_value ~ vehicle_type, data = uber_sample)
summary(anova.veh)

tukey.test <- TukeyHSD(anova.veh)
tukey.test
# Shorten county labels for readability
rownames(tukey.test$vehicle_type) <-
  gsub(" Vehicle Type", "", rownames(tukey.test$vehicle_type))
# Increase left margin
par(mar = c(5, 8, 4, 2))
# Plot
plot(tukey.test, cex.axis = 0.8, las = 1)
