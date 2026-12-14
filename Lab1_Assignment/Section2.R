rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

df.uber <- read.csv("uber_ride_booking.csv")

df.uber_clean <- df.uber %>%
  # remove date and time columns
  select(c(-date, -time)) %>%
  # drop data points with missing values (N/A)
  drop_na(avg_VTAT, avg_CTAT, ride_distance, driver_rating, customer_rating, vehicle_type, booking_value, payment_method, hour_of_day)

# Returning R data type
for (i in colnames(df.uber_clean)) {
  print(df.uber_clean[2, i])
  print(typeof(df.uber_clean[2, i]))
}

#### Sample std. dev. of avg_CTAT ####

#1. Calculate sample mean
mean_CTAT <- 1/length(df.uber_clean$avg_CTAT)*sum(df.uber_clean$avg_CTAT)

#2. Sum of squared differences between values and mean
paranth_CTAT <- sum((df.uber_clean$avg_CTAT - mean_CTAT)^2)

#3. Sample size - 1
n_minus_CTAT = length(df.uber_clean$avg_CTAT) - 1

#4. Calculate variance with components 2 and 3
var_CTAT = paranth_CTAT / n_minus_CTAT

#5. Calculate the std. dev.
sd_CTAT = sqrt(var_CTAT)


#### Sample std. dev. of booking_value ####

#1. Calculate sample mean
mean_bv <- 1/length(df.uber_clean$booking_value)*sum(df.uber_clean$booking_value)

#2. Sum of squared differences between values and mean
paranth_bv <- sum((df.uber_clean$booking_value - mean_bv)^2)

#3. Sample size - 1
n_minus_bv = length(df.uber_clean$booking_value) - 1

#4. Calculate variance with components 2 and 3
var_bv = paranth_bv / n_minus_bv

#5. Calculate the std. dev.
sd_bv = sqrt(var_bv)


###  ggplot2 -- boxplot of customer rating (customer_rating) by vehicle type (vehicle_type) ###
ggplot(data=df.uber_clean, aes(x=vehicle_type, y=customer_rating, color=vehicle_type)) + 
      geom_boxplot() +
      labs(x = "Vehicle Type", y = "Customer Rating (1-5 scale)", color = "Vehicle Type") +
      ggtitle("Boxplot of Customer Ratings by Vehicle Type") + 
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
        fun="median", geom="text", aes(label=after_stat(y)), vjust=-0.5
      )

