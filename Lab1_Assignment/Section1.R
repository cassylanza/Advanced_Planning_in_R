rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

# Initialize vector of Fahrenheit summary vals
tempsDist_F <- c(69.00, 75.35, 77.99, 80.55, 86.50, 4.57, 20.91)

# First 5 vals in Fahrenheit -> use provided conversion equation
tempsDist_C <- (tempsDist_F[c(-6, -7)] - 32) * 5 / 9

# Variance: CHANGE in temperature (drop the -32 to rescale), square for Fahrenheit^2
var_C <- tempsDist_F[7] * (5/9)^2

# Standard Deviation: square root of variance
std_dev_C <- sqrt(var_C) # OR tempsDist_F[6] * 5/9 -> same to two dec. places

# Append std. dev. and var. to Celcius summary stats
tempsDist_C <- append(tempsDist_C, c(std_dev_C, var_C))
tempsDist_C

(26.97-24.08) / (80.55-75.35)
 5 / 9
