rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

# FROM LAB 1 (condensed into one pipe statement)
pov.data <- read.csv("ACSDT5Y2017.C17002-Data.csv")
df.ready <- pov.data %>%
  # select relevant variables
  select(c(GEO_ID, NAME, C17002_001E, C17002_002E, C17002_003E)) %>%
  # separate name column into tract, county, and state columns by comma
  separate(col=NAME, into = c("tract", "county", "state"), sep = ", ") %>%
  # rename confusing named columns to be more intuitive
  rename(total = C17002_001E, under00_50 = C17002_002E, under50_99 = C17002_003E) %>%
  # filter for rows whose county column has these values
  filter(county %in% c("Fulton County", "DeKalb County", "Cobb County", "Clayton County")) %>%
  # calculate percentage of population under poverty line and assign to p.pov
  mutate(p.pov = (under00_50 + under50_99) / total) %>%
  # drop data points with missing values (N/A)
  drop_na(p.pov)


head(df.ready, 10) # print first 10 lines of dataframe

write.csv(df.ready, file = "dfReady.csv", row.names = FALSE)

# reading in fully-cleaned dataframe from csv
# df.ready <- read.csv(“dfReady.csv”)

if(FALSE) {
  # Mean Eq in R: 1/length(x) * sum(x)
  meanManual <- 1/length(df.ready$p.pov)*sum(df.ready$p.pov)
  meanManual
  
  mean(df.ready$p.pov) # check with built-in R
  
  # Manually calculating variance
  varManual1 <- 1/(length(df.ready$p.pov)-1)*sum((df.ready$p.pov-meanManual)^2)
  
  paranth <- (df.ready$p.pov - mean(df.ready$p.pov))^2
  head(paranth)
  varManual <- 1/(length(df.ready$p.pov)-1)*sum((df.ready$p.pov - mean(df.ready$p.pov))^2)
}

# R function for variance
var(df.ready$p.pov)

# Standard Deviation R function
sd(df.ready$p.pov) #sqrt(varManual)

# Summary Statistics R function
summary(df.ready$p.pov)

# psych package for more detailed summary stats
install.packages("psych")
library(psych)
describe(df.ready$p.pov)
describe(df.ready)

# Calculating mean
p.pov.mean <- mean(df.ready$p.pov)

# Calculating standard deviation
p.pov.sd <- sd(df.ready$p.pov)

# Calculate z-score and assign it into p.pov.z
df.ready$p.pov.z <- (df.ready$p.pov - p.pov.mean) / p.pov.sd
summary(df.ready)

# Calculating z-score using scale() function
df.ready$p.pov.scale <- scale(df.ready$p.pov, center = TRUE, scale = TRUE)
# More precision with R function vs. manual
summary(df.ready)

# pnorm() takes quantile (value on x-axis - std.dev from mean) and outputs probability. 
pnorm(2)

# qnorm() takes the probability (area under the curve) and outputs the corresponding quantile.
qnorm(0.9772499)

# Binomial distribution - EXACTLY a number of successes
# Format: dbinom(x, size, prob) where x is num successes, size is num trials, and prob is
# probability of success per trial
dbinom(7, size = 10, prob = 0.6) # P(X = 7)

# CUMULATIVE PROBABILITY
pbinom(7, size = 10, prob = 0.6) # P(X <= 7)

# Can subtract from 1 for "more than" or "at least" P(X > 7) or P(X >= 7) (which is P(X > 6))

#Practice Q
pnorm((349-278)/33) # percentile of 349 avg
pnorm(349, mean = 278, sd = 33)
qnorm(.95)*33 + 278 # top 5% spending OR
qnorm(.95, mean = 278, sd = 33)

# Bar plot by county
table(df.ready$county)
barplot(table(df.ready$county))

# Histogram for poverty
hist(df.ready$p.pov)

# Histogram for poverty with 5 intervals
hist(df.ready$p.pov, breaks = 5)

# Box plot of poverty
boxplot(df.ready$p.pov)

# Box plots of poverty by county
boxplot(df.ready$p.pov ~ df.ready$county)

# Adding labels to a barplot
barplot(table(df.ready$county), 
        main = "Number of Observations by County", 
        xlab = "County", 
        ylab = "Number of Observations")

# Histogram with labels
hist(df.ready$p.pov, 
     main = "Histrogram of Proportion of People below Poverty Line",
     xlab = "Proportion of People (Income) below Poverty Line",
     ylab = "Frequency",
     col = "skyblue")

# Boxplot by county with labels
boxplot(df.ready$p.pov ~ df.ready$county,
        main = "Boxplot of Proportion below Poverty Grouped by County",
        xlab = "County",
        ylab = "Proportion of People (Income) below Poverty Line",
        col = c("yellow", "grey", "orange", "pink"))

# Using ggplot
install.packages("ggplot")
library(ggplot)

# Number of observations by County
ggplot(df.ready, aes(x = county)) + 
  geom_bar(fill="skyblue", color="black") + 
  labs(x = "County", y = "Number of Observations" ) +
  ggtitle("Number of Observations by County")

# Histogram of Proportion of People below Poverty Line
ggplot(data=df.ready, aes(x=p.pov)) + 
  geom_histogram(fill="skyblue", color="black", bins=10) + 
  labs(x = "Proportion of People (Income) below Poverty Line", y = "Frequency") +
  ggtitle("Histrogram of Proportion of People below Poverty Line")

# Boxplot of Proportion below Poverty Grouped by County
ggplot(data=df.ready, aes(x=county, y=p.pov, color=county)) + 
  geom_boxplot() + 
  labs(x = "County", y = "Proportion of People (Income) below Poverty Line") +
  ggtitle("Boxplot of Proportion below Poverty Grouped by County")


### PRACTICE QUESTIONS

#1. The height of students are normally distributed with mean 𝜇=100 and standard deviation 𝜎=20. What is the probability that someone has a height of 80𝑐𝑚 or less? Write the R code and answer the question.

pnorm(80, mean = 100, sd = 20)

#2. The height of students are normally distributed with mean 𝜇=100 and standard deviation 𝜎=20. What is the probability that someone has a height of 140 cm or more? Write the R code and answer the question.

1 - pnorm(140, mean = 100, sd = 20)

#3. Height between 80 cm and 140 cm?

pnorm(140, mean = 100, sd = 20) - pnorm(80, mean = 100, sd = 20)

#4. Military - minimum IQ score. More than lower 10% of population. What value to exceed?

qnorm(.1, mean = 100, sd = 15)

#5. MRI - 15% require sedation

pbinom(2, 5, .15)

#6. Times that college students spend studying per week have a right skewed distribution with mean of 11.5 hours and standard deviation of 2.7 hours. Find the probability that the mean study time for a random sample of 75 students is between 11 and 13 hours. Write the R code and answer the question. (Hint: Consider how the distribution of sample means differs from the distribution of individual observations.)

pnorm(13, mean = 11.5, sd = 2.7) - pnorm(11, mean = 11.5, sd = 2.7)

#7. A city transportation department reports that 80% of buses arrive on time. Suppose you randomly observe 12 buses. Assuming that bus arrivals are independent, what is the probability that exactly 10 of the 12 buses arrive on time? Write the R code and answer the question.

dbinom(10, 12, .8)

#8. In the same situation with Q7, what is the probability that at least 8 buses arrive on time? Write the R code and answer the question.

1 - pbinom(7, 12, .8)


df.ready_5counties <- pov.data %>% 
  # subset dataframe to selected columns 
  select(c(GEO_ID, NAME, C17002_001E, C17002_002E, C17002_003E)) %>%
  # separate 'NAME' variable into three variables at a comma and a space
  separate(col=NAME, into = c("tract", "county", "state"), sep = ", ") %>% 
  # rename column C17002_001E, C17002_002E, C17002_003E
  rename(total = C17002_001E, under00_50 = C17002_002E, under50_99 = C17002_003E) %>% 
  # filter census tracts to those in the Atlanta four counties 
  filter(county %in% c('Fannin County', 'Carroll County', 'Cherokee County', 'Chattahoochee County', 'Douglas County')) %>% 
  # create a new variable called p.pov that represent **the proportion of people whose income is lower than the poverty line**
  mutate(p.pov = (under00_50 + under50_99) / total) %>% 
  # remove NAs in the p.pov variable 
  drop_na(p.pov)

df.ready_5counties


#9. ggplot2 -> people below the poverty line by county
#aes = aesthetics
ggplot(data=df.ready_5counties, aes(x=county, y=p.pov, color=county)) + 
  geom_boxplot() + 
  labs(x = "County", y = "Proportion of People (Income) below Poverty Line") +
  ggtitle("Boxplot of Proportion below Poverty Grouped by County")

#10. Calc mean and sd. 
mean_5co <- mean(df.ready_5counties$p.pov)
sd_5co <- sd(df.ready_5counties$p.pov)

1 - pnorm(0.3, mean = mean_5co, sd = sd_5co)

#11. Assuming that p.pov is approximately normally distributed, what is the probability that a county has a poverty proportion of at most 0.1?

pnorm(0.1, mean = mean_5co, sd = sd_5co)

#12. Assuming that p.pov is approximately normally distributed, what poverty proportion separates the counties with the highest 10% poverty rates from the rest?

qnorm(.90, mean = mean_5co, sd = sd_5co)
