rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

## 1. The height of students are normally distributed with mean \(\mu = 100\) and standard deviation \(\sigma = 20\). What is the probability that someone has a height of \(80\) \(cm\) \(or\) \(less\)? Write the R code and answer the question.
z_val <- (80 - 100) / 20
pnorm(z_val)
## OR
pnorm(80, 100, 20)
# pnorm(val, mu, std. dev.)


## 2. The height of students are normally distributed with mean \(\mu = 100\) and standard deviation \(\sigma = 20\). What is the probability that someone has a height of \(140\) \(cm\) \(or\) \(more\)? Write the R code and answer the question.

z_val <- (140 - 100) / 20
pnorm(z_val, lower.tail = FALSE)
## OR
pnorm(140, 100, 20, lower.tail = F)


## 3. The height of students are normally distributed with mean \(\mu = 100\) and standard deviation \(\sigma = 20\). What is the probability that someone has a height between \(80\) \(cm\) and \(140\) \(cm\)? Write the R code and answer the question.

pnorm(140, 100, 20) - pnorm(80, 100, 20)


## 4. The military service sets the minimum acceptable IQ score for enlistees. For example, if the Navy decides that each enlisted man or woman should have an IQ score above the lowest 10% of the population, what IQ score must all volunteers equal or exceed, giving mean \(\mu = 100\) and standard deviation \(\sigma = 15\)? Write the R code and answer the question.

qnorm(.1, 100, 15)


## 5. Suppose 15% of all patients undergoing an MRI scan require sedation due to claustrophobia. If 5 people are selected at random, what is the probability that at most two require sedation? Write the R code and answer the question.
# CUMULATIVE
pbinom(2, size = 5, prob = .15)


## 6. Times that college students spend studying per week have a right skewed distribution with mean of 11.5 hours and standard deviation of 2.7 hours. Find the probability that the mean study time for a random sample of 75 students is between 11 and 13 hours. Write the R code and answer the question. (Hint: Consider how the distribution of sample means differs from the distribution of individual observations.)
## ---> USE STD ERROR instead of std deviation

std_err <- 2.7 / sqrt(75)
pnorm(13, 11.5, std_err) - pnorm(11, 11.5, std_err)


## 7. A city transportation department reports that 80% of buses arrive on time. Suppose you randomly observe 12 buses. Assuming that bus arrivals are independent, what is the probability that exactly 10 of the 12 buses arrive on time? Write the R code and answer the question.
# EXACTLY 10
dbinom(10, size = 12, prob = .8)


## 8. In the same situation with Q7, what is the probability that at least 8 buses arrive on time? Write the R code and answer the question.

# 1 - P(X <= 7)

1 - pbinom(7, size = 12, prob = .8)


## Set-up for remaining questions

# read the data 
pov.data <- read.csv("ACSDT5Y2017.C17002-Data.csv")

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


## 9. Using ggplot2 package, create a boxplot showing the distribution of the proportion of population below the poverty line in the five counties.
library(ggplot2)
ggplot(data = df.ready_5counties, aes(x=county, y=p.pov, color=county)) +
  geom_boxplot() +
  labs(x = "County", y = "Proportion of population below the poverty line") +
  ggtitle("Boxplot of Proportion below Poverty Line grouped by County")


## 10. Calculate the mean, standard deviation of the proportion of population below the poverty line in the five counties. Assuming that p.pov is approximately normally distributed, what is the probability that a county’s proportion of population below the poverty line is greater than 0.3?

mu = mean(df.ready_5counties$p.pov)
std_dev = sd(df.ready_5counties$p.pov)

pnorm(0.3, mu, std_dev, lower.tail = F)


## 11. Assuming that p.pov is approximately normally distributed, what is the probability that a county has a poverty proportion of at most 0.1?

pnorm(0.1, mu, std_dev)


## 12. Assuming that p.pov is approximately normally distributed, what poverty proportion separates the counties with the highest 10% poverty rates from the rest?

qnorm(.9, mu, std_dev)
