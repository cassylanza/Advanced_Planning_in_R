rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

library(psych)


## simulated population 1
set.seed(123)

population1 <- rnorm(
  n = 10000,
  mean = 100,
  sd = 10
)

head(population1)
summary(population1)
describe(population1)

## simulated population 2 (mean = 80)
set.seed(123)

population2 <- rnorm(
  n = 10000,
  mean = 80,
  sd = 10
)

head(population2)
summary(population2)
describe(population2)

## sampling population2 (n = 50)
set.seed(123)
sample_population2 <- sample(population2, size = 50)

summary(sample_population2)
describe(sample_population2)

## calculating descriptive stats of sample
sample_mean <- mean(sample_population2)
sample_sd <- sd(sample_population2)
n <- length(sample_population2)

sample_mean
sample_sd
n

## standard error calculation
standard_error <- sample_sd / sqrt(n)
standard_error

## Critical value -- 95% conf int (2-tail -> alpha/2 = 0.025)
t_critical <- qt(0.975, df = n - 1)
t_critical

## Margin of error (critical val * s.e.)
margin_of_error <- t_critical * standard_error
margin_of_error

## Confidence interval (sample_mean/prop +/- MOE)
lower_CI <- sample_mean - margin_of_error
upper_CI <- sample_mean + margin_of_error
c(lower_CI, upper_CI)


#### 1.2 Hypothesis Testing ####

## HYP: H0: mu = 100, HA: mu < 100
## calculate t-statistic
mu_0 <- 100 # pop. mean

t_statistic <- (sample_mean - mu_0) / standard_error

t_statistic

## find critical value for alpha = 0.5
critical_t <- qt(0.05, df = n - 1)
critical_t

## Compare t_statistic with critical_t
t_statistic < critical_t

## Calculate the p-value
p_value <- pt(t_statistic, df = n - 1)
p_value

## 1.3 Confidence interval and Hypothesis testing using t.test()

set.seed(123)
sample_population1 <- sample(population1, size = 50)

summary(sample_population1)


## 
##  One Sample t-test
## 
## data:  sample_population1
## t = -0.068591, df = 49, p-value = 0.9456
## alternative hypothesis: true mean is not equal to 100
## 95 percent confidence interval:
##   96.9249 102.8721
## sample estimates:
## mean of x 
##  99.89851

t.test(
  sample_population1,
  mu = 100,
  alternative = "two.sided",
  conf.level = 0.95
)

#### 2. T-Test Using Real-World Data ####

# loading data
df.ready <- read.csv("dfReady.csv")
head(df.ready)

## 2.1 Visual Exploration and Summary Statistics

# Boxplot to visualize
boxplot(df.ready$p.pov ~ df.ready$county,
        main = "Poverty Rate by County",
        xlab = "County",
        ylab = "Poverty Rate")

# Describe statistics by county
df.ready %>%
  group_by(county) %>%
  summarise(
    mean_val = mean(p.pov),
    median_val = median(p.pov),
    min_val = min(p.pov),
    max_val = max(p.pov)
  )


## 2.2 T-Test with One Sample

# HYP: H0: mu_Fulton <= 0.1, HA: mu_Fulton > 0.1
# mean of fulton county's poverty rate compated to 0.1

# Create a separate vector for Fulton County poverty rate
Fulton_only <- df.ready %>%
  filter(county == "Fulton County")

# Conduct t-test
t.test(Fulton_only$p.pov, mu = 0.1, alternative = "greater")


## 2.3 Two Sample, Two-Tailed T-Test (Assuming unequal variance)

# Create four separate vectors for each county.
Fulton <- df.ready %>%
  filter(county == "Fulton County") %>%
  select(p.pov)

Dekalb <- df.ready %>%
  filter(county == "DeKalb County") %>%
  select(p.pov)

Cobb <- df.ready %>%
  filter(county == "Cobb County") %>%
  select(p.pov)

Clayton <- df.ready %>%
  filter(county == "Clayton County") %>%
  select(p.pov)

# T-Tests
t.test(Fulton, Dekalb)
t.test(Fulton, Cobb)
t.test(Fulton, Clayton)


## 2.4 Different types of t-test

# Independent two-sample t-test assuming equal variances
t.test(Fulton, Dekalb, var.equal = TRUE)

# Independent two-sample t-test without assuming equal variances (Welch's t-test)
t.test(Fulton, Dekalb, var.equal = FALSE)

# Paired t-test
# t.test(Fulton, Dekalb, paired = TRUE) 
# This code fails because Fulton and DeKalb in our data are NOT PAIRED and have different lengths

### 3. ANOVA

# SYNTAX: aov(outcome_var ~ grouping_var, data = dataframe)

anova.pov <- aov(p.pov ~ county, data = df.ready)
summary(anova.pov)

## OR

anova.pov2 <- aov(df.ready$p.pov ~ df.ready$county)
summary(anova.pov2)

# Low p-value (Pr(>F)) --> indicates can reject that all four counties have the same mean

# which is different?
tukey.test <- TukeyHSD(anova.pov)
tukey.test

# Shorten county labels for readability
rownames(tukey.test$county) <-
  gsub(" County", "", rownames(tukey.test$county))

# Increase left margin
par(mar = c(5, 8, 4, 2))

# Plot
plot(tukey.test, cex.axis = 0.8, las = 1)


#### Practice Questions

# Q1. We have the potato yield from 12 different farms as shown in the code below. We know that the standard potato yield for the given variety is 𝜇= 20. Assuming potato yield is normally distributed, test if the potato yield from these farms is significantly better than the standard yield. Report your test statistics, degree of freedom, and p-value.

x <- c(21.5, 24.5, 18.5, 17.2, 14.5, 23.2, 22.1, 20.5, 19.4, 18.1, 24.1, 18.5)

t.test(x, mu = 20, alternative = "greater")

# Q2
APC_Tues <- c(1200, 1066, 1269, 1181, 1451, 1207, 1715, 1202, 1626, 1460, 1507, 1521, 1274, 1011, 1082, 1550, 1140, 1515)

t.test(APC_Tues, mu = 1300, alternative = "less")

# Q3



