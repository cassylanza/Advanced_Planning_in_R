rm(list = ls()) # Cleans R environment
library(MASS)
install.packages("car")
library(car)
library(lmtest)
install.packages("sandwich")
library(sandwich)
setwd("/path/to/dir")
dir()


View(Cars93)
summary(Cars93)
names(Cars93)
data("Cars93")

# X --> MPG-highway [mpg]
# X --> EngineSize [liters]
# Horsepower [hp]
# Weight [lbs]
# Price ['000s $]

?Cars93
# to get units for each var

model_1 <- lm(MPG.highway ~ EngineSize + Horsepower + Weight + Price, data = Cars93)
summary(model_1) # to see results
                                                                                              
# Interpreting model results:

# Beta_engine_size = 1.22 (p < 0.05)
# Beta_price = -0.025 (p < 0.652)
# As price increases by 1000 dollars, MPG on the highway decreases by 0.025 liters. (Not statistically significant however, does not make sense to interpret)

### Outliers

# Weight >= 4000
# MPG.highway >= 45

no_outliers <- subset(subset(Cars93, Weight < 4000), MPG.highway < 45)

## OR

#no_outliers <- subset(Cars93, Weight < 4000 & MPG.highway < 45)

## OR base r

#no_outliers <- Cars93[Cars93$Weight < 4000 & Cars93$MPG.highway < 45,]

## OR tidyverse filter

#no_outliers <- Cars93 %>% filter(Weight < 4000, MPG.highway < 45)

model_no_outliers <- lm(MPG.highway ~ EngineSize + Horsepower + Weight + Price, data = no_outliers)

summary(model_no_outliers)

## Standardizing coefficients to understand comparative influence of each variable

## Beta * (std_dev_Y) / (std_dev_X)
# Conceptually: different sample sizes so can't use std. error

# All point-estimates (coefficients) associated with confidence intervals
# Need to check for overlap to truly test if the effect is different between coefficients

install.packages("jtools")
library(jtools)
# plot_summs(...)


## Ways to detect outliers
# For ONE variable: boxplot
# Cook's distance: How influential each observation is on the prediction (taking away one point
# for each comparison)

cooks_d <- cooks.distance(model_1)
threshold <- 4 * mean(cooks_d)
plot(cooks_d, type = "h", ylab = "Cooks D") + 
  abline(h = threshold, col = "red")

# Outliers at 19 and 39
influential_indices <- which(cooks_d > threshold)
print(influential_indices)


# Residual plots
# Heterskedasticity
# Errors should be normally distributed
# Mean should be 0
# Could do a histogram of residuals


plot(fitted(model_1), resid(model_1), abline(h = 0))

# Breusch Pagan test for heteroskedasticity
ncvTest(model_1)
# Only important thing to note: p-value
# Null: Variances are constant/ Homoskedasticity -> reject the null
# Alternative: Heteroskedasticity

# To address: log transformation
# default is natural log
Cars93$ln_mpg <- log(Cars93$MPG.highway + 0.001)

# OR Robust standard error
robust_se <- coeftest(model_1, vcov = vcovHC(model_1, type = "HC1"))

vif(model_1)
# variance inflation factor for each variable
# SOMEWHAT subjective
# > 5 
# > 10
# multicollinearity

exp(0.08)

exp(0.05)

exp(0.693)
