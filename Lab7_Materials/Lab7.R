rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(DescTools)
setwd("/path/to/dir")
dir()

# Install required packages
install.packages("GGally")
install.packages("stargazer")
install.packages("lmtest")
install.packages("car")
install.packages("sandwich")

# Load the packages
packages <- c("tidyverse", "GGally", "car", "lmtest", "sandwich", "stargazer")
invisible(lapply(packages, library, character.only = TRUE))

# Import data
df1 <- read.csv("Lab7_non_linearity.csv")
df2 <- read.csv("Lab7_multi_hetero.csv")

str(df1)
str(df2)
# Bias: estimated coefficient is not likely to be population's coefficient
# BIASED towards sample

# Run this regression without any excluded

df1$percent.hs <- df1$p.hs * 100

reg_with_ol <- lm(mval ~ percent.hs + dist.cbd + mroom, data = df1)
summary(reg_with_ol)


# Calculate Cook's distance and add as a new variable
cook.dist <- cooks.distance(reg_with_ol)
df1$cook.dist <- cooks.distance(reg_with_ol)

# Visualize cook.dist
plot(cook.dist, pch = "*", cex = 2, main = "Influential Obs by Cooks distance")

abline(h = 4 * mean(cook.dist, na.rm = T), col = "red") # add threshold line

text(x = 1:length(cook.dist) + 5, # length() portion is added to shift the red texts to the right
     y = cook.dist,
     col = "red",
     labels = ifelse(cook.dist > 4 * mean(cook.dist, na.rm = T), # Conditional statement
                     names(cook.dist), # What to do with data points that meet the condition
                     "")) # What to do with data points that do not meet the condition


### REMOVING OUTLIERS
# Run regression now after removing influential observations
df1_no_ol <- subset(df1[df1$cook.dist < .20, ])
reg_witout_ol <- lm(mval ~ percent.hs + dist.cbd + mroom, data = df1_no_ol)
summary(reg_witout_ol)

# stargazer() function -> table to compare models
stargazer(reg_with_ol, reg_witout_ol,
          type = "text",
          column.labels = c("Reg. with OL", "Reg. without OL"))

## In-Class Question 1
# If we do not report t in regression outputs, how can we know the value?

# Coefficient value / SE
(-15739.850 / 1730.344)

### LOG TRANSFORMATION

df1$log_mval <- log(df1$mval + 1)
reg_with_ol_log <- lm(log_mval ~ percent.hs + dist.cbd + mroom, data = df1)

# Calculate Cook's distance
cook.dist.log <- cooks.distance(reg_with_ol_log)

# Visualize cook.dist
plot(cook.dist.log, pch = "*", cex = 2, main = "Influential Obs by Cooks distance")

abline(h = 4 * mean(cook.dist.log, na.rm = T), col = "red") # add cutoff line

text(x = 1:length(cook.dist.log) + 5, # length() portion added to shift red texts to the right
     y = cook.dist.log,
     col = "red",
     labels = ifelse(cook.dist.log > 4 * mean(cook.dist, na.rm = T), # Conditional statement
                     names(cook.dist.log), # Data points that meet the condition
                     "")) # Data points that DON'T meet the condition


## In-Class Question 2
# In the code above, we used log(mval + 1) instead of log(mval). Why do we need this, and what if it is a ratio variable (ranges 0-1)?

# If mval can be 0, log(0) is undefined and would break the calculation/ code/ give unreliable results. By adding a small value (relative to the values of mval), we can still attain accurate results without undefined values. For a ratio variable, I would add a much smaller number like 0.001, since that is negligible relative to the range 0-1.

# Using df1
# Original condition before the log-transformation
plot(df1$p.hs, df1$mval,
     xlab = "% Under high school graduation",
     ylab = "Median Home Value") # scatterplot

abline(lm(mval ~ p.hs, data = df1), col = "orange") # Regression Line


## Log-transformation 

# Comparing regression results with and without log-transformation
reg_before_log <- lm(mval ~ percent.hs, data = df1) # Before log
reg_after_log <- lm(log_mval ~ percent.hs, data = df1) # After log
stargazer(reg_before_log, reg_after_log,
          type = "text",
          column.labels = c("Normal Reg", "Logged y variable"))

# In-Class Question 3
## How would you interpret the coefficient of -0.068 in the logged model?

100 * (exp(-0.068) - 1)
# A one unit increase in percent.hs is associated with a 6.57% (roughly 6.8%) decrease in mval 

# Plotting the relationship after the log-transformation
plot(df1$p.hs, log(df1$mval),
     xlab = "% Under Property",
     ylab = "(Log) Median Home Value",
     main = "Log(DV) vs. IV") # scatterplot

abline(lm(log(mval) ~ p.hs, data = df1), col = "orange") # Regression line (LOGGED)


# Comparing regression models
reg_normal <- lm(mval ~ percent.hs, data = df1) # No higher order terms

reg_quad <- lm(mval ~ percent.hs + I(percent.hs^2), data = df1) # Add the squared term

reg_cub <- lm(mval ~ percent.hs + I(percent.hs^2) + I(percent.hs^3), data = df1) # Add squared and cubed term

stargazer(reg_normal, reg_quad, reg_cub,
          type = "text",
          column.labels = c("Normal Reg", "Quadratic", "Cubic"))


## Plotting the polynomial curve
prd <- data.frame(percent.hs = sort(df1$percent.hs)) # Create a new data.frame with one variable, a sorted percent.hs

prd$predict.norm <- predict(reg_normal, newdata = prd) # Make prediction of the model without polynomial terms using the new data.frame and attach the prediction back to the new data

prd$predict.quad <- predict(reg_quad, newdata = prd) # Do the same as the line above except it uses quad.reg

prd$predict.cubic <- predict(reg_cub, newdata = prd) # Do the same as the line above except it uses cubic.reg

# Plot it using ggplot package
ggplot(data = prd) +
  geom_line(aes(x = percent.hs, y = predict.norm), color = "orange", size = 1) +
  geom_line(aes(x = percent.hs, y = predict.quad), color = "pink", size = 1) +
  geom_line(aes(x = percent.hs, y = predict.cubic), color = "red", size = 1) +
  geom_point(data = df1, aes(x = percent.hs, y = mval), col = "dark grey") +
  theme_minimal() +
  labs(y = "Median Home Value",
       x = "% Less Than Highschool Education (Universe: Age25+)",
       title = "Median Home Value vs. % Less than High School \n (Pink = quadratic, Red = cubic)")


# Creating a model with heteroskedastic residuals
reg_hetske <- lm(mval ~ walkscore + nroom + I(p.single*100) + in.atl, data = df2)
summary(reg_hetske)

# Residual plot
plot(predict(reg_hetske),
     reg_hetske$residuals,
     xlab = "Predicted values",
     ylab = "Residuals",
     main = "Residuals vs. Predicted")
abline(h = 0, col = 'red', lty = 2)

# Breusch-Pagan test
ncvTest(reg_hetske)
bptest(reg_hetske)

# Visualize error term after log-transforming the y-variable
reg_hetske2 <- lm(log(mval + 1) ~ walkscore + nroom + I(p.single*100) + in.atl, data = df2) # Notice the log-transformation of DV
summary(reg_hetske2)

# Residual plot
plot(predict(reg_hetske2),
     reg_hetske2$residuals,
     xlab = "Predicted values",
     ylab = "Residuals",
     main = "Residuals vs. Predicted")
abline(h = 0, col = 'red', lty = 2)

ncvTest(reg_hetske2)

## In-class Question 4
# How would you interpret the Breusch-Pagan test results above?

# Since the p-value is not statistically significant at a 5% level, we fail to reject the null hypothesis that homoskedasticity is present. We conclude that the residuals are homoskedastic.

# Robust standard errors
coeftest(reg_hetske, vcov = vcovHC(reg_hetske, type = "HC1"))

## ggpairs
ggpairs(df2[ ,c("mval", "p.single", "p.multi", "hinc")])


# Run regression using IVs that have serious multicollinearity problem
reg_multcol <- lm(mval ~ p.single + p.multi + hinc, data = df2)

# drop one of the correlated variables
reg_multcol_dropcol <- lm(mval ~ p.single + hinc, data = df2)

stargazer(reg_multcol, reg_multcol_cropcol,
          type = "text",
          column.labels = c("Reg. with Mult. Collin.", "Reg. without Mult. Collin."))

# Calculate VIF on our regression with a serious multicollinearity problem
# 1: No correlation with other predictors (no variance inflation).
# Around 1–4 (or ≤ 5): Low to moderate collinearity; generally acceptable.
# > 5: Moderate-to-high collinearity; warrants closer inspection.
# > 10: Serious multicollinearity; standard errors are heavily inflated and coefficient estimates can become unstable
car::vif(reg_multcol)


# Artificially creating a perfectly collinear variables
df2$p.non.single <- 1 - df2$p.single

ggpairs(df2[,c("p.non.single", "p.single")]) # scatterplot with a perfect straight line & correlation coefficient of -1

# Let's see what happens in a regression
reg_perfect_multcol <- lm(mval ~ in.atl + p.single + p.non.single, data = df2)
summary(reg_perfect_multcol)

# Print the model below and compare it with reg_perfect_multcol. The Adj R-squared and cal.
reg_original <- lm(mval ~ in.atl + p.single, data = df2)
summary(reg_original)


# Practice Questions 8

## 1.Fit a multivariate regression model using booking_value as dependent variable and ride_distance, vehicle_type, hour_of_day, avg_VTAT,and avg_CTAT as independent variables.

dir()
df_uber <- read.csv("uber_ride_booking_synthetic.csv")

model_1 <- lm(booking_value ~ ride_distance + vehicle_type + hour_of_day + avg_VTAT + avg_CTAT, data = df_uber)
summary(model_1)


## 2. Interpret the estimated coefficient values and goodness of fit. Interpret the results in the context of this specific problem. What do they mean in plain English?

# Ride_distance: For each unit increase in a ride's distance, the book value increases by 1.78 dollars.
# Vehicle type: For a non-sedan, the booking value decreases by 3.95 dollars.
# Vehicle sedan: For a sedan, the booking value decreases by 2.17 dollars
# Hour of Day: For each hour of the day later, the booking value decreases by 5 cents.
# 

# Goodness of fit: The R^2 is 0.4876, showing a moderately high goodness of fit/ variance explanation by given variables

## 3. Use an appropriate method as demonstrated in the lab to check for outliers. If outliers are found, what are the consequences, and what should be done?
cook.dist <- cooks.distance(model_1)
df_uber$cook.dist <- cooks.distance(model_1)

# Visualize cook.dist
plot(cook.dist, pch = "*", cex = 2, main = "Influential Obs by Cooks distance")

abline(h = 4 * mean(cook.dist, na.rm = T), col = "red") # add threshold line

text(x = 1:length(cook.dist) + 5, # length() portion is added to shift the red texts to the right
     y = cook.dist,
     col = "red",
     labels = ifelse(cook.dist > 4 * mean(cook.dist, na.rm = T), # Conditional statement
                     names(cook.dist), # What to do with data points that meet the condition
                     "")) # What to do with data points that do not meet the condition

## A LOT of outliers: pick the most outstanding to remove and compare models before and after removal