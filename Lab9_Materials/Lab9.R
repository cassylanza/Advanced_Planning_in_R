rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(DescTools)
setwd("/path/to/dir")
dir()

install.packages("pscl")

packages <- c("tidyverse", "psych", "GGally", "interactions", "stargazer", "pscl")
invisible(lapply(packages, library, character.only = TRUE))


tech <- read.csv("Lab9_techadoption.csv")
View(tech)
summary(tech)
describe(tech)

# Levels = creates sequence (first is reference - usually 0 or none), Labels = true values for human
# readability

# Factoring --> helps R understand it is a factor/ categorical variable
tech_factor <- tech %>%
  select(-pid, -sic1) %>%
  mutate(tech_adopt = factor(tech_adopt, levels = c(0, 1), labels = c("No", "Yes")),
         stockmarket = factor(stockmarket, levels = c(0, 1), labels = c("No", "Yes")),
         parcomp = factor(parcomp, levels = c(0, 1), labels = c("No", "Yes")),
         new_biz = factor(new_biz, levels = c(0, 1), labels = c("No", "Yes")),
         incentive = factor(incentive, levels = c(0, 1), labels = c("No", "Yes")))

ggpairs(tech_factor,
        mapping = ggplot2::aes(color = tech_adopt, alpha = 0.5))

## subsetting df
# df_name[(condition for rows), (condition for columns)]

## try to use only for continuous variables --> use contingency for categorical
ggpairs(tech_factor[,c("ceo_gender", "stockmarket", "emp")],
        mapping = ggplot2::aes(color = tech, alpha = 0.5))

## In-Class Question 1
# What do you observe from the descriptive statistics above? What can you suggest to Chaneum?


## Running a logistic regression model

logit.model <- glm(tech_adopt ~ ceo_gender + stockmarket + emp + parcomp + biz_change + new_biz + incentive + debt + revenue,
                   data = tech,
                   family = "binomial")

summary(logit.model)

hist(tech_factor$debt, 
     #main = "Histrogram of Presence of Households With Workers",
     #xlab = "Factor for Households with Workers",
     #ylab = "Frequency",
     col = "skyblue")
## ^^^ "change in the log odds of Y = 1 associated with one unit increase in X"

# Ex: being listed on the stock market is associate with a 0.477 increase in the log odds of tech adoption

# odds = p / (1 - p) where p = P(Y = 1|X)

## Implies the probability of Y = 1 (adopting advanced tech) given the X values (|X)

# (1 - p) = P(Y = 0|X)

# log odds = log(odds) = log(p/ (1 - p))

## change in log odds -->

# log(odds_1) - log(odds_0) = log(odds_1 / odds_0) = coefficient

## in this case, 0.477 indicates: log(odds of adoption for listed firms / odds of adoption for unlisted firms)

exp(0.477)

## ^^^ odds ratio

## odds of adoption for listed firms / odds of adoption for unlisted firms = e^0.477 = 1.611

## odds of adoption for listed firms = 1.611 x odds of adoption for unlisted firms

## we can conclude that the odds of tech adoption for listed firms is 1.611 times higher AKA 61.1% higher chance of adoption than unlisted

## SUBTRACT 1 TO GET CHANGE IN ODDS (INCREASE/ DECREASE)

## PROBABILITY = ODDS / 1 + ODDS = 1.611 / (1.611 + 1)




## Reporting a logistic regression model

# Regression result (with odds ratio conversion)
round( # Rounds the numbers up to 3 digits
  cbind(
    # Column-bind Odds Ratio to the regression output
    "Odds Ratio" = exp(logit.model$coefficients),
    summary(logit.model)$coefficients
  ),3) # '3' means to round to the third decimal place


pR2(logit.model)[4] # take the fourth output, which is McFadden.

## fitting null model for pseudo-r2


## In-Class Question 2
# Let’s try interpreting the other variables. The same logic applies to the continuous variables such as emp, debt, and revenue, but think about what “one-unit” increase for these variables mean.

## Prediction 

# odds = p / (1 - p)
# therefore: p = odds / (1 + odds)

firm1 <- tech[1, ] # we are copying info from the first firm

firm1

firm1_logodds <- predict(logit.model, newdata = firm1)
firm1_logodds

firm1_odds <- exp(firm1_logodds)
firm1_odds

firm1_prob <- firm1_odds / (1 + firm1_odds)
firm1_prob


## The probability of this firm to adopt advanced tech is around %23.01%

# easier way:
predict(logit.model, newdata = firm1, type = "response")


## Comparison of logistic regression and LPM
lpm.model <- lm(tech_adopt ~ ceo_gender + stockmarket + emp + parcomp + biz_change + new_biz + incentive + debt + revenue,
                data = tech)

stargazer(logit.model, lpm.model, type =)
