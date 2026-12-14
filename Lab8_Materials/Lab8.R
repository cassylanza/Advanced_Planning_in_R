rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(DescTools)
setwd("/path/to/dir")
dir()

## Interaction Terms
if (!require("interactions")) install.packages("interactions")
if (!require("emmeans")) install.packages("emmeans")

# Fancier way of loading the packages
packages <- c("tidyverse", "psych", "GGally", "interactions", "emmeans", "stargazer")
invisible(lapply(packages, library, character.only = TRUE))

actors <- read.csv("actors.csv")
actors <- actors %>%
  mutate(sex = factor(sex, levels = c("Female", "Male")),
         star_power = factor(star_power, levels = c("Low", "Medium", "High")),
         award_status = factor(award_status, levels = c("No_Award", "Award_Winner")))

## 1. Interaction terms in Regression

# Example 1: one binary, one continuous term

m1 <- lm(salary ~ age * sex, data = actors)
summary(m1)

# Interaction effects: x1 and x2

# extract coefficients
coef(m1)

# coefficient for intercept
coef(m1)[1]


# Female: points and regression line
plot(x = actors[actors$sex == "Female", ]$age,
     y = actors[actors$sex == "Female", ]$salary,
     pch = 19,
     xlab = "Age",
     ylab = "Salary",
     xlim = range(actors$age),
     ylim = range(actors$salary),
     col = rgb(red = 1, green = 0, blue = 0, alpha = 0.25))

abline(a = coef(m1)["(Intercept)"],
       b = coef(m1)["age"],
       col = "red", lwd = 2)

# Male: points and regression line
points(x = actors[actors$sex == "Male", ]$age,
     y = actors[actors$sex == "Male", ]$salary,
     col = rgb(red = 0, green = 0, blue = 1, alpha = 0.25),
     pch = 19)

abline(a = coef(m1)["(Intercept)"] + coef(m1)["sexMale"],
       b = coef(m1)["age"] + coef(m1)["age:sexMale"],
       col = "blue", lwd = 2)


## Example 2: two categorical variables

m2 <- lm(salary ~ star_power * award_status, data = actors)
summary(m2)

# 1. Effect of award status when star power is Low
# (when star power is low then star power medium (M) = 0 and star power high (H) = 0)

# No award (A = 0) --> Y = intercept
# Award winner (A = 1) --> Y = intercept + b_A

# subtract eq1 from eq2, award status effect at low star power is b_A

#--------------------------------------------------------------------
# 2. Effect of award status when star power is Medium
# (when star power is medium then star power medium (M) = 1 and star power high (H) = 0)

# No award (A = 0) --> Y = b_0 + b_M

# Award winner (A = 1) --> Y = b_0 + b_M + b_A + b_MA

# subtract eq3 from eq4 we get: (b_A + b_MA) <-- award effect at medium

#--------------------------------------------------------------------

# 3. Effect of award status when star power is High
# (when star power is high then star power medium (M) = 0 and star power high (H) = 1)

# No award (A = 0) --> Y = b_0 + b_H

# Award winner (A = 1) --> Y = b_0 + b_H + b_A + b_HA

# subtract eq3 from eq4 we get: (b_A + b_HA) <-- award effect at high

# Effect of star power given no award (A = 0)

# Low -> Y = b_0
# Medium -> Y = b_0 + b_M
# High -> Y = b_0 + b_H

# Medium vs. low: b_M
# High vs. Low: b_H

# Effect of star power given award winner (A = 1)

# Low -> Y = b_0 + b_A
# Medium -> Y = b_0 + b_M + b_A + b_MA
# High -> Y = b_0 + b_H + b_A +b_HA

# Medium vs. Low: b_M + b_MA
# High vs. Low: b_H + b_HA

# use emmeans() fxn to get marginal effect for each star_power X award_status combo
emm <- emmeans(m2, ~ star_power * award_status)
emm

# use emmip() fxn to generate plots
# shows how award status affects predicted salary
emmip(m2, star_power ~ award_status, CIs = TRUE)


## Example 3: two continuous terms

m3 <- lm(salary ~ age * num_productions, data = actors)
summary(m3)

# use seq() function to calculate effect of age on y at different levels of num_productions

num_prod_seq <- seq(from = 15, to = 45, by = 5)
num_prod_seq

eff.age <- coef(m3)[2] + coef(m3)[4] * num_prod_seq

eff.dat <- data.frame(num_prod_seq, eff.age)
eff.dat


## Visualization of Interaction Terms (interaction package)
interact_plot(m1,
              pred = age,
              modx = sex,
              plot.points = TRUE,
              interval = TRUE,
              x.label = "Age",
              y.label = "Predicted salary",
              legend.main = "Sex")

cat_plot(m2,
         pred = award_status,
         modx = star_power,
         geom = "line",
         interval = FALSE,
         x.label = "Star power",
         y.label = "Predicted salary",
         legend.main = "Award status")

production_levels <- as.numeric(
  quantile(actors$num_productions, probs = c(.25, .50, .75))
)

interact_plot(m3,
              pred = age,
              modx = num_productions,
              modx.values = production_levels,
              interval = TRUE,
              x.label = "Age",
              y.label = "Predicted salary",
              legend.main = "Number of productions")
