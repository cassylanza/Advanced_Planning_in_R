rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(DescTools)
setwd("/path/to/dir")
dir()

# read in the income and education data
hinc.edu <- read.csv("data_from_lab5_edu_hinc.csv")

#bivariate linear model
biv_reg1 <- lm(hinc.num ~ p.graduate, data = hinc.edu)
summary(biv_reg1)

# Scatterplot with regression line using plot()
plot(x = hinc.edu$p.graduate,
     y = hinc.edu$hinc.num,
     main = "Graduate education and median household income",
     xlab = "Proportion of residents with graduate degrees",
     ylab = "Median household income",
     col = "blue") +
  abline(biv_reg1) # for regression line

## integer(0)

# Scatterplot with regression line using ggplot()
ggplot(hinc.edu, aes(x = p.graduate, y = hinc.num)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "red") + # add regression line
  labs(title = "Graduate education and median household income",
       x = "Proportion of residents with graduate degrees",
       y = "Median household income") +
  theme_minimal()

# bivariate linear model
biv_reg2 <- lm(hinc.num ~ p.HS, data = hinc.edu)
summary(biv_reg2)

ggplot(hinc.edu, aes(x = p.HS, y = hinc.num)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "red") +
  labs(title = "High school graduate and median household income",
       x = "Proportion of residents with high school degrees",
       y = "Median household income") +
  theme_minimal()


## Part 2. Reporting the results in pretty formats
#install.packages("sjPlot")
library(sjPlot)

tab_model(biv_reg1, biv_reg2,
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          string.stat = "t")

# Labeling the variable names

tab_model(biv_reg1, biv_reg2,
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          pred.labels = c("(Intercept",
                          "% Graduate degree holders",
                          "% High school diploma holders"),
          dv.labels = c("dependent = Median Household Income 2017",
                        "dependent = Median Household Income 2017"),
          string.stat = 't-stat')

# Saving to a format (Word, Excel, etc)
# Don't forget .html

tab_model(biv_reg1, biv_reg2,
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          string.stat = 't-stat',
          pred.labels = c("(Intercept",
                          "% Graduate degree holders",
                          "% High school diploma holders"),
          dv.labels = c("dependent = Median Household Income 2017",
                        "dependent = Median Household Income 2017"),
          file = "bivariate regression model 1 & 2.html")

# Part 3: Multivariate Regression

# Steps to conduct multivariate regression:
#
# 1. Research question, sampling, data collection, descriptive statistics
# 2. Look at paired scatterplots
# 3. Conduct multivariate regression
# 4. Observe the coefficients and determine: a) if they are significant; and b) if they have the hypothesized signs – make a note of unusual signs, which may indicate multicollinearity
# 5. Note the adjusted R-Squared and the significance of F statistic
# 6. Examine the residuals to detect any violations of the assumptions


## "In particular, we will focus on how Walk Score affects housing values."

# 0. Reading in data
library(GGally)
lab6.df <- read.csv("neighborhood_walkscore.csv")

# 1. Before estimating regression models: Investigate the data

# Generating a paired scatterplot; only selecting 8 columns
ggpairs(lab6.df[ ,c("walkscore", "mval", "cbd_dist", "hinc", "nroom", "p.single", "p.multi", "in.atl")])

# lower half: scatterplots
# diagonal: histograms

# Other notable things:
# mval and hinc shows a clear sign of strong correlation
# some independent variables have strong correlations (e.g., hinc vs. nroom or nroom vs. p.single) amongst themselves
# p.single and p.multi, by definition, show a nearly perfect correlation

# 2. Multivariate regression model

# Bivariate
# Median_Housing_Value = beto_0 + beta_1*walkscore + epsilon

ols1 <- lm(mval ~ walkscore, data = lab6.df)
summary(ols1)

# p-val = 0.233 -> no significant relationship
# Re-writing EQ: Med_Housing_Val = 217546 + 431(walkscore)

# Maybe need to account for different types and sizes of houses -> multivariate
# New Model: Median_Housing_Value = beta_0 + beta_1(walkscore) + beta_2(nroom) + beta_3(p.single) + epsilon

ols2 <- lm(mval ~ walkscore + nroom + p.single, data = lab6.df)
summary(ols2)

# All co-efficients now significant
# Median_Housing_Value = -431407 + 3282(walkscore) + 140031(nroom) - 416425(p.single)

# NOTE: careful with p.single; since it is a proportion 0 to 1, an increase from 0% to 100% is 1 unit (1 unit is NOT 1%)

# Modify units of a variable within the equation
# I() -- Isolates or insulates the contents from the gaze of R's formula parsing code
# Ex: Mult p.single by 100 so we can get a coefficient for a 1% increase (more practical)
# Ex: I(p.single*100)

lab6.df <- lab6.df %>%
  mutate(percent.single = p.single * 100)

ols3 <- lm(mval ~ walkscore + nroom + percent.single, data = lab6.df)

summary(ols3)

confint(ols3)
#---------------------------------------------------------------------
# In-class Question 1: How did the coefficient for walkscore change between ols1 and ols3 model, and why do think it changed that way?
# ols1 Walkscore: 431.4
# ols3 Walkscore: 3281.7

# More variables were added, and once those were accounted for, Walkscore seemed to have a much stronger effect on median house value. Likely means nrooms and percent.single needed to be partialed out (omitted variable bias)
#---------------------------------------------------------------------

### Examine residuals to detect any violations of assumptions
# pch is plot character
plot(fitted(ols3), resid(ols3), abline(h = 0), pch = 19, xlab = "Predicted Value of Median Housing Value", ylab = "Residuals")


## Putting different models into one table using sjPlot::tabmodel() to compare
tab_model(ols1, ols3,
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          string.stat = "t",
          pred.labels = c("(Intercept)",
                          "walkscore",
                          "Number of Rooms",
                          "% Single Family Homes"),
          dv.labels = c("Dependent = Median Housing Value",
                        "Dependent = Median Housing Value"),
          file = "multiple regression output.html")


### Using the model to make predictions
# Median_Housing_value = -431407 + 3282(walkscore) + 140031(nroom) - 4164.25(percent_single)

# new dataframe with input vals
pred.df <- data.frame(walkscore = c(30), nroom = c(4), percent.single=c(50))
# using model to predict
predict(ols3, newdata = pred.df)


### Nested Model and Higher Order Terms

# Comparing nested models
# ols1 nested within ols3

# Does adding nroom and percent.single significantly improve model fit beyond what walkscore alone provides?
anova(ols1, ols3)

# Reject H0
# note that this result does NOT necessarily mean that both variables are individually significant.
#---------------------------------------------------------------------
# In-class Question 2
# How does this test differ from the overall F-test reported by summary(ols3)?

# Compares significance between addition of variables between two models, instead of just one model's significance compared to baseline intercept (no variables). 
#---------------------------------------------------------------------
# Testing a Higher Order Term

ols_quad <- lm(mval ~ walkscore + I(walkscore^2) + I(walkscore^3) + nroom + percent.single, data = lab6.df)

summary(ols_quad)

anova(ols3, ols_quad)
#---------------------------------------------------------------------
# In-class Question 3
# What would be your conclusion based on the results above?

# Including higher order terms does not better capture the relationship between independent (walkscore) and dependent variable (median housing value) (more linear than curved)
#---------------------------------------------------------------------
## Ramsey's RESET Test
# provides a broader check for possible functional-form misspecification by testing whether a set of additional higher order terms improves model fit.

install.packages("lmtest")
library(lmtest)

resettest(ols3, power = 2:3, type = "regressor")
#---------------------------------------------------------------------
# In-class Question 4
# What are the null and alternative hypotheses and what conclusion(s) can you draw from the results above?

# H0: Squared and cubed terms' coefficients = 0
# HA: At least one higher order term co-ef is not 0

# Conclusion: Since the p-val is very small, we can conclude that at least one of the higher order term's co-efficients produces a statistically significant improvement.
#---------------------------------------------------------------------
# Note: type = "regressor" does not automatically add interactions between explanatory variables. Another option, type = "fitted", uses powers of the model’s fitted values instead, introducing the interactions between explanatory variables.


### Practice Questions

nb_chars <- read.csv("neighbor_characters_Fulton.csv")
View(nb_chars)

# 1. Before creating a bivariate model, use the ggpairs() function to explore pairwise relationships among the variables. Include only continuous variables in your plot. 
ggpairs(nb_chars[ ,c("walkscore", "mval", "cbd_dist", "hinc", "nroom", "unit.single", "unit.multi", "unitstr.tot", "p.single", "p.multi")])

# 2. Briefly describe any patterns or relationships you observe from the ggpairs() output in question 1.

# Very high correlations between hinc and mval, p.single and p.multi, nroom and p.single (investigate multicollinearity)

# Left-skewed distributions for walkscore, mval, cbd_dist, hinc, unit_single, unit_multi

# 3. Develop a bivariate regression model using mval as the dependent variable and walkscore as the independent variable. Execute the summary() function on the model to obtain the regression output.

bivar_mval_walk <- lm(mval ~ walkscore, data = nb_chars)
summary(bivar_mval_walk)

# 4. Briefly interpret your results including coefficient of estimates and the goodness of fit for the bivariate regression model developed in question 3.

# Co-ef for walkscore: -941.9
# Goodness of fit: Adjusted R: 0.008369
# Negative relationship, but coefficient not significant at 95% confidence level
# Model has very low R-squared and adjusted R-squared: not great goodness of it


# 5. Develop a multivariate regression model using mval as the dependent variable and the following variables: walkscore, nroom, p.single (convert p.single to percentage) as independent variable. Execute the summary() function on the model to obtain the regression output.

ols_mval_wnp <- lm(mval ~ walkscore + nroom + I(p.single*100), data = nb_chars)
summary(ols_mval_wnp)


# 6. Briefly interpret the coefficient of estimates and goodness of fit for the multivariate regression developed in question 5.

# All co-efficients statistically significant at 95% confidence level.
# Walkscore: positive relationship, nroom: positive, p.single: negative
# F-statistic: significant non-zero relationship between at least one of the co-efficients

# 7. Add in.atl (1 = inside ATL city boundary, 0 = otherwise) as an independent variable in the multivariate regression model developed in question 5. How did this change the coefficients and model results? Write out the interpretation for each coefficient and the goodness of fit.
ols_mval_wnpa <- lm(mval ~ walkscore + nroom + I(p.single*100) + in.atl, data = nb_chars)
summary(ols_mval_wnpa)

# walkscore: about the same, slight decrease
# nroom: about the same, slight relative increase
# p.single: about the same, slight decrease
# ^^^^^ All still statistically significant
# in.atl -> not statistically significant 

# add in.atl did not have an effect on the significance of the model
