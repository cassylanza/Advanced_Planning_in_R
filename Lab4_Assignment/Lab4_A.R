rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(DescTools)
setwd("/path/to/dir")
dir()

df_uber <- read.csv("urban_data.csv")

summary(df_uber)
sd(df_uber$transit_access)
sd(df_uber$pct_renters)
sd(df_uber$median_income)
sd(df_uber$rent_burden)

table(df_uber$in_city, df_uber$housing_type)

df_cont <- df_uber %>%
  select(-c(in_city, housing_type))

library(GGally)

ggpairs(df_cont[ ,c("transit_access", "pct_renters", "median_income", "rent_burden")])

View(df_uber)

ols1 <- lm(rent_burden ~ transit_access, data = df_uber)

ols2 <- lm(rent_burden ~ transit_access + pct_renters + median_income + in_city + housing_type, data = df_uber)

tab_model(ols1, ols2,
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          pred.labels = c("(Intercept",
                          "Transit Access",
                          "% Renters",
                          "Median Household Income",
                          "Within/ Outside City",
                          "Housing Type"),
          dv.labels = c("dependent = % Income Spent on Rent",
                        "dependent = % Income Spent on Rent"),
          string.stat = 't-stat')

summary(ols2)

View(df_uber)

anova(ols1, ols2)

# install.packages("lmtest")
library(lmtest)

ols2 <- lm(rent_burden ~ transit_access + pct_renters + median_income + as.factor(in_city) + as.factor(housing_type), data = df_uber)
summary(ols2)

#ols2 <- lm(rent_burden ~ transit_access + pct_renters + median_income + in_city + housing_type, data = df_uber)

resettest(ols2, power = 2:3, type = "regressor")

ncvTest(ols2)
bptest(ols2)

plot(predict(ols2),
     ols2$residuals,
     xlab = "Predicted values",
     ylab = "Residuals",
     main = "Residuals vs. Predicted")
abline(h = 0, col = 'red', lty = 2)

coeftest(ols2, vcov = vcovHC(ols2, type = "HC1"))

# https://strengejacke.github.io/sjPlot/articles/tab_model_robust.html
tab_model(ols2,
          vcov.fun = "HC1",
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          pred.labels = c("(Intercept",
                          "Transit Access",
                          "% Renters",
                          "Median Household Income",
                          "Within/ Outside City",
                          "Housing Type"),
          dv.labels = c("dependent = % Income Spent on Rent"),
          string.stat = 't-stat')

ols3 <- lm(rent_burden ~ transit_access + pct_renters + median_income + in_city + housing_type + (in_city:housing_type), data = df_uber)

summary()

tab_model(ols2, ols3,
          show.ci = 0.95,
          show.se = TRUE,
          show.stat = TRUE,
          pred.labels = c("(Intercept",
                          "Transit Access",
                          "% Renters",
                          "Median Household Income",
                          "In City (Outside)",
                          "Housing Type (Multi)",
                          "Housing Type (Single)",
                          "In City (Outside) * Housing Type (Multi)",
                          "In City (Outside) * Housing Type (Single)"),
          dv.labels = c("dependent = % Income Spent on Rent",
                        "dependent = % Income Spent on Rent"),
          string.stat = 't-stat')

if (!require("interactions")) install.packages("interactions")
if (!require("emmeans")) install.packages("emmeans")

packages <- c("tidyverse", "psych", "GGally", "interactions", "emmeans", "stargazer")
invisible(lapply(packages, library, character.only = TRUE))

interact_plot(ols3,
              pred = in_city,
              modx = housing_type,
              plot.points = TRUE,
              interval = TRUE,
              x.label = "Age",
              y.label = "Predicted salary",
              legend.main = "Sex")
cat_plot(
  model = ols3,
  pred = in_city,     # X-axis predictor
  modx = housing_type,        # Moderator (colors/lines)
  geom = "line",        # "line" for line plots, or "bar" for a bar chart
  point.shape = TRUE,   # Adds dots to points
  #errorbar.vwidth = 0.1 # Adds confidence interval error bars
)




cat_plot(ols3,
         pred = in_city,
         modx = housing_type,
         geom = "line",
         interval = FALSE,
         x.label = "In City",
         y.label = "Housing Type",
         legend.main = "% Income Spent on Rent")
