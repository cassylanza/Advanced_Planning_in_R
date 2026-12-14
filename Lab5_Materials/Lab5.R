rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

#read in the income and education data 
hinc.edu <- read.csv("data_from_lab4_edu_hinc.csv")

# Check the data
head(hinc.edu)

# remove irrelevant variables
hinc.edu <- hinc.edu %>%
  select(-total.error, -lessHS.error, -HS.error, -someCol.error, -bachelor.error, -graduate.error, -NAME.y, -hinc.error)

# Part 1: Covariance and Correlation

# Creating a scatterplot between hinc and p.graduate
plot(hinc.edu$p.graduate,
     hinc.edu$hinc.num,
     main = "Scatterplot between % graduate degree \n and median household income",
     xlab = "Proportion of residents with graduate degrees",
     ylab = "Median household income",
     col = "blue")

#using ggplot2

library(ggplot2)

ggplot(hinc.edu, aes(x = p.graduate, y= hinc.num)) +
  geom_point() +
  labs(title = "Scatterplot between % graduate degree and median household income",
       x = "Proportion of residents with graduate degrees",
       y = "Median household income") +
  theme_minimal()

# Covariance
cov(hinc.edu$graduate, hinc.edu$hinc.num)

# Correlation
cor.test(hinc.edu$p.graduate, hinc.edu$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = 0.95)

# Creating a Scatterplot between hinc and p.HS
plot(hinc.edu$p.HS,
     hinc.edu$hinc.num,
     main = "Scatterplot between % high school graduate \n and median household income",
     xlab = "Proportion of residents with high school diploma",
     ylab = "Median household income",
     col = "blue")


cor.test(hinc.edu$p.HS, hinc.edu$hinc.num)

cor.test(hinc.edu[hinc.edu$county == 'Clayton County',]$p.HS,
         hinc.edu[hinc.edu$county == 'Clayton County',]$hinc.num)


### Creating and Reporting Correlation Tables
# install.packages("psych")
library(psych)

# new data frame with only cont. variables we want to examine
hinc.edu.cor <- hinc.edu %>%
  select(hinc.num, p.lessHS, p.HS, p.someCol, p.bachelor, p.graduate)

corr.test(hinc.edu.cor)


#sjPlot package for pretty printing
install.packages("sjPlot")
library(sjPlot)

# symmetric table -> only need to show bottom "triangle"
# * (.05), ** (.01), *** (.001) denotes significance
tab_corr(hinc.edu.cor,
         corr.method = "pearson",
         triangle = "lower")

# Setting p.numeric = TRUE reports the numerical p-values rather than only using significance symbols.

tab_corr(
  hinc.edu.cor,
  triangle = "lower",
  p.numeric = TRUE
)


install.packages("GGally")
library(GGally)

# Diagonal cells: distribution of each variable (symmetric or skewed)
# Lower triangle: scatterplots for each pair of vars
# Upper triangle: correlation coefficient w/ statistical significance

ggpairs(hinc.edu.cor)


# Practice Questions
#1: In last week’s lab we learned how to join two different tables. Write an R script that will join geographic_area.csv and edu_income.csv. Hint: You have to find the appropriate field common to each table. You might have to adapt one of the fields in edu_income.csv so that it matches a field in geographic_area.csv. Use inner_join to join the two tables. Please, ensure that both fields are of the same data type.

