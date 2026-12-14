rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()


## 1. In last week’s lab, we learned how to join two different tables. Write an R script that will join geographic_area.csv and edu_income.csv that you can find from the “Lab5_Data.zip” file. Hint: You have to find the appropriate field common to each table. You might have to adapt one of the fields in edu_income.csv so that it matches a field in geographic_area.csv. Use inner_join to join the two tables. Please, ensure that both fields are of the same data type.

edu_income <- read.csv("edu_income.csv")
geographic_area <- read.csv("geographic_area.csv")

View(edu_income)
View(geographic_area)

edu_income <- separate(data = edu_income, col = GEO_ID, into = c("prefix" , "GEOID"), sep = "US")

edu_income$GEOID <- as.numeric(edu_income$GEOID)

join.df <- inner_join(edu_income, geographic_area, by = "GEOID")

str(join.df)
summary(join.df)


## 2. Create two separate dafaframes, urban and rural, using the geographic.area variable. Using the ggplot2 package, create scatterplots showing the relationship between p.someCol and hinc.num by geographic area type. Add appropriate graphic components (title, labels, etc.) to make your plots more readable.

urban <- join.df %>%
  filter(geographic.area %in% c("Urban"))

head(urban, 20)

rural <- join.df %>%
  filter(geographic.area %in% c("Rural"))

head(rural, 20)

library(ggplot2)

ggplot(urban, aes(x = p.someCol, y = hinc.num)) +
  geom_point() +
  labs(title = "Scatterplot of some college vs. household income (Urban)",
       x = "Proportion of population with some college",
       y = "Household Income") +
  theme_minimal()

ggplot(rural, aes(x = p.someCol, y = hinc.num)) +
  geom_point() +
  labs(title = "Scatterplot of some college vs. household income (Rural)",
       x = "Proportion of population with some college",
       y = "Household Income") +
  theme_minimal()

## 3. What can you observe or infer visually from the scatterplots created in question 2?

# There is a slight negative relationship between some college and household income in urban areas, and a slight positive relationship in rural areas


## 4. Calculate the correlation coefficient between p.someCol and hinc.num using the joined data. Is the correlation statistically significant at the 5% significance level? Interpret the direction and strength of the relationship based on the results.

cor.test(join.df$p.someCol, join.df$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = .95)
# correlation coefficient: -0.216 (weak negative relationship), p-value < 0.05 -> reject null

## 5. Calculate the correlation coefficients between p.someCol and hinc.num across the geographic area type. What conclusion can you draw from the outcome?

cor.test(urban$p.someCol, urban$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = .95)

cor.test(rural$p.someCol, rural$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = .95)

# Urban: correlation coefficient = -0.297 (p-val < 0.05) --> negative relationship

# Rural: correlation coefficient = 0.314 (p-val < 0.05) --> positive relationship

## 6. Compare your answers in question 4 and 5, what conclusion can you draw?

# The relationship between the proportion of residents with some college degree and median household income differs substantially by geographic area type. A higher proportion of residents with some college education is associated with lower median household income in urban areas but higher median household income in rural areas.


## 7. Using the ggplot2 package, create scatterplots showing the relationship between p.graduate and hinc.num by geographic area type. Add appropriate graphic components (title, labels, etc.) to make your plots more readable.

ggplot(urban, aes(x = p.graduate, y = hinc.num)) +
  geom_point() +
  labs(title = "Scatterplot of college graduates vs. household income (Rural)",
       x = "Proportion of population that graduated college",
       y = "Median Household Income") +
  theme_minimal()

ggplot(rural, aes(x = p.graduate, y = hinc.num)) +
  geom_point() +
  labs(title = "Scatterplot of college graduates vs. household income (Rural)",
       x = "Proportion of population that graduated college",
       y = "Median Household Income") +
  theme_minimal()


## 8. Calculate the correlation coefficients between p.graduate and hinc.num, using the joined data. What conclusion can you draw from the outcome?

cor.test(urban$p.graduate, urban$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = .95)

cor.test(rural$p.graduate, rural$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = .95)

cor.test(join.df$p.graduate, join.df$hinc.num,
         alternative = "two.sided",
         method = "pearson",
         conf.level = .95)

# correlation coefficient: 0.712 (strong positive relationship), p-value < 0.05 -> reject null

# Urban: correlation coefficient = 0.699 (p-val < 0.05) --> strong positive relationship

# Rural: correlation coefficient = 0.533 (p-val < 0.05) --> strong positive relationship



## 9. Convert p.graduate and hinc.num into ordinal variables using the quantile() function. Break the p.graduate into “very low”, “low”, “medium”, “high”, and hinc.num into “poor”, “lower-middle class”, “upper-middle class”, “wealthy”. Label the first new field as p.graduate_category and the second as hinc.num_category. Using these categorical variables, measure the association between p.graduate_category and hinc.num_category. What conclusion can you draw from the outcome? You can refer to the materials of Lab 4 for this question.

join.df <- join.df %>%
  mutate(
    p.graduate_ord = cut(p.graduate,
                         breaks = quantile(p.graduate),
                         labels = c("very low", "low", "medium", "high"),
                         ordered_result = TRUE,
                         include.lowest = TRUE),
    hinc.num_ord = cut(hinc.num,
                       breaks = quantile(hinc.num),
                       labels = c("poor", "lower-middle class", "upper-middle class", "wealthy"),
                       order_result = TRUE,
                       include.lowest = TRUE))

cor.test(as.numeric(join.df$p.graduate_ord), as.numeric(join.df$hinc.num_ord),
         #alternative = "two.sided",
         method = "kendall", # have to use kendall's tau for ordinal
         #conf.level = 0.95
         )

## 10. Compare your answers in question 8 and 9, what conclusion can you draw?

# Both results indicate a statistically significant positive association between graduate educational attainment and household income. However, the two measures are not directly comparable because Pearson’s correlation measures the linear relationship between two continuous variables, while Kendall’s Tau measures the ordinal association between ranked or ordinal variables.

# The results demonstrate that the appropriate measure of association depends on the measurement level of the variables. Converting continuous variables into categories also simplifies the data and results in some loss of information.

