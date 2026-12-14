rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

## 1. Import the data and assign it to an R object (dataframe) called lab4. Click lab4 in your R environment (or type View(lab4)) and explore the data. What kinds of data cleaning process needs to be done?

lab4 <- read.csv("neighborhood_characters.csv")
head(lab4, 20)


## 2. After reviewing the data, you decided to clean this dataset by removing an irrelevant variable (note) and dropping missing values. You also decided to changing the values in transit_access variable into lower cases and replace med values with medium for consistency. Lastly, you decided to specify orders from low to high for this variable. Complete the data cleaning process. Use str(lab4) to check whether the data cleaning process worked or not.

# Hint 1: You can use str_to_lower() function to convert string (character) type values into lower cases.
# Hint 2: You can use ifelse() function to replace medium with med. Type ??ifelse and click base::ifelse in Help console to see more detail.

lab4_clean <- lab4 %>%
  mutate(transit_access = str_to_lower(transit_access),
         transit_access = ifelse(transit_access == "med", "medium", transit_access),
         transit_access = factor(transit_access, levels = c('low', 'medium', 'high'), ordered = T)) %>%
  select(-note) %>%
  drop_na()

str(lab4_clean) # shows type of each column/ variable
head(lab4_clean, 20)



## 3. Convert continuous variables of average household income (avg_income), population density (pop_density), car ownership rate (car_ownership_rate) into categorical variable using the following breakdowns and assign them to variables called income_category, density_category, and car_ownership_category, respectively. Then, convert them as factor variable using factor() function, specifying the order using the levels = argument. Use the table() and str() functions on each of the new field you created to check your outcomes.

#Category	avg_income	pop_density	car_ownership_rate
#low	<$40,000	<3,000	<0.60
#medium	$40,000 - $80,000	3,000–6,000	0.60 - 0.80
#high	>$80,000	>6,000	> 0.80
#Hint: You can use either cut() or ifelse() function for this question.

lab4_clean <- lab4_clean %>% 
  mutate(income_category = ifelse(avg_income < 40000, 'low', ifelse(avg_income >= 40000 & avg_income <= 80000, 'middle', 'high')),
         density_category = ifelse(pop_density < 3000, 'low', ifelse(pop_density > 6000, 'high', 'middle')),
         car_ownership_category = ifelse(car_ownership_rate< 0.6, 'low', 
                                         ifelse(car_ownership_rate >= 0.6 & car_ownership_rate <= 0.8, 'medium', 'high')))



# Using cut() function
lab4_clean <- lab4_clean %>% 
  mutate(income_category = cut(avg_income, 
                               breaks= c(0, 40000, 80000, Inf), 
                               labels = c('low', 'middle', 'high'),
                               include.lowest = TRUE,
                               ordered_results = TRUE,
                               right = TRUE),
         
         density_category = cut(pop_density, 
                                breaks= c(0, 3000, 6000, Inf),
                                labels = c('low', 'middle', 'high'),
                                include.lowest = TRUE,
                                ordered_results = TRUE,
                                right = TRUE),
         
         car_ownership_category = cut(car_ownership_rate, 
                                      breaks= c(0, 0.6, 0.8, Inf),
                                      labels = c('low', 'middle', 'high'),
                                      include.lowest = TRUE,
                                      ordered_results = TRUE,
                                      right = TRUE))

# Specifying order using factor() function and 'levels' = ` argument`

lab4_clean <- lab4_clean %>%
  mutate(income_category = factor(income_category, levels = c('low', 'middle', 'high'), ordered = T),
         density_category = factor(density_category, levels = c('low', 'middle', 'high'), ordered = T),
         car_ownership_category = factor(car_ownership_category, levels = c('low', 'middle', 'high'), ordered = T)) %>%
  drop_na()

head(lab4_clean)
str(lab4_clean)

table(lab4_clean$income_category)
str(lab4_clean$income_category)

table(lab4_clean$density_category)
str(lab4_clean$density_category)

table(lab4_clean$car_ownership_category)
str(lab4_clean$car_ownership_category)


## 4. Create two contingency tables comparing each of income_category and density_category to transit_access (i.e., income_category vs. transit_access; density_category vs. transit_access). Briefly explain what you can observe from the contingency tables.

table(lab4_clean$income_category, lab4_clean$transit_access)

table(lab4_clean$density_category, lab4_clean$transit_access)


## 5. Conduct Chi-square tests of independence to check association between the pairs of variables you used in Question 4. Interpret your results.

chisq_IvT <- chisq.test(lab4_clean$income_category, lab4_clean$transit_access)

chisq_IvT

chisq_DvT <- chisq.test(lab4_clean$density_category, lab4_clean$transit_access)

chisq_DvT


## 6. Compute Cramer’s V using the pairs of variables you used in Question 4. Compare the result of the Cramer’s V with the result of Chi-square test in Question 5. Interpret the result and draw conclusions.

cramerV_IvT <- DescTools::CramerV(lab4_clean$income_category, lab4_clean$transit_access)
cramerV_IvT

cramerV_DvT <-DescTools::CramerV(lab4_clean$density_category, lab4_clean$transit_access)
cramerV_DvT

## 7. Compute Kendall’s Tau-B and Tau-C to check the association between car ownership and transit access. Compare the result for Kendall’s Tau-B and Tau-C. Interpret your results and draw your conclusions.

cor.test(as.numeric(lab4_clean$car_owndership_category), as.numeric(lab4_clean$transit_access), method = 'kendall')

library(DescTools)
KendallTauB(lab4_clean$car_ownership_category, lab4_clean$transit_access)
StuartTauC(lab4_clean$car_ownership_category,lab4_clean$transit_access)


## 8. Create a custom function that calculates the Goodman-Kruskal’s Lambda which takes a contingency table as its input argument. 

custom_Lambda <- function(tab) {
  n <- sum(tab)
  
  # Errors when X is not known
  E1 <- n - max(colSums(tab))
  
  # Errors when X is known
  E2 <- n - sum(apply(tab, 1, max))
  
  lambda <- (E1 - E2) / E1
  
  return(lambda)
}

## 9. Using your custom function, compute the Goodman-Kruskal’s lambda between income_category and transit_access. To check your custom function, compare the results of using your custom function and the built-in Lambda() function. Interpret your result and draw your conclusions.

tab = table(lab4_clean$income_category, lab4_clean$transit_access)
custom_Lambda(tab)

Lambda(tab, direction = "column")
