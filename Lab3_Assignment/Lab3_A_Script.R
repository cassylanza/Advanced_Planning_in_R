rm(list = ls()) # Cleans R environment
library(tidyverse)
library(DescTools)
setwd("/path/to/dir")
dir()


# Separate dateframes for each dataset
df.socioeconomic <- read.csv("ga_county_socioeconomic.csv")
df.health <- read.csv("ga_county_health.csv")
df.group <- read.csv("ga_county_group.csv")

# Combine into single dataframe (join by fips)
join.df_1 <- full_join(df.socioeconomic, df.health, by = "fips")

ga_county <- full_join(join.df_1, df.group, by = "fips")

#View(ga_county)

#Remove duplicate county variables and remove NAs
ga_county <- ga_county %>%
  select(-county.x, -county.y) %>%
  drop_na()

View(ga_county)


## Mean and Median
summary(ga_county)

## Standard Deviation
for (i in 1:ncol(ga_county)) {
  print(sd(ga_county[[i]]))
}



### 2.3 Custom Fxn
num_to_3ord <- function(x) {
  interval_size = (max(x) - min(x)) / 3
  print(interval_size)
  y <- ifelse(x > (max(x) - interval_size), "high",
              ifelse(x > (max(x) - 2 * interval_size), "medium", "low"))
  #print(y)
  return(y)
}

### 2.4 Applying function
obesity_cat <- num_to_3ord(ga_county$obesity_rate)

children_poverty_cat <- num_to_3ord(ga_county$children_poverty_rate)

college_cat <- num_to_3ord(ga_county$college_rate)

physical_inactivity_cat <- num_to_3ord(ga_county$physical_inactivity_rate)


## Reporting requency tables
print(table(obesity_cat))
print(table(children_poverty_cat))
print(table(college_cat))
print(table(physical_inactivity_cat))


### 2.5 New cat var for rural rate
rural_cat <- ifelse(ga_county$rural_rate < 50, "urban", "rural")

print(ga_county$rural_rate)
print(rural_cat)

print(table(rural_cat))


### 2.6 Contigency Table: Rural cat vs. college cat

rural_to_college <- table(rural_cat, college_cat)
print(rural_to_college)

chisq.test(rural_to_college)

DescTools::CramerV(rural_to_college)


### 2.7 Children_poverty_cat vs. physical_inactivity_cat

pov_to_phys <- table(children_poverty_cat, physical_inactivity_cat)
print(pov_to_phys)

chisq.test(pov_to_phys)

KendallTauB(pov_to_phys, conf.level = 0.95)

cor.test(as.numeric(as.factor(children_poverty_cat)), as.numeric(as.factor(physical_inactivity_cat)), method = "kendall")


### 2.8 Condition_group vs. Health_group
min(ga_county$condition_group)
max(ga_county$condition_group)
min(ga_county$health_group)
max(ga_county$health_group)

ggplot (data=ga_county, aes(x=condition_group)) +
  geom_histogram( binwidth=1, fill="blue", color="#e9ecef", alpha=0.9) +
  #coord_cartesian(xlim = c(0, 50)) +
  labs(x = "Condition Levels", y = "Count") +
  ggtitle("Histogram of Condition Counts (Bin size = 1)") +
  theme_dark() +
  theme(
    plot.title = element_text(size=15)
  )

ggplot (data=ga_county, aes(x=health_group)) +
  geom_histogram( binwidth=1, fill="blue", color="#e9ecef", alpha=0.9) +
  #coord_cartesian(xlim = c(0, 50)) +
  labs(x = "Health Levels", y = "Count") +
  ggtitle("Histogram of Health Counts (Bin size = 1)") +
  theme_dark() +
  theme(
    plot.title = element_text(size=15)
  )

library(ggplot2)

ggplot(ga_county, aes(x = condition_group, y = health_group)) +
  geom_point() +
  labs(title = "Scatterplot between condition group and health group",
       x = "Condition",
       y = "Health") +
  theme_minimal()

cov(ga_county$condition_group, ga_county$health_group)

cor.test(ga_county$condition_group, ga_county$health_group,
         method = "spearman")

cor.test(ga_county$condition_group, ga_county$health_group,
         method = "pearson")

library(psych)

# new data frame with only cont. variables we want to examine
condition.health.cor <- ga_county %>%
  select(condition_group, health_group)

corr.test(condition.health.cor)

#install.packages("sjPlot")
library(sjPlot)

tab_corr(condition.health.cor,
         corr.method = "spearman",
         triangle = "lower")
