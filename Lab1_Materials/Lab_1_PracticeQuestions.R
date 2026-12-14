
## Data Preparation
setwd("/path/to/dir")
dir()
rm(list = ls())
library(tidyverse)

pov.data <- read.csv("ACSDT5Y2017.C17002-Data.csv")

pov.data.sep <- pov.data %>% 
  select(c(GEO_ID, NAME, C17002_001E, C17002_002E, C17002_003E)) %>%
  separate(col=NAME, into = c("tract", "county", "state"), sep = ", ") %>% 
  rename(total = C17002_001E, under00_50 = C17002_002E, under50_99 = C17002_003E) 

## 1. Using the separate function shown above and pov.data.sep write an R script that creates a new variable pov.data.sep_id and separates the GEO_ID field into two fields 1) prefix and 2) FIPS_code. E.g.data point 140000US13001950100 -> prefix: 140000 and FIPS_code: 13001950100. Using the head function, print the first six records of the data. Which FIPS_code are for census tracts in Appling County?

pov.data.sep_id <- pov.data.sep %>%
  separate(col=GEO_ID, into = c("prefix", "FIPS_code"), sep = "US")

head(pov.data.sep_id, 6)


## 2.  Write an R script that creates a new data frame called pov.data.sep_geoid. Using the FIPS_code variable created in Question 1, create three new variables:
  
#state_code: the first 2 digits
#county_code: the next 3 digits
#tract_code: the final 6 digits
#For example, the FIPS code 13001950100 should be separated as follows:
  
#state_code = "13"
#county_code = "001"
#tract_code = "950100"
#All FIPS codes have the same 11-digit format.

pov.data.sep_geoid <- pov.data.sep_id %>%
  separate(col = FIPS_code, into = c("state_code", "county_code", "tract_code"), sep = c(2, 5))

head(pov.data.sep_geoid)


## 4. What was the total number of census tracts in Georgia in 2017? Use pov.data.sep dataset.

nrow(pov.data.sep)

## 5. What is the total number of census tracts in Fulton, DeKalb, Cobb, and Clayton Counties?

Fulton <- pov.data.sep_geoid %>%
  filter(county %in% c("Fulton County", "DeKalb County", "Cobb County", "Clayton County"))

nrow(Fulton)

## 6. Following the scripts above, write an R script that creates a new variable pov.data.5counties and selects the following counties Fannin County, Carroll County, Cherokee County, Chattahoochee County, and Douglas County in Georgia from the pov.data.sep. Calculate the percent poverty for the 5 counties selected and label the field as p.pov. How many of the datapoints in the p.pov field are `NAs?

pov.data.5counties <- pov.data.sep_geoid %>%
  filter(county %in% c("Fannin County", "Carroll County", "Cherokee County", "Chattahoochee County", "Douglas County")) %>%
  mutate( p.pov = (under00_50 + under50_99) / total)

summary(pov.data.5counties$p.pov) # includes NAs

## 7. What is the min and max population using the total field in the pov.data.5counties dataset?

summary(pov.data.5counties$total)
min(pov.data.5counties$total)
max(pov.data.5counties$total)

## 8. Calculate the median percent poverty using the p.pov field in the pov.data.5counties dataset.

median(pov.data.5counties$p.pov, na.rm = T)

# na.rm = T removes NAs

##9. Calculate the average percent poverty using the p.pov field in the pov.data.5counties dataset.

mean(pov.data.5counties$p.pov, na.rm = T)


## 10. Calculate the average percent poverty for each of the 5 counties using the pov.data.5counties dataset.

county_agg <- pov.data.5counties %>%
  group_by(county) %>%
  summarise(avg.p_pov = mean(p.pov, na.rm = T))

county_agg

## 11. Write an R script to create a new field in pov.data.5counties and label the field as percent_pop_share. For each census tract, calculate its population as a percentage of the total population of the county to which it belongs.

pov.data.5counties <- pov.data.5counties %>%
  group_by(county) %>%
  mutate(county_total = sum(total),
         percent_pop_share = (total/county_total) * 100) %>%
  ungroup()

pov.data.5counties[,3:10]

## 12. Calculate the total population for each of the 5 counties using the pov.data.5counties dataset.

county_pop <- pov.data.5counties %>%
  group_by(county) %>%
  summarise(county_total = sum(total))

county_pop