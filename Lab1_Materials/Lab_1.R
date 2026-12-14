setwd("/path/to/dir")
library(tidyverse)
dir()
pov.data <- read.csv("ACSDT5Y2017.C17002-Data.csv")
head(pov.data, 10)

pov.data$C17002_001E

# for clearing R environment
# rm(list = ls())

# new data variable with desired columns
pov.data.var <- pov.data %>% select(c(GEO_ID, NAME, C17002_001E, C17002_002E, C17002_003E))
head(pov.data.var, 10)

# Separate 'NAME' variable into three variables at a comma and a space
pov.data.sep <- separate(
  data = pov.data.var, #1st: specify the data.frame
  col = NAME, #2nd: specifiy the name of variable to parse
  into = c("tract", "county", "state"), #3rd: a list of variable names that will be created
  sep = ", ") #4th: character string used as a delimiter

head(pov.data.sep, 10)

# Separate 'GEO_ID' variable into two variables: prefix and FIPS_code
pov.data.sep_id <- separate(
  data = pov.data.sep,
  col = GEO_ID,
  into = c("prefix", "FIPS_code"),
  sep = "US"
)

head(pov.data.sep_id, 10)

# Separate 'FIPS_code' into three variables by position
pov.data.sep_geoid <- separate(
  data = pov.data.sep_id,
  col = FIPS_code,
  into = c("state_code", "county_code", "tract_code"),
  sep = c(2, 5)
)

head(pov.data.sep_geoid, 10)


#pov.data.sep <- separate(
#  data = pov.data.var,
#  col = NAME,
#  into = c("tract", "county", "state"),
#  sep = ", "
#)

# Pipe operator %>% for renaming columns
pov.data.sep <- pov.data.sep %>% rename(
  total = C17002_001E,
  under00_50 = C17002_002E,
  under50_99 = C17002_003E
)
head(pov.data.sep)

# return total number of entries
count(pov.data.var)

# Filtering by county names using pipe operator - filter()
pov.data.4county <- pov.data.sep %>%
  filter(county %in% c("Fulton County", "DeKalb County", "Cobb County", "Clayton County"))

head(pov.data.4county, 10)

# Calculate percentages using pipe operator - mutate()
pov.data.4county <- pov.data.4county %>%
  mutate(p.pov = (under00_50 + under50_99) / total)
summary(pov.data.4county$p.pov) # summary stats

# remove NAs - drop_na()
df.ready = pov.data.4county %>%
  drop_na(p.pov)
summary(df.ready)


