rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

# Install required packages
install.packages("DescTools")
install.packages("rcompanion")

# Call packages using library()
library(tidyverse)
library(DescTools)
library(rcompanion)

# Load the data from your Lab4 folder
edu <- read.csv("Lab4_edu.csv") # Education data
income <- read.csv("Lab4_hinc.csv") # Income data

# Check the data
head(edu)
head(income)

# Change variable names and dropping irrelevant columns

# (1) Income data
income <- income %>%
  rename(hinc = B19013_001E) %>%
  select(GEO_ID, NAME, hinc)

# (2) Education data
edu <- edu %>%
  rename(total = B06009_001E,
         lessHS = B06009_002E,
         HS = B06009_003E,
         someCol = B06009_004E,
         bachelor = B06009_005E,
         graduate = B06009_006E) %>%
  select(GEO_ID, NAME, total, lessHS, HS, someCol, bachelor, graduate)

# Join edu.var and income.var together to create join.df
join.df <- full_join(edu, income, by = "GEO_ID")

# Check the result
str(join.df)

# Removing NAME variable and renaming to NAME -> just one NAME var
join.df <- join.df %>%
  select(-NAME.y) %>%
  rename(NAME = NAME.x)

# Separate NAME column (note that we need to supply NAME.x or NAME.y here)
join.df.county <- join.df %>%
  separate("NAME", c("tract", "county", "state"), sep = ", ") %>%
  filter(county %in% c("Fulton County", "DeKalb County", "Clayton County", "Cobb County"))

# Check the number of occurrences of each county in the 'country' column
table(join.df.county$county)

# Convert the number of graduate holders to proportion
join.df.county <- join.df.county %>%
  mutate(p.lessHS = lessHS / total,
         p.HS = HS / total,
         p.someCol = someCol / total,
         p.bachelor = bachelor / total,
         p.graduate = graduate / total)

# Check the result
summary(join.df.county)

# Filtering NAs out
join.df.na <- join.df.county %>%
  drop_na()

# Check the result
summary(join.df.na)

# Converting hinc variable from char to num
join.df.na <- join.df.na %>%
  mutate(hinc = as.numeric(as.character(hinc)))

# Check the result
summary(join.df.na$hinc)

# Drop rows that contain NA in hinc
df.ready <- join.df.na %>%
  drop_na(hinc)

# Check the result
summary(df.ready)

write.csv(df.ready, file = "df.ready.csv", row.names = FALSE)

# Cut a continuous variable into an ordinal variable
df.ready <- df.ready %>%
  mutate(hinc.ord = cut(hinc,
                        breaks = quantile(hinc),
                        labels = c("poor", "lower-middle", "upper-middle", "wealthy"),
                        ordered_result = TRUE,
                        include.lowest = TRUE),
         p.graduate.ord = cut(p.graduate,
                              breaks = quantile(p.graduate),
                              labels = c("very low", "low", "medium", "high"),
                              ordered_result = TRUE,
                              include.lowest = TRUE))

# Check the result
table(df.ready$hinc.ord)
table(df.ready$p.graduate.ord)

# quantile function
quantile(df.ready$hinc)

# building a contingency table w/ new ordinal vars
ctable <- table(df.ready$hinc.ord, df.ready$county)
ctable

# Run a chi-square test
chisq.test(df.ready$hinc.ord, df.ready$county) # you can supply the two vectors separately
chisq.test(ctable) # you can supply the output of the table() function

chisq.test(df.ready$p.graduate.ord, df.ready$county)

# BAD EXAMPLE -> no factor level
cor.test(df.ready$hinc.ord, df.ready$p.graduate.ord, method = "kendall")

# Tau-b (with categories converted to numbers to be meaningful for test)
cor.test(as.numeric(df.ready$hinc.ord), as.numeric(df.ready$p.graduate.ord), method = "kendall")

# Desc tools KandallTauB to include confidence level
Kendall_taub_b_result <- KendallTauB(df.ready$hinc.ord, df.ready$p.graduate.ord, conf.level = 0.95)
print(Kendall_taub_b_result)

# Use contingency table for input
tab <- table(df.ready$hinc.ord, df.ready$p.graduate.ord)
KendallTauB(tab, conf.level = 0.95)

# Use contingency table input for Tau C
tab <- table(df.ready$hinc.ord, df.ready$p.graduate.ord)
StuartTauC(tab)

### Goodman-Kruskals' Lambda
# Lambda - row
Lambda(df.ready$hinc.ord,
       df.ready$p.graduate.ord,
       direction = "row")

# using cross tab instead of vector
lambda.table <- table(df.ready$hinc.ord, df.ready$p.graduate.ord)

Lambda(lambda.table, direction = "row")

# Cramer's V
DescTools::CramerV(df.ready$hinc.ord,
                   df.ready$p.graduate.ord)

rcompanion::cramerV(df.ready$hinc.ord,
                    df.ready$p.graduate.ord)


### Custom Functions in R
x <- c(10, 20, 30, 40, 50)
mean(x)
sum(x)


### Function format example
function_name <- function(input) {
  # Calculations using the input
  return(output)
}

my_mean <- function(x) {
  total <- sum(x)
  n <- length(x)
  
  result <- total / n
  
  return(result)
}

x2 <- c(1, 2, 3, 4, 5)
my_mean(x2)

y <- c(3, 8, 12, 15, 22, 30)
my_mean(y)

custom_cramerV <- function(tab) {
  chi <- chisq.test(tab, correct = FALSE)
  chi_sq <- as.numeric(chi$statistic)
  
  n <- sum(tab) # number of obs
  r <- nrow(tab) # num rows
  c <- ncol(tab) # num cols
  
  V <- sqrt(chi_sq / (n * min(r - 1, c - 1)))
  
  return(V)
}

tab <- table(df.ready$hinc.ord, df.ready$p.graduate.ord)

custom_cramerV(tab)

DescTools::CramerV(tab)





### Practice Questions
dir()
lab4 <- read.csv("neighborhood_characters.csv")
#View(lab4)

lab4 <- lab4 %>%
  select(-note)

lab4$transit_access <- str_to_lower(lab4$transit_access)
lab4$transit_access <- ifelse(lab4$transit_access == "med", "medium",
                              ifelse(lab4$transit_access == "medium", "medium",
                                     ifelse(lab4$transit_access == "low", "low",
                                            ifelse(lab4$transit_access == "high", "high", NA))))
lab4$transit_access.ord <- ifelse(lab4$transit_access == "low", 1,
                                  ifelse(lab4$transit_access == "medium", 2,
                                         ifelse(lab4$transit_access == "high", 3, NA)))

lab4 <- lab4 %>%
  drop_na()


lab4$income_category <- ifelse(lab4$avg_income < 40000, "low",
                               ifelse(lab4$avg_income <= 80000, "med", "high"))
lab4$density_category <- ifelse(lab4$pop_density < 3000, "low",
                               ifelse(lab4$pop_density <= 6000, "med", "high"))
lab4$car_ownership_category <- ifelse(lab4$car_ownership_rate < .60, "low",
                                ifelse(lab4$car_ownership_rate <= .80, "med", "high"))

lab4 <- lab4 %>%
  mutate(income_category = as.numeric(as.character(income_category)),
         density_category = as.numeric(as.character(density_category)),
         car_ownership_category = as.numeric(as.character(car_ownership_rate)))


