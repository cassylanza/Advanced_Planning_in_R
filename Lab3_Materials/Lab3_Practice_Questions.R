rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()
library(psych)

## 1. We have the potato yield from 12 different farms as shown in the code below. We know that the standard potato yield for the given variety is \(\mu\) = 20. Assuming potato yield is normally distributed, test if the potato yield from these farms is significantly better than the standard yield. Report your test statistics, degree of freedom, and p-value.

x <- c(21.5, 24.5, 18.5, 17.2, 14.5, 23.2, 22.1, 20.5, 19.4, 18.1, 24.1, 18.5)

t.test(x, mu = 20, alternative = 'greater')

#t.test(sample, mu, one-sided greater)

## 2. According to Automated Passenger Count (APC) data from MARTA in January 2020, the average weekday MARTA transit Average Passenger Count (APC) is 1300. Suppose that MARTA wants to know whether transit ridership on Tuesdays is less than the weekday average. To find out, they take a random sample of 18 routes on Tuesdays, and measure their APCs as shown in Table 1. They want you to determine whether the average APC on a Tuesday is significantly less than the overall weekday average APC. Assuming transit average passenger count is normally distributed. Conduct the appropriate hypothesis test, at the 1% significance level. Report your test statistics,degree of freedom, and p-value.

tues_apc <- c(1200, 1066, 1269, 1181, 1451, 1207, 1715, 1202, 1626, 1460, 1507, 1521, 1274, 1011, 1082, 1550, 1140, 1515)

t.test(tues_apc, mu = 1300, alternative = "less", conf.level = .99)
?t.test()

## 3. In a scientific test of astrology, for each of 116 adult subjects, an astrologer prepared a horoscope based on the positions of the planets and the moon at the moment of the person’s birth. Each subject also filled out a California Personality Index survey. For each adult, his or her birth data and horoscope were shown to an astrologer with the results of the personality survey for that adult and for two other adults randomly selected from the population. The astrologer was asked which personality chart of the three subjects was the correct one for that adult, based on their horoscope. The astrologers were correct with 40 of their 116 predictions. Test the hypothesis that the astrologers were correct in their predictions more than 1/3 of the time at an alpha level of 0.05. Report your test statistics, degree of freedom, and p-value.

prop.test(40, 116, p = 1/3, alternative = "greater", correct = FALSE)

#prop.test(successes, trials, p = proportion to compare, alternative hypothesis)

## OR

# cumulative probability P(X < 40)
pbinom(39, size = 116, prob = 1/3, lower.tail = FALSE)

1- pbinom(39, size = 116, prob = 1/3)

p_hat <- 40/116
p0 <- 1/3
n <- 116

z <- (p_hat - p0) / sqrt(p0 * (1 - p0) / n)
z

## 4. We are interested in comparing the number of pedestrians crossing intersections A and B during the peak hours on weekdays. The two intersections are in totally different neighborhoods, far apart. Pedestrian data (during 15-minute intervals) at the two intersections are sampled during peak hours on a random weekday and shown in the Table below. Assuming that pedestrians crossing of intersections A and B is normally distributed
## Test the hypothesis that the mean number of pedestrians crossing intersection B differs from the mean number crossing intersection A, assuming the population variances are equal. Report your test statistics, degree of freedom, and p-value.

A <- c(70, 56, 89, 60, 91, 85, 101, 51, 65, 76, 98, 74, 89, 62, 80, 81, 74, 89, 87, 66)
B <- c(65, 67, 51, 58, 79, 62, 55, 75, 43, 78, 98, 94, 70, 71, 69, 76, 87, 81, 78)

t.test(A, B, var.equal = TRUE)


## 5. Using the information provided in question 4. Test the hypothesis that the mean number of pedestrians crossing intersection B differs from the mean number crossing intersection A, assuming the population variances are unequal. Report test statistics, degree of freedom, and p-value.

t.test(A, B, var.equal = FALSE)


## 6. What’s the difference between your two answers (question 4 and question 5)? Interpret your results.

# A t-test with equal variance assumes that the variances of the two populations are the same, while it does not in a t-test with unequal variance. The equal variance test uses a pooled variance, while the unequal variance test (i.e., Welch’s t-test) adjusts the degree of freedom to account for the differences in variance.

# In this case, both models show similar results because the sample variances are similar. There is no statistically significant difference in the average number of pedestrians between intersection A and B.


## 7.  The following code will give you df.ready_5counties data as we did in lab 2. Using this data, conduct an appropriate hypothesis test to examine whether the mean proportion of population below poverty line differs among the 5 counties. Assume that p.pov is normally distributed and use 5% significance level. What conclusion can you draw? Report your test statistics, degree of freedom, and p-value.

# read the data 
library(tidyverse)
pov.data <-read.csv('ACSDT5Y2017.C17002-Data.csv')

df.ready_5counties <- pov.data %>% 
  # subset dataframe to selected columns 
  select(c(GEO_ID, NAME, C17002_001E, C17002_002E, C17002_003E)) %>%
  # separate 'NAME' variable into three variables at a comma and a space
  separate(col=NAME, into = c("tract", "county", "state"), sep = ", ") %>% 
  # rename column C17002_001E, C17002_002E, C17002_003E
  rename(total = C17002_001E, under00_50 = C17002_002E, under50_99 = C17002_003E) %>% 
  # filter census tracts to those in the Atlanta four counties 
  filter(county %in% c('Fannin County', 'Carroll County', 'Cherokee County', 'Chattahoochee County', 'Douglas County')) %>% 
  # create a new variable called p.pov that represent **the proportion of people whose income is lower than the poverty line**
  mutate(p.pov = (under00_50 + under50_99) / total) %>% 
  # remove NAs in the p.pov variable 
  drop_na(p.pov)
df.ready_5counties

summary(aov(p.pov ~ county, data = df.ready_5counties))


## 8. You will use the dataset student_ratings.csv. It represents the exam scores of 40 students before and after taking a course.

# You want to know whether the course was effective or not. Assuming that the difference between the before and after scores are normally distributed, conduct an appropriate hypothesis test at the 5% significance level by following the steps below:

# State the null and alternative hypotheses (in statistical terms).
#\(H_0\): mu_2 - mu_1 = 0
  #\(H_A\): mu_2 - mu_1 > 0
  #Report your test statistics, degree of freedom, p-value.
#Interpret your results.

df.students <- read.csv("student_ratings.csv")
View(df.students)

t.test(df.students$before, df.students$after, paired = TRUE)

# Since the p-value is smaller than 0.05, we reject the null hypothesis at the 5% significance level. We conclude that students’ exam scores significantly increased after taking the course, suggesting that the course was effective in improving students’ performance.


## 9. The course was designed with the goal that more than 40% of students would improve their exam scores by at least 5 points after taking the course. Evaluate whether the course achieved this goal by following the steps below:

#Create a variable indicating whether each student’s exam score increased by at least 5 points, and report the number and proportion of students who achieved this improvement.
#State the null and alternative hypotheses in statistical terms.
#\(H_0\): p <= .40
  #\(H_A\): p > .40
#Conduct an appropriate hypothesis test and report the test statistics and p-value Interpret your results. Is there sufficient statistical evidence to conclude that the course achieved its goal?

df.students$improved <- df.students$after - df.students$before >= 5

sum(df.students$improved)

mean(df.students$improved)

prop.test(
  x = sum(df.students$improved),
  n = nrow(df.students),
  p = 0.40,
  alternative = "greater",
  correct = FALSE
)
