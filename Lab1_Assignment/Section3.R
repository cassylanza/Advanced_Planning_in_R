rm(list = ls()) # Cleans R environment
library(tidyverse)
setwd("/path/to/dir")
dir()

#3.1: 
## Probability of "success": 60% students live OFF campus (since 40% live ON)
## Sample size (n): 20 students
## Probability that AT LEAST 13 live OFF-campus ("success")

## P(X >= 13) -> 1 - P(X < 12)
## Cumulative Probability -> pbinom()
1 - pbinom(12, size = 20, prob = 0.6)

#3.2:
## Pop. avg: 30 min
## Std. dev: 12. min
## Sample size (n): 36 students
## Probability sample's average commute time > 33 min?

## P(X > 33)
## Probability -> Area under the curve -> pnorm()
## Standard to Z-score: (sample mean - pop. mean) / (std. error)
## where std. error = pop. std. dev. / sqrt(n)

Z <- (33 - 30) / (12 / sqrt(36))
1 - pnorm(Z)


#3.3:
## mean = 75
## std. dev. = 15
## bike sticker? >=10%
## Minimum score --> quantile answer
## Use .90 instead of .10 -> top 10 percent quantile val ALSO bottom 90 percent

qnorm(.95, mean = 75, sd = 15)

(330 - 364) / (120 / sqrt(36))

pt(-1.7, 35)

(1261 - 1253) / (59 / sqrt(100))