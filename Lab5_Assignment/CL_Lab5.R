rm(list = ls()) # Cleans R environment
library(tidyverse)
library(psych)
library(DescTools)
setwd("/path/to/dir")
dir()

packages <- c("tidyverse", "GGally", "car", "lmtest", "sandwich", "stargazer")
invisible(lapply(packages, library, character.only = TRUE))

df_cr <- read.csv("credit_risk.csv")

View(df_cr)
summary(df_cr)
describe(df_cr)

unique(df_cr$default)
unique(df_cr$loan_purpose)

# Factoring
df_cr_factor <- df_cr %>%
  select(-ID) %>%
  mutate(default = factor(default, levels = c("Repaid", "Default")),
         loan_purpose = factor(loan_purpose, levels = c("Personal", "DebtConsolidation", "HomeImprovement")))

View(df_cr_factor)

table(df_cr_factor$default, df_cr_factor$late_payment)
table(df_cr_factor$default, df_cr_factor$loan_purpose)



ggpairs(df_cr_factor[,c("default", "hinc", "debt_ratio", "emp_years", "loan")],
        mapping = ggplot2::aes(color = default, alpha = 0.5))


## 2.5
df_cr_01 <- df_cr_factor %>%
  mutate(default01 = as.numeric(as.character(factor(default, levels = c("Repaid", "Default"), labels = c(0, 1)))))

ols1 <- lm(default01 ~ hinc + debt_ratio + late_payment + emp_years + loan + loan_purpose, data = df_cr_01)
summary(ols1)
tab_model(ols1, 
          show.ci = 0.95, 
          show.se = TRUE, 
          show.stat = TRUE,
          pred.labels = c("(Intercept)", 
                          "Household income ($10,000)", 
                          "Monthly debt payments divided by monthly income",
                          ">= 1 late payment",
                          "Yrs with current employer",
                          "Loan amount ($10,000)",
                          "Loan Purpose (Debt Consolidation)",
                          "Loan Purpose (Home Improvement)"), 
          dv.labels = c("Dependent = Whether Borrower Defaulted within 12 months"),
          string.stat = 't-stat') 

## 2.6
logit1 <- glm(default01 ~ hinc + debt_ratio + late_payment + emp_years + loan + loan_purpose, data = df_cr_01, family = "binomial")

View(df_cr_01)
summary(logit1)
tab_model(logit1,
          show.r2 = FALSE,
          show.aic = TRUE,
          show.loglik = TRUE,
          show.ci = 0.95, 
          show.se = TRUE, 
          show.stat = TRUE,
          transform = NULL, # to show estimates not odds ratios
          pred.labels = c("(Intercept)", 
                          "Household income ($10,000)", 
                          "Monthly debt payments divided by monthly income",
                          ">= 1 late payment",
                          "Yrs with current employer",
                          "Loan amount ($10,000)",
                          "Loan Purpose (Debt Consolidation)",
                          "Loan Purpose (Home Improvement)"), 
          dv.labels = c("Dependent = Whether Borrower Defaulted within 12 months"),
          string.stat = 'z-value') 

## 2.7
# Predict probabilities

borrower1 = data.frame(hinc = 2.5, debt_ratio = 0.6, late_payment = 1, emp_years = 1, loan = 3.5, loan_purpose = "DebtConsolidation")

# linear regression
lin_borrower <- predict(ols1, newdata = borrower1)
lin_borrower

# binary regression
borrower1_logodds <- predict(logit1, newdata = borrower1)
#borrower1_logodds

borrower1_odds <- exp(borrower1_logodds)
#borrower1_odds

borrower1_prob <- borrower1_odds / (1 + borrower1_odds)
borrower1_prob
