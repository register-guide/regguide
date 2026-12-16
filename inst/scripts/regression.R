# Regression
# From https://registerguide.org/regression.html, guide version 2026-12-16 (6d70fd86)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
#   path/to/cc_analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Starting point --------------------------------------------------------------

library(dplyr) # %>% (pipe)
library(gtsummary) # tbl_regression() for clean output

df <- readRDS("path/to/analysis.rds") # analysis-ready dataset

# Logistic regression (binary outcome) ----------------------------------------

model <- glm(
  outcome ~ exposure + age + sex, # outcome explained by exposure + covariates
  data = df,
  family = binomial
) # family = binomial -> logistic regression

model %>% # pass the model on to a table
  tbl_regression(exponentiate = TRUE) # exponentiate = TRUE -> odds ratios (OR)

# Linear regression (continuous outcome) --------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# # bmi stands for any continuous outcome. The example dataset has none (it comes
# # from the page Join extracts and define follow-up), so use your own column.
# model_lm <- lm(bmi ~ exposure + age + sex, data = df) # linear model for a continuous outcome
#
# model_lm %>%
#   tbl_regression() # coefficients (no exponentiation)

# Matched case-control: conditional logistic regression -----------------------

library(dplyr)     # %>%
library(gtsummary) # tbl_regression()
library(survival)  # clogit()

# The file saved at the end of Case-control (Next step): case, match_id,
# exposure and covariates, joined on pnr + index_date
cc <- readRDS("path/to/cc_analysis.rds")

model_cc <- clogit(
  case ~ exposure + education_cat + strata(match_id), # strata() = the matched set
  data = cc
)

model_cc %>%
  tbl_regression(exponentiate = TRUE) # -> odds ratios

model_cc$nevent # cases left after rows with NA are dropped
sum(cc$case)    # number of cases in cc

# Interaction (effect modification) -------------------------------------------

# `*` expands to: exposure + sex + exposure:sex (the interaction term itself)
model <- glm(
  outcome ~ exposure * sex + age, # tests whether the exposure's effect depends on sex
  data = df,
  family = binomial
)

model %>%
  tbl_regression(exponentiate = TRUE) # OR for each term, including the interaction term

# Non-linear relationships (splines) ------------------------------------------

library(splines) # ns() = "natural spline" (a smooth curve)

model_spline <- glm(
  outcome ~ ns(age, df = 3) + exposure + sex, # age as a smooth curve instead of a straight line
  data = df,
  family = binomial
)

# The curve: predicted risk across age, for one group (unexposed women)
age_grid <- data.frame(
  age      = seq(min(df$age, na.rm = TRUE), max(df$age, na.rm = TRUE), length.out = 100),
  exposure = 0,       # unexposed
  sex      = "Female" # women
)
age_grid$risk <- predict(model_spline, newdata = age_grid, type = "response") # risk, not log-odds
plot(age_grid$age, age_grid$risk, type = "l", xlab = "Age at index", ylab = "Predicted risk")

# Robust (clustered) standard errors ------------------------------------------

library(sandwich)                        # vcovCL(): "sandwich" estimator of the variance
library(lmtest)                          # coeftest(): test the coefficients with a chosen variance

model <- glm(outcome ~ exposure + age + sex, data = df, family = binomial)

vc <- vcovCL(model, cluster = ~ pnr)     # covariance matrix clustered on person id

coeftest(model, vcov = vc)               # coefficients with clustered standard errors (log-odds scale)

exp(cbind(OR = coef(model), coefci(model, vcov. = vc))) # exp() turns log-odds into OR with 95% CI

