# IP weighting (IPTW and IPCW)
# From https://registerguide.org/weighting-iptw.html, guide version 2026-12-16 (5566d6a4)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Step 1: estimate the weights ------------------------------------------------

library(WeightIt) # weightit(): computes the weights
library(cobalt) # bal.tab(), love.plot(): check balance

df <- readRDS("path/to/analysis.rds") # analysis-ready dataset from an unmatched cohort, one row per person and index date
df$calendar_year <- as.integer(format(df$index_date, "%Y")) # year of the index date

W <- weightit(
  exposure ~ age + sex + calendar_year + education_cat + income_cat, # treatment ~ confounders (NOT the outcome)
  data = df,
  method = "glm", # propensity score via logistic regression
  estimand = "ATE" # target: ATE, the average treatment effect in the whole population
)

# Step 2: check balance -------------------------------------------------------

# Standardised mean differences (SMD) before (Diff.Un) and after (Diff.Adj) weighting.
# binary = "std": standardise binary covariates too (cobalt's default is the raw
# difference in proportions, which makes a binary imbalance look smaller).
bal.tab(W, un = TRUE, binary = "std", thresholds = c(m = 0.1))
love.plot(W, binary = "std", thresholds = c(m = 0.1)) # same as a figure; rule of thumb: |SMD| < 0.1

summary(W) # weight range, most extreme weights, effective sample size
W_trunc <- trim(W, at = 0.99) # truncation: weights above the 99th percentile are set to that value
bal.tab(W_trunc, un = TRUE, binary = "std", thresholds = c(m = 0.1)) # balance again
# for the truncated analysis, use W_trunc instead of W in Step 3

# Step 3: weighted outcome model ----------------------------------------------

library(survival) # coxph(), Surv()
library(sandwich) # vcovHC(): robust variance
library(lmtest) # coefci(), coeftest()

df$w <- W$weights # add the weights as a column

# Weighted Cox: hazard ratio. Just the exposure: the weights have balanced the
# measured confounders. robust = TRUE gives robust (sandwich) standard errors.
cox_w <- coxph(Surv(followup_years, outcome) ~ exposure, data = df,
               weights = w, robust = TRUE)
summary(cox_w)$conf.int # HR with 95% CI

# Weighted Poisson: rate ratio. The offset makes it a model of events per person-year.
pois_w <- glm(outcome ~ exposure + offset(log(followup_years)), data = df,
              weights = w, family = poisson)
exp(coef(pois_w)) # IRR (incidence rate ratio)
exp(coefci(pois_w, vcov = vcovHC(pois_w, type = "HC0"))) # IRR 95% CI, robust

# Binary outcome with a fixed horizon: weighted logistic regression -----------

library(sandwich) # vcovHC(): robust variance
library(lmtest) # coeftest()

model <- glm(
  outcome ~ exposure, # just the exposure: the weights have balanced the measured confounders
  data = df,
  weights = w,
  family = binomial
)

coeftest(model, vcov = vcovHC(model, type = "HC0")) # robust (sandwich) standard errors, HC0 as above

# The same model, with standard errors that also account for the weights being
# estimated (M-estimation: a sandwich estimator that includes the propensity model)
library(WeightIt)
summary(glm_weightit(outcome ~ exposure, data = df, weightit = W, family = binomial))

