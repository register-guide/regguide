# Missing data
# From https://registerguide.org/missing-data.html, guide version 2026-12-16 (6d70fd86)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Inspect missingness ---------------------------------------------------------

library(naniar) # overview of missing data
library(dplyr) # mutate(), na_if(), slice_sample()

df <- readRDS("path/to/analysis.rds") # analysis-ready dataset

# "Missing" from the socioeconomic recipes back to NA, so naniar (and below:
# complete-case and mice) can see the gaps. Do the same for any other
# "unknown" code in your data.
df_na <- df %>%
  mutate(across(c(education_cat, income_cat), ~ na_if(.x, "Missing")))

miss_var_summary(df_na) # table: count and proportion missing per variable
gg_miss_var(df_na) # the same as a figure
set.seed(2026) # the same 10,000 rows every run (an .rds file keeps its row order)
vis_miss(slice_sample(df_na, n = 10000)) # a "map" of where values are missing, on a random 10,000 rows (vis_miss stops above 900,000 cells)

# Approach 1: complete-case ---------------------------------------------------

library(tidyr) # drop_na()

# Name the model variables: na.omit() would also drop rows with a structural NA
# in a column the model does not use (e.g. death_date = NA means "alive")
df_complete <- df_na %>%
  drop_na(outcome, exposure, age, sex, education_cat, income_cat) # rows complete on the model variables only

nrow(df_na) - nrow(df_complete) # people dropped: report this number

# Approach 2: multiple imputation (mice) --------------------------------------

library(mice) # md.pattern(), mice(), with(), pool()
library(dplyr) # select(), mutate(), na_if()

# Step 1: fill in the gaps (impute) --------------------------------------------
# mice() builds the imputation model and makes m complete datasets. By default it uses
# all columns in the data to predict each variable with gaps, so first keep only the
# model variables plus a few auxiliary variables that predict the gaps. pnr (the person
# number), dates and derived columns (followup_years next to censor_date) would only add
# noise and collinearity. For finer control, see mice's predictorMatrix argument and
# quickpred(). This is not your analysis model: it only fills in the gaps.
df_imp <- df %>%
  select(outcome, exposure, age, sex, education_cat, income_cat) %>%
  mutate(
    sex = factor(sex), # factor: mice picks the imputation method from the column type
    across(c(education_cat, income_cat),
           ~ factor(na_if(.x, "Missing"))) # "Missing" from the socioeconomic recipes back to NA, so mice imputes it
  )
md.pattern(df_imp) # which variables are missing together (patterns), not just how much
# m = number of imputed datasets. You choose it yourself. Rule of thumb: about as many
# as the percentage of rows with at least one gap (30% incomplete => m around 30;
# White, Royston & Wood 2011, see FIMD section 2.8). More m => more stable, but slower.
imp <- mice(df_imp, m = 20, seed = 123) # seed = fixed number => the same imputations every run
imp$loggedEvents # NULL = no variable was dropped from the imputation model
plot(imp) # convergence: one line per imputed dataset; they should mix, with no trend (see below)

# Step 2: run your analysis on each completed dataset --------------------------
# Here you choose the analysis model (your research question). The variables you imputed
# must be in this model, or imputing them changes nothing. with() runs the same glm()
# on each of the 20 datasets.
fit <- with(imp, glm(outcome ~ exposure + age + sex + education_cat + income_cat,
                     family = binomial))

# Step 3: combine the results into one -----------------------------------------
summary(pool(fit), exponentiate = TRUE, conf.int = TRUE) # combine the 20 estimates (Rubin's rules, see below), as odds ratios

mice::complete(imp, 1) # the first completed dataset (mice:: because tidyr also has a complete())

# With a Cox model ------------------------------------------------------------

library(mice) # nelsonaalen(), make.predictorMatrix(), mice(), pool()
library(dplyr) # select(), mutate(), na_if()
library(survival) # coxph(), Surv()

df$cumhaz <- nelsonaalen(df, time_days, outcome) # cumulative hazard at each person's follow-up time
df_imp <- df %>%
  # matched cohort: add match_id here and set pred[, "match_id"] <- 0 below, so
  # the matched set is in the data for strata(match_id) but predicts nothing
  select(outcome, cumhaz, time_days, exposure, age, sex, education_cat, income_cat) %>%
  mutate(
    sex = factor(sex), # factor: mice picks the imputation method from the column type
    across(c(education_cat, income_cat),
           ~ factor(na_if(.x, "Missing"))) # "Missing" back to NA, so mice imputes it
  )
pred <- make.predictorMatrix(df_imp) # who predicts whom in the imputation model
pred[, "time_days"] <- 0 # time_days is kept for the Cox model below, but not used to impute
imp <- mice(df_imp, m = 20, predictorMatrix = pred, seed = 123)
imp$loggedEvents # NULL = no variable was dropped from the imputation model

# The same model as your main analysis (Time to event), with the imputed
# covariates in it; add + strata(match_id) for a matched cohort
fit <- with(imp, coxph(Surv(time_days, outcome) ~ exposure + age + sex +
                         education_cat + income_cat))
pool(fit) %>% summary(conf.int = TRUE, exponentiate = TRUE) # pooled hazard ratios

