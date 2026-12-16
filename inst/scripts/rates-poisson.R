# Rates and rate ratios (Poisson)
# From https://registerguide.org/rates-poisson.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Starting point --------------------------------------------------------------

library(dplyr) # %>% (pipe)
library(gtsummary) # tbl_regression() for tidy output

df <- readRDS("path/to/analysis.rds") # analysis-ready dataset, one row per person (per person and index date if matched with replacement)

# Crude incidence rate (per 1000 person-years) --------------------------------

df %>%
  group_by(exposure) %>% # one line per exposure group
  summarise(
    events = sum(outcome), # number of outcomes in the group
    person_years = sum(followup_years) # total follow-up time (person-years)
  ) %>%
  rowwise() %>% # poisson.test() below runs once per group
  mutate(
    rate_per_1000 = events / person_years * 1000, # crude rate per 1000 person-years
    ci_low = poisson.test(events, person_years)$conf.int[1] * 1000, # exact 95% CI, lower limit
    ci_high = poisson.test(events, person_years)$conf.int[2] * 1000 # exact 95% CI, upper limit
  ) %>%
  ungroup()

# Poisson regression: rate ratio (IRR) ----------------------------------------

model <- glm(
  outcome ~ exposure +
    age +
    sex + # outcome (event count) explained by exposure + covariates
    offset(log(followup_years)), # offset = person-time: turns counts into a RATE (needs followup_years > 0, see Join extracts and define follow-up)
  data = df,
  family = poisson
) # family = poisson -> rate model

model %>% # send the model on to a table
  tbl_regression(exponentiate = TRUE) # exponentiate = TRUE -> rate ratios (IRR)

# Assumptions -----------------------------------------------------------------

# df_agg: your aggregated data, one row per group,
# outcome = number of events, followup_years = person-years
model_agg <- glm(outcome ~ exposure + age + sex + offset(log(followup_years)),
                 data = df_agg, family = poisson)
sum(residuals(model_agg, type = "pearson")^2) / df.residual(model_agg) # about 1 = fine; well above 1 = overdispersion

# Negative binomial: like Poisson, but with an extra parameter that allows overdispersion.
# MASS:: without library(MASS), whose select() would mask dplyr's select()
MASS::glm.nb(outcome ~ exposure + age + sex + offset(log(followup_years)),
             data = df_agg) %>%
  tbl_regression(exponentiate = TRUE)    # -> IRR with confidence intervals that account for overdispersion

# Rates that vary over time ---------------------------------------------------

library(survival) # survSplit()

# One row per person per 5-year band of attained age
df_split <- df %>%
  mutate(age_exit = age + followup_years) %>% # age at the end of follow-up
  survSplit(Surv(age, age_exit, outcome) ~ ., data = .,
            cut = seq(20, 75, by = 5)) %>% # band limits: cover your cohort's ages; the last band is open (75 = 75 and over)
  mutate(followup_years = age_exit - age, # person-years in this band; age is now the age at the band's start
         age_band = factor(5 * floor(age / 5))) # the band by its lower limit: 60 = 60-64

# Check: the split must not change the number of events or the person-years
c(sum(df$outcome), sum(df_split$outcome))
c(sum(df$followup_years), sum(df_split$followup_years))

# The same model as above, but the baseline rate may now differ between age bands
glm(outcome ~ exposure + sex + age_band + offset(log(followup_years)),
    data = df_split, family = poisson) %>%
  tbl_regression(exponentiate = TRUE)

