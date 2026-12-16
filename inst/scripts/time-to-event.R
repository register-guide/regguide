# Time-to-event
# From https://registerguide.org/time-to-event.html, guide version 2026-12-16 (6d70fd86)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Starting point --------------------------------------------------------------

library(survival) # Surv(), survfit(), coxph(), cox.zph()
library(dplyr) # mutate()

df <- readRDS("path/to/analysis.rds") # analysis-ready dataset, one row per person (per person and index date if matched with replacement)

# Surv() combines time + status into one "survival object" used by all the models:
#   time_days = days from index to event OR censoring (whichever comes first)
#   outcome   = 1 if the event occurred, 0 if the person was censored
# We build the object here only to see what Surv() produces:
survival_obj <- Surv(time = df$time_days, event = df$outcome)
survival_obj # view the object: a "+" marks a censored person (e.g. 12+)

# Kaplan-Meier curves ---------------------------------------------------------

library(survminer) # ggsurvplot()

fit <- survfit(
  Surv(time_days, outcome) ~ exposure, # one curve per exposure group
  data = df
)

ggsurvplot(
  fit,
  data = df,
  pval = TRUE, # log-rank test p-value: are the curves different overall?
  conf.int = TRUE, # show confidence bands around the curves
  risk.table = TRUE, # table below the figure: number at risk over time
  xlab = "Days since index", # axis labels
  ylab = "Event-free proportion"
)

# Cox regression (hazard ratio) -----------------------------------------------

library(gtsummary) # tbl_regression()

# Without replacement (each person appears only once): an ordinary Cox model.
cox <- coxph(Surv(time_days, outcome) ~ exposure + age + sex, data = df)

cox %>% # pass the model on to a clean table
  tbl_regression(exponentiate = TRUE) # exponentiate = TRUE -> hazard ratios

# With replacement (same person several times): the only difference from the model above is cluster = pnr.
coxph(
  Surv(time_days, outcome) ~ exposure + age + sex,
  data = df,
  cluster = pnr
) %>% # <- the only change: cluster on person id
  tbl_regression(exponentiate = TRUE) # HR unchanged; the CIs now allow for the repeated person (usually wider)

coxph(Surv(time_days, outcome) ~ exposure + strata(match_id), data = df, cluster = pnr) %>% # cluster = pnr only if people repeat across sets
  tbl_regression(exponentiate = TRUE) # factors matched on exactly are constant within a set, so the strata already handle them

df <- df %>%
  mutate(
    age_at_exit = age + time_days / 365.25 # age = age at index, in years with decimals (from Join extracts and define follow-up)
  )
coxph(Surv(age, age_at_exit, outcome) ~ exposure + sex, data = df) # age is the time axis, so not a covariate

# Check the assumption: proportional hazards ----------------------------------

ph <- cox.zph(cox) # formal PH test per variable + global
print(ph) # small p-value = evidence against proportional hazards
plot(ph) # residual curve per variable; a sloping curve
#   indicates a non-proportional hazard

# If the assumption is violated -----------------------------------------------

library(survival) # survSplit(), coxph()
library(dplyr) # mutate()
library(gtsummary) # tbl_regression()

df_split <- survSplit(Surv(time_days, outcome) ~ ., data = df,
                      cut = 365, episode = "period") %>% # one row per person per period; your cut point, in days
  mutate(period = factor(period, labels = c("first year", "after first year")))

coxph(Surv(tstart, time_days, outcome) ~ exposure:period + age + sex, data = df_split) %>% # add cluster = pnr if matched with replacement
  tbl_regression(exponentiate = TRUE) # one hazard ratio for the exposure (0/1) per period

# 1. Set up the data ----------------------------------------------------------

library(tidycmprsk) # cuminc(), crr()

df <- df %>%
  mutate(
    status = factor(
      status_code, # your raw code, one value per person (e.g. 0/1/2)
      levels = c(0, 1, 2), # the order sets the meaning:
      labels = c(
        "censored", #   1st level = censored (MUST be first)
        "outcome", #   2nd level = your outcome (the one crr models)
        "death"
      ) #   3rd level = the competing risk
    )
  )

# 2. Describe the risk over time (CIF) ----------------------------------------

# Surv(time, status) with the factor status -> cumulative incidence for EACH event type:
cif <- cuminc(
  Surv(time_days, status) ~ exposure, # one curve per exposure group
  data = df
)
cif # the curves at default times, plus Gray's test: do the cumulative incidence curves differ between groups?

# Cumulative incidence at 1 and 5 years, for each event type and group
cif %>%
  tidy(times = c(365, 1826)) %>% # times in days, like time_days
  select(outcome, strata, time, estimate, conf.low, conf.high, n.risk, cum.event)

# 3. Regression: pick the model to match your question ------------------------

# Etiology - cause-specific Cox: status == "outcome" turns death (and censored) into "no event"
coxph(
  Surv(time_days, status == "outcome") ~ exposure + age + sex,
  data = df
) %>%
  tbl_regression(exponentiate = TRUE) # -> cause-specific hazard ratio

# Absolute risk - Fine-Gray: uses the factor status directly (outcome vs. competing)
crr(Surv(time_days, status) ~ exposure + age + sex, data = df) %>%
  tbl_regression(exponentiate = TRUE) # -> subdistribution hazard ratio

