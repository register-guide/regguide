# Join extracts and define follow-up
# From https://registerguide.org/joins.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
#   path/to/extract_hip_fracture.rds
#   path/to/extract_death.rds
#   path/to/extract_emigration.rds
#   path/to/extract_ses.rds
#   path/to/extract_nmi.rds
#   path/to/extract_medication.rds
#   path/to/extract_comorbidity.rds
#   path/to/extract_charlson.rds
#   path/to/extract_laboratory_baseline.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Attach the outcome, date of death and emigration ----------------------------

library(dplyr) # %>%, select(), distinct(), left_join()

# Attach the outcome, date of death and emigration to the cohort ---------------
cohort <- readRDS("path/to/full_cohort.rds") %>%
  select(pnr, index_date, exposed, sex, foed_dag,
         any_of(c("match_id", "crossover_date"))) # any_of(): kept if the column exists
n_start <- nrow(cohort)   # to check below that no join adds or loses rows

# The outcome extract (Outcomes): pnr + index_date + event_date, the first event
# after index, one row per person and index date
hip_fracture <- readRDS("path/to/extract_hip_fracture.rds") %>%
  distinct(pnr, index_date, event_date)
death      <- readRDS("path/to/extract_death.rds")      # pnr + death_date
emigration <- readRDS("path/to/extract_emigration.rds") # pnr + index_date + emigration_date

# Join: all cohort members retained
cohort <- cohort %>%
  left_join(hip_fracture, by = c("pnr", "index_date")) %>% # NA = no event
  left_join(death, by = "pnr") %>%                         # NA = still alive
  left_join(emigration, by = c("pnr", "index_date"))       # NA = no exit after index
stopifnot(nrow(cohort) == n_start)   # a join that multiplied rows stops here

# Attach covariates measured at index -----------------------------------------

ses_data <- readRDS("path/to/extract_ses.rds") %>%    # education_cat, occupation_cat, income_cat
  distinct(pnr, index_date, .keep_all = TRUE)
nmi_data <- readRDS("path/to/extract_nmi.rds") %>%    # NMI score - see nmi.qmd
  distinct(pnr, index_date, .keep_all = TRUE)
medication_data <- readRDS("path/to/extract_medication.rds") %>% # rx_baseline (fill in the year before index), first_rx_after
  distinct(pnr, index_date, .keep_all = TRUE)
comorbidity_data <- readRDS("path/to/extract_comorbidity.rds") %>% # one 0/1 dx_ flag per condition
  distinct(pnr, index_date, .keep_all = TRUE)
charlson_data <- readRDS("path/to/extract_charlson.rds") %>%    # Charlson score
  distinct(pnr, index_date, .keep_all = TRUE)
lab_data <- readRDS("path/to/extract_laboratory_baseline.rds") %>% # latest result per code in the window before index
  distinct(pnr, index_date, .keep_all = TRUE)

cohort <- cohort %>%
  left_join(ses_data, by = c("pnr", "index_date")) %>%
  left_join(nmi_data, by = c("pnr", "index_date")) %>%
  left_join(medication_data, by = c("pnr", "index_date")) %>%
  left_join(comorbidity_data, by = c("pnr", "index_date")) %>%
  left_join(charlson_data, by = c("pnr", "index_date")) %>%
  left_join(lab_data, by = c("pnr", "index_date"))
stopifnot(nrow(cohort) == n_start)   # a join that multiplied rows stops here
sum(is.na(cohort$charlson))          # 0, or the extract was made from another cohort (see above)

# Validate your join ----------------------------------------------------------

# Check 1: did the row count increase? Duplicated keys in an extract (e.g.
# hip_fracture) give extra rows. The stopifnot() lines above stop if they do.
nrow(cohort) == n_start # should be TRUE

# Check 2: how many got a match?
sum(!is.na(cohort$event_date)) # number with outcome
sum(is.na(cohort$event_date)) # number without - expected censored?

# Check 3: who did NOT match? (diagnostic - not necessarily an error)
missing <- anti_join(cohort, hip_fracture, by = c("pnr", "index_date")) # cohort rows not found in hip_fracture
nrow(missing) # outcome extract: 0 if it keeps every cohort row (event_date = NA for no event), > 0 if it holds only the events; covariate extract: > 0 means investigate

# Check 4: did every join actually add the columns you expected?
names(cohort)

# Derived variables: create new columns ---------------------------------------

library(dplyr)     # mutate, if_else, case_when
library(lubridate) # time_length, interval

cohort <- cohort %>%
  mutate(
    # Age at index in exact calendar years: 18.0 on the 18th birthday (days / 365.25
    # can give 17.9986 that day). The same formula as on Build your study population.
    age = time_length(interval(foed_dag, index_date), "years"),

    # The same pattern for any formula, e.g. BMI if you have height (m) and weight (kg):
    # bmi = weight_kg / (height_m^2),

    # Categorise a continuous variable into groups
    age_group = case_when(
      age < 50 ~ "<50",
      age < 65 ~ "50-64",
      TRUE ~ "65+" # everything else (here: 65 and over)
    )
  )

# Calculate follow-up time, end of follow-up and event variable ----------------
study_end <- as.Date("2022-12-31") # your study end ("yyyy-mm-dd"); if you matched, STUDY_END from Comparison cohort

cohort <- cohort %>%
  mutate(
    # End of follow-up = the earliest of the event and every censoring reason
    censor_date = pmin(
      event_date,
      death_date,
      emigration_date,
      crossover_date, # comparison person becomes exposed (NA for everyone else).
                      # No crossover_date column (no comparison group)? Delete this
                      # line, or the block stops with "object 'crossover_date' not found"
      study_end,
      na.rm = TRUE
    ),

    # Follow-up time in days (Cox) and in years (rates, Poisson)
    time_days = as.numeric(censor_date - index_date),
    followup_years = time_days / 365.25,

    # Outcome variable: 1 = outcome on or before the end of follow-up, 0 = censored
    outcome = as.integer(!is.na(event_date) & event_date <= censor_date)
  ) %>%
  filter(time_days > 0) # drop zero/negative follow-up (see below)

# Death as the outcome --------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# cohort <- cohort %>% mutate(event_date = death_date) # the event is the death itself

# Competing risks: a status with three values ----------------------------------
cohort <- cohort %>%
  mutate(
    # status_code: which date "won" the pmin() above?
    status_code = case_when(
      !is.na(event_date) & event_date <= censor_date ~ 1, # outcome first (also on a tie with death)
      !is.na(death_date) & death_date <= censor_date ~ 2, # death first (competing risk)
      TRUE ~ 0 # otherwise censored (emigration, crossover or study end)
    )
  )

# Assemble the final analysis dataset -----------------------------------------

cohort_final <- cohort %>%
  select(
    pnr,
    index_date,
    exposure = exposed, # renamed: the analysis pages call it `exposure`
    censor_date,
    time_days,
    followup_years,
    outcome,
    any_of("status_code"), # only if you built the competing-risks status above
    death_date,      # kept for pages that need their own end date (Healthcare costs)
    emigration_date,
    age, # from Derived variables above
    sex,
    nmi, # nmi and the three _cat columns: from Attach covariates above
    occupation_cat,
    education_cat,
    income_cat,
    rx_baseline, # rx_baseline, the dx_ flags and charlson: from Attach covariates above
    starts_with("dx_"),
    charlson,
    starts_with("value_"), # latest laboratory result per code (Attach covariates above), text until you convert it
    any_of("match_id") # the matched set, if you matched (Time to event: strata(match_id))
  )

saveRDS(cohort_final, "path/to/analysis.rds") # save the final dataset
nrow(cohort_final)   # n_start minus the rows dropped for zero follow-up
names(cohort_final)  # every column the analysis needs, and nothing else

