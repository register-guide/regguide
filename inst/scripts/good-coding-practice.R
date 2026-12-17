# Good coding practice
# From https://registerguide.org/good-coding-practice.html, guide version 2026-12-17 (a8ab37f2)
# Separate examples from the page: not meant to run top to bottom.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# 1. Structure your scripts logically -----------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# # Project:   Bariatric surgery and hip fracture (example study, illustration only)
# # Author:    Your Name
# # Date:      2026-06-05
# # Purpose:   Main analysis - Cox model for hip fracture
#
# # 1. Load packages -------------------------------------------------------------
# library(dplyr)
# library(survival)
# library(gtsummary) # tbl_summary() for Table 1
#
# # 2. Point fastreg at the registers --------------------------------------------
# # Once per script, right after the library() calls - not before each read.
# # Only in scripts that read registers: this one only reads an .rds file and
# # could leave it out. See Set up register reading.
# library(fastreg)
# options(
#   fastreg.project_workdata_dir = "E:/workdata/[projectnumber]/[your-parquet-folder]/",
#   fastreg.project_rawdata_dir = "E:/rawdata/[projectnumber]/"
# )
#
# # 3. Import data ---------------------------------------------------------------
# analysis_data <- readRDS("path/to/analysis.rds")
#
# # 4. The actual work -----------------------------------------------------------
# # ... varies from script to script - here e.g.: Table 1, Cox model, sensitivity analyses ...
#
# # 5. Save output ---------------------------------------------------------------
# saveRDS(cox_model, "datasets/cox_model.rds") # stays on DST: a model object holds data, so not in output/
# cox_table <- broom::tidy(cox_model, exponentiate = TRUE, conf.int = TRUE) # HR with 95% CI, one row per term
# write.csv(cox_table, "output/cox_hr.csv", row.names = FALSE) # the table is what you export (see Export)

# 2. Run scripts top to bottom - never across ---------------------------------

# End of 03_extract_covariates.R - save the result
saveRDS(covariates, "path/to/covariates.rds")

# Start of 04_data_management.R - load it again
covariates <- readRDS("path/to/covariates.rds")

# 3. Use meaningful object names ----------------------------------------------

# Good - the name speaks for itself
participant_data <- read_csv("data.csv")
bmi_model <- lm(bmi ~ age, data = participant_data)

# 4. Use snake_case consistently ----------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# # Good - snake_case
# body_mass_index
# age_at_index
# hip_fracture_date

# 5. Headings and comments make the code readable -----------------------------

# Better - the comment explains the decision
# BMI used as an adjustment variable in the primary models
data$bmi <- data$weight / data$height^2

# Find your way around a long script ------------------------------------------

# Load data ----             # appears as "Load data"
# 3. Derive comorbidity ==== # appears as "3. Derive comorbidity"
#### Load data ####          # also works: any number of # to start
# Load data ---              # nothing: only three dashes

# 6. Avoid hard-coded "magic numbers" -----------------------------------------

# Better - the cutoff has a name and is defined in one place
adult_age_cutoff <- 18

data <- data %>%
  filter(age >= adult_age_cutoff)

# 7. Keep lines reasonably short ----------------------------------------------

# Better - one argument per line, one covariate per line
model <- glm(
  outcome ~ age +
    sex +
    bmi +
    smoking +
    education +
    income +
    physical_activity +
    energy_intake +
    alcohol,
  data = data,
  family = binomial()
)

# 8. Write functions for repeated tasks ---------------------------------------

# Better - write the function once
create_table1 <- function(data, exposure) {
  gtsummary::tbl_summary(
    data,
    by = all_of(exposure), # exposure is a column name as text, e.g. "operated"
    include = all_of(baseline_vars)
  )
}

table1_a <- create_table1(data_a, "operated")
table1_b <- create_table1(data_b, "operated")

# How to write your own function ----------------------------------------------

name <- function(argument1, argument2) {
  # body: do something with the arguments
  result <- argument1 + argument2
  result # last line = what is returned
}

# Function: age in whole years at a given date
# time_length() counts calendar years, so the birthday itself is counted correctly
# (dividing days by 365.25 is off by one on many birthdays). The same formula as
# age_at_index on Build your study population, rounded down to whole years.
compute_age <- function(birth_date, index_date) {
  floor(lubridate::time_length(lubridate::interval(birth_date, index_date), "years"))
}

# Use it
compute_age(as.Date("1950-03-01"), as.Date("2020-01-01")) # 69
compute_age(as.Date("1953-03-01"), as.Date("2023-03-01")) # 70: the 70th birthday

# 00_functions.R ---------------------------------------------------------------
# Shared helper functions and constants for the hip fracture project.
# Sourced by the numbered scripts that follow it.
# This file must contain only definitions and lazy queries - nothing that loads data.

# Constants the functions depend on - they have to live here too, see below
# Hip fracture: S72.0-S72.2 in ICD-10 (International Classification of
# Diseases, 10th revision)
hip_fracture_codes <- c("S720", "S721", "S722")
n_controls_per_case <- 5L

get_prior_hip_fracture_pnrs <- function(pnr_vector, before_date) {
  # ... body ...
}

get_earliest_hip_fracture_dates <- function(pnr_vector) {
  # ... body ...
}

library(dplyr)
library(fastreg)

source("00_functions.R") # loads the shared helpers and constants

source("00_functions.R")

exists("get_earliest_hip_fracture_dates") # must be TRUE
hip_fracture_codes # must print "S720" "S721" "S722"

# 9. Fail early - check your data before the analysis -------------------------

# Stop immediately if an assumption is broken
stopifnot(
  all(data$age >= 0),
  all(data$age <= 120)
)

# Alternative with clearer error messages (the assertthat package)
assertthat::assert_that(
  nrow(data) > 0,
  msg = "data is empty - check your extract"
)

# 10. One object = one purpose ------------------------------------------------

# Better - each step has its own name
raw_data <- read_csv("data.csv")

clean_data <- raw_data %>%
  filter(age >= 18)

analysis_data <- clean_data %>%
  mutate(bmi = weight / height^2) %>%
  left_join(covariates, by = "pnr")

# 11. Mind your RAM in the shared environment ---------------------------------

library(data.table)

setDT(prescriptions) # make the tibble a data.table, in place (no copy)

# dplyr: prescriptions %>% group_by(pnr) %>%
#          summarise(n_prescriptions = n(), first_date = min(eksd))
per_person <- prescriptions[
  ,                                                  # rows: all of them
  .(n_prescriptions = .N, first_date = min(eksd)),   # .N = number of rows
  by = pnr
]

# dplyr: prescriptions <- prescriptions %>% mutate(purchase_year = year(eksd))
prescriptions[, purchase_year := year(eksd)] # note: no `<-`, the table itself changes

per_person <- tibble::as_tibble(per_person) # back to a tibble, if you prefer

# Seeing your memory use from inside R ----------------------------------------

gc() # "garbage collection" - it also reports memory use

# Every object in your session, biggest first
sizes <- sapply(ls(), function(x) object.size(get(x)))
sort(sizes, decreasing = TRUE)

# The same, in units you can read
for (n in names(sort(sizes, decreasing = TRUE))) {
  cat(sprintf("%-25s %s\n", n, format(object.size(get(n)), units = "auto")))
}

format(object.size(my_data), units = "auto") # e.g. "812.4 Mb"

