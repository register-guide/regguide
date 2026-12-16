# Case-control
# From https://registerguide.org/case-control.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/outcome_diagnoses.rds
#   path/to/extract_medication_rx.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Step 0: the pool for case-control --------------------------------------------
library(dplyr)     # group_by, slice_min, semi_join, collect, case_when, count
library(lubridate) # year()

source("00_population.R")  # persons, migrations, residence_spells() (Build your study population, Step 1)
diagnoses <- readRDS("path/to/outcome_diagnoses.rds") # outcome contacts for everyone (Step 3 there)
# It holds only the outcome codes (OUTCOME_CODES there), so the codes are set in one place and need no filter here.

# First outcome date per person
first_outcome <- diagnoses %>%
  group_by(pnr) %>%
  slice_min(date_contact, n = 1, with_ties = FALSE) %>%   # earliest outcome contact per person
  ungroup() %>%
  select(pnr, first_outcome_date = date_contact)

# The sex and birth-year combinations among those with the outcome
strata <- persons %>%                                     # the lazy person table (pnr, foed_dag, koen, death_date)
  semi_join(first_outcome %>% select(pnr), by = "pnr", copy = TRUE) %>%
  mutate(birth_year = year(foed_dag)) %>%                 # computed in DuckDB
  distinct(koen, birth_year)

pool <- persons %>%
  mutate(birth_year = year(foed_dag)) %>%
  semi_join(strata, by = c("koen", "birth_year")) %>%     # both tables are lazy, so the join runs in DuckDB
  collect() %>%
  mutate(
    foed_dag   = as.Date(foed_dag),
    death_date = as.Date(death_date),
    sex        = case_when(koen == 1L ~ "Male",           # the sex code as readable text;
                           koen == 2L ~ "Female")         # 9 (not stated) becomes NA
  ) %>%
  left_join(first_outcome, by = "pnr")                    # NA = no outcome

# incidenceMatch() stops on NA in a matching variable, and 9 means unknown, not
# female, so people with unknown sex are left out. Report how many.
pool %>% count(sex)
pool <- pool %>% filter(!is.na(sex))

# Residence spells for everyone in the pool: one row per period of residence in
# Denmark, made by residence_spells() from Build your study population, Step 1
spells <- residence_spells(pool$pnr, persons, migrations)

# Step 1: build the dataset for matching ---------------------------------------
# 'pool' = one row per person (pnr, foed_dag, sex, birth_year, death_date,
#          first_outcome_date) and 'spells' = one row per residence spell, both
#          from Step 0. incidenceMatch() allows only one at-risk interval per row,
#          so a person who left and came back gets one row per spell.
STUDY_START <- as.Date("2000-01-01")              # we choose: first day a case can occur (years of diagnoses before it)
STUDY_END   <- as.Date("2022-12-31")              # we choose: last day of the study

all_persons <- pool %>%
  inner_join(spells, by = "pnr", relationship = "one-to-many") %>%
  transmute(                                       # keep ONLY the columns we name
    spell_id   = paste(pnr, spell_start),          # one id per row (incidenceMatch needs a unique id)
    pnr,
    # 1 = case: the outcome falls within the study period AND within this spell (resident
    # when it happened); 0 = potential control. An outcome before STUDY_START or after
    # STUDY_END is NOT a case.
    case       = if_else(!is.na(first_outcome_date) &
                           first_outcome_date >= STUDY_START & first_outcome_date <= STUDY_END &
                           spell_start <= first_outcome_date &
                           (is.na(spell_end) | spell_end > first_outcome_date), 1L, 0L),
    sex        = as.factor(sex),                   # matching variable MUST be factor/character
    birth_year = as.factor(birth_year),            # matching variable
    case_index = if_else(case == 1L, first_outcome_date, as.Date(NA)),  # the case index = outcome date (NA if not a case)
    # Entry = the date the person first meets the inclusion criteria within this spell:
    # here age >= 18 and 5 years continuous residence, in calendar years as
    # time_length() counts them on Build your study population - adapt - and
    # never before the study starts
    entry      = pmax(add_with_rollback(foed_dag,    years(18), roll_to_first = TRUE),   # 18th birthday
                      add_with_rollback(spell_start, years(5),  roll_to_first = TRUE),   # 5 years in this spell
                      STUDY_START),                                                       # study start
    entry_term = entry - 1,                        # for heaven's date.terms, which compare with a strict < (heaven 2026.11.24): counts a person from entry itself
    # end_fu = when this row leaves the risk set: the EARLIEST of the next migration event
    #          (end of the spell), death, own outcome (they become a case then) or study end.
    end_fu     = pmin(spell_end, death_date, first_outcome_date, STUDY_END, na.rm = TRUE)
  ) %>%
  filter(entry <= end_fu) %>%                      # at risk from entry itself, as entry_term says; outcome before entry -> neither case nor control
  arrange(spell_id)                                # a fixed row order: both routes draw by row position, and a DuckDB or Arrow query does not promise a row order

# Step 2 (Route A): sample with incidenceMatch() -------------------------------
library(heaven)   # incidenceMatch

# Argument (left of =) <- value we set (usually a column name in quotes)
matched <- incidenceMatch(
  ptid         = "spell_id",             # the row-id column (one row per person and residence spell)
  event        = "case",                 # the column that is 1 for case (outcome), 0 for potential control
  terms        = c("sex", "birth_year"), # matching variables (exact match; factor/character)
  data         = all_persons,            # the dataset from Step 1
  n.controls   = 5,                      # controls per case
  case.index   = "case_index",           # the case's index date (the outcome date)
  end.followup = "end_fu",               # when a person stops being eligible as a control
  date.terms   = "entry_term",           # a control must have entered by the case's index (entry - 1, as date.terms use <)
  seed         = 20260620                # reproducibility
)
# Output: data.table with 'case.id' identifying each matched set (1 case + its controls)
# dplyr functions work on it as it is; as_tibble(matched) turns it into a tibble

# Step 2 (Route B): sample with Epi::ccwc() ------------------------------------
library(Epi)   # ccwc - case-control within cohort

ccwc_in <- all_persons %>%
  mutate(
    exit = end_fu,                                # exit time = end of risk time (from Step 1); entry is already there
    fail = case                                   # 1 if the person is a case at exit (0: no outcome in this spell within the study period)
  )

set.seed(20260620) # ccwc() samples at random: with the seed and the sorted rows from Step 1, the same controls every run
ncc <- ccwc(
  entry    = entry, exit = exit, fail = fail,     # entry time, exit time, failure at exit
  controls = 5,                                   # controls per case
  match    = list(sex, birth_year),               # matching variables
  include  = list(pnr),                           # keep pnr in the output
  data     = ccwc_in
)
# Output: the matched-set id is called 'Set' here (not 'case.id') and the case
# indicator 'Fail' (1 = case, 0 = control).
# Where Route B differs from Route A (Epi 2.66 and heaven 2026.11.24):
# - cases in one stratum with the same date share one Set, with 5 controls per case in it
#   (ccwc() warns "there were tied failure times"); clogit() handles that
# - a person whose exit is the case's date can be its control here, not in Route A
# - a case with no eligible control is dropped here ("cases could not be
#   matched"); Route A keeps it as a set of one

# Step 3: one table with fixed names, saved ------------------------------------
library(dplyr)  # as_tibble, transmute, left_join
library(tibble) # as_tibble

# Route A: case_index holds the case's date on EVERY row of the matched set
cohort <- as_tibble(matched) %>%
  transmute(pnr, index_date = case_index, case, match_id = case.id)

# Route B: use these lines in place of the three above. ccwc() returns the time
# as a number of days (Epi 2.66), so it is turned back into a date.
# cohort <- as_tibble(ncc) %>%
#   transmute(pnr, index_date = as.Date(Time, origin = "1970-01-01"),
#             case = Fail, match_id = Set)

# Sex and date of birth, as in the cohort file from Comparison cohort
cohort <- cohort %>%
  left_join(pool %>% select(pnr, foed_dag, sex), by = "pnr")

saveRDS(cohort, "path/to/full_cohort.rds")

# Next step: extract exposure and covariates ----------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# library(dplyr) # distinct, left_join, group_by, summarise
#
# rx <- readRDS("path/to/extract_medication_rx.rds") # all fills: pnr, atc, eksd, vnr (Prescriptions)
# exposure <- readRDS("path/to/full_cohort.rds") %>%
#   distinct(pnr, index_date) %>%                    # one row per person and index date
#   left_join(rx, by = "pnr", relationship = "many-to-many") %>% # a pnr can have several index dates and several fills
#   group_by(pnr, index_date) %>%
#   summarise(exposure = as.integer(any(eksd >= index_date - 365 & eksd < index_date,
#                                       na.rm = TRUE)), # 1 = a fill in the 365 days before index - adapt
#             .groups = "drop")

# A piece of code shown on its own on the page, not meant to run by itself:
# cc <- cohort                            # the cohort with exposure and covariates joined on
# saveRDS(cc, "path/to/cc_analysis.rds")  # Regression reads it for conditional logistic regression

