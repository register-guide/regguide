# Comparison cohort
# From https://registerguide.org/comparison-cohort.html, guide version 2026-12-17 (a8ab37f2)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/exposed.rds
#   path/to/outcome_diagnoses.rds
#   path/to/exposure_events.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Step 1: prepare the exposed for matching -------------------------------------
library(dplyr)     # mutate, case_when, count, filter, distinct
library(lubridate) # year(); interval() and time_length() for age in Steps 3 and 4

source("00_population.R")  # persons, migrations, residence_spells(), eligible_on() (Build your study population, Step 1)

RATIO <- 5L        # comparison persons per exposed

exposed <- readRDS("path/to/exposed.rds") %>%   # the exposed after Step 4 on Build your study population
  mutate(
    birth_year = year(foed_dag),                          # matching variable
    sex        = case_when(koen == 1L ~ "Male",       # the sex code as readable text (matching variable);
                           koen == 2L ~ "Female")     # 9 (not stated) becomes NA
  )

# exposureMatch() stops on NA in a matching variable, and 9 means unknown, not
# female, so people with unknown sex are left out. Report how many.
exposed %>% count(sex)
exposed <- exposed %>% filter(!is.na(sex))

stopifnot(n_distinct(exposed$pnr) == nrow(exposed))  # STOPS with an error if NOT one row per person

# Extract eligibility dates for the WHOLE population ---------------------------
library(dplyr)

# 2.1 First outcome date for EVERYONE ------------------------------------------
# outcome_diagnoses.rds is from Build your study population, Step 3 (see the note above): outcome contacts for everyone in BEF.
# It holds only the outcome codes (OUTCOME_CODES there), so the codes are set in one place and need no filter here.
# -> all persons with the diagnosis, regardless of exposure.
diagnoses <- readRDS("path/to/outcome_diagnoses.rds")
outcome <- diagnoses %>%
  group_by(pnr) %>%
  arrange(date_contact) %>%
  slice(1) %>%                                       # earliest outcome contact per person
  ungroup() %>%
  select(pnr, first_outcome_date = date_contact)     # same idiom as in Extract from LPR (arrange + slice)

# 2.2 First exposure date for EVERYONE -----------------------------------------
# Same source you used to DEFINE exposure in Build your study population, but without restricting to the exposed -
# future-exposed people (crossover) also need a date.
# exposure_events.rds holds every exposure event from Build your study population, Step 2,
# BEFORE one row per person was taken and before prevalent cases were excluded.
exposure_raw <- readRDS("path/to/exposure_events.rds") %>% # every exposure event
  select(pnr, exposure_date = index_date)             # the event date, renamed to exposure_date

exp_dt <- exposure_raw %>%                            # one row per exposure event
  group_by(pnr) %>%
  arrange(exposure_date) %>%
  slice(1) %>%                                        # first exposure per person
  ungroup() %>%
  select(pnr, exposure_date)

# 2.3 Optional: save the dates. A new R session can readRDS() them instead of
# extracting again, but must still rerun Step 1 and the pool block before Step 3.
saveRDS(outcome, "path/to/outcome_dates.rds")     # first outcome per person
saveRDS(exp_dt,  "path/to/exposure_dates.rds")    # first exposure per person

# Build the comparison pool ------------------------------------------------------
library(dplyr)     # semi_join, collect, left_join
library(lubridate) # year()

# The sex and birth-year combinations among the exposed, plus one birth year on
# either side: Route B matches on age at index, and two people of the same age
# can be born in neighbouring years. Nobody outside these can be matched.
strata <- bind_rows(
  exposed %>% distinct(koen, birth_year),
  exposed %>% distinct(koen, birth_year = birth_year - 1),
  exposed %>% distinct(koen, birth_year = birth_year + 1)
) %>%
  distinct()

# persons is the lazy person table (a query not yet run, not data in memory) from Build your study population, Step 1
# (pnr, foed_dag, koen, death_date). Only people in the strata are fetched.
pool <- persons %>%
  mutate(birth_year = year(foed_dag)) %>%                          # computed in DuckDB
  semi_join(strata, by = c("koen", "birth_year"), copy = TRUE) %>% # sex and birth year of an exposed person (+-1 year)
  collect() %>%
  mutate(
    foed_dag   = as.Date(foed_dag),
    death_date = as.Date(death_date),
    sex        = case_when(koen == 1L ~ "Male", koen == 2L ~ "Female") # same coding as the exposed
  ) %>%
  left_join(outcome, by = "pnr") %>%           # first outcome;  NA = never outcome
  left_join(exp_dt,  by = "pnr")               # first exposure; NA = never exposed
# The pool includes the exposed themselves: before their own exposure they can be
# comparison persons for earlier index dates. Exposure-free status is decided ON
# index in Step 3, so nobody is removed for being exposed.

nrow(pool)   # people who could be matched

# Residence spells for everyone in the pool: one row per period of residence in
# Denmark, made by residence_spells() from Build your study population, Step 1.
# Both routes in Step 3 use them to check residence on each index date.
spells <- residence_spells(pool$pnr, persons, migrations)

# Step 3 (Route A), part 1: build the matching table ---------------------------
library(heaven)    # exposureMatch
library(lubridate) # add_with_rollback(), years()
STUDY_END <- as.Date("2022-12-31")   # we choose: last day of the study

# transmute() = like mutate(), but keeps ONLY the columns we name here (the rest are
# dropped) - so the table is clean for matching.
all_persons <- pool %>%
  inner_join(spells, by = "pnr", relationship = "one-to-many") %>%  # one row per residence spell
  left_join(exposed %>% select(pnr, index_date), by = "pnr") %>%   # NA for the never-exposed
  mutate(
    spell_id = paste(pnr, spell_start),            # one id per row (exposureMatch needs a unique id)
    # eligible_from: the day before the Step 4 criteria are met in this spell (see 3A.1)
    eligible_from = pmax(add_with_rollback(foed_dag,    years(18), roll_to_first = TRUE),    # 18th birthday (adapt)
                         add_with_rollback(spell_start, years(5),  roll_to_first = TRUE)) - 1,  # 5 years in this spell
    # case_flag: 1 on the exposed person's spell that contains the index date (see 3A.1)
    case_flag = as.integer(!is.na(index_date) & spell_start <= index_date &
                         (is.na(spell_end) | spell_end > index_date))
  ) %>%
  transmute(
    spell_id,                                      # row id for exposureMatch (one per spell)
    pnr,                                           # person id (kept)
    case_flag,                                     # 1 = case (exposed), 0 = potential control
    sex, birth_year,                               # matching variables (kept)
    case_index = if_else(case_flag == 1L, index_date, as.Date(NA)),  # the case's index date; NA for controls (see 3A.1)
    end_fu     = pmin(spell_end, death_date, exposure_date,
                      first_outcome_date, STUDY_END, na.rm = TRUE),  # last day as a control: the earliest of these (see 3A.1)
    eligible_from = if_else(case_flag == 1L,
                            pmin(eligible_from, index_date - 1),     # met in Step 4; strictly before index, as date.terms compare with <
                            eligible_from)
  ) %>%
  filter(case_flag == 1L | eligible_from < end_fu) %>%  # drop spells in which the person is never at risk
  mutate(sex = as.factor(sex), birth_year = as.factor(birth_year)) %>%  # 'terms' MUST be factor/character
  arrange(spell_id)   # a fixed row order: exposureMatch() draws by row position, and a DuckDB or Arrow query does not promise a row order

# Every exposed person must have exactly one case row (the spell that contains the index date)
stopifnot(sum(all_persons$case_flag) == nrow(exposed))

# Step 3 (Route A), part 2: the matching itself --------------------------------
matched <- exposureMatch(
  ptid         = "spell_id",             # argument 'ptid'  <- the row-id column (must be unique)
  event        = "case_flag",            # argument 'event' <- the column that is 1 for case, 0 for control
  terms        = c("sex", "birth_year"), # argument 'terms' <- columns to match exactly on
  data         = all_persons,            # argument 'data'  <- the dataset itself (not in quotes)
  n.controls   = RATIO,                  # argument 'n.controls' <- controls per case
  case.index   = "case_index",           # argument 'case.index'  <- the column with the case index date
  end.followup = "end_fu",               # argument 'end.followup' <- the column with end-of-follow-up
  date.terms   = "eligible_from",        # argument 'date.terms' <- control must have reached entry before the case's index
  seed         = 20260620                # argument 'seed' <- fixed number => reproducible result
)
# Output: data.table with 'case.id' identifying each matched set (1 case + its controls)
matchReport(matched)   # controls found per exposed, and how often each row (person-spell) was reused as a control

# Step 3 (Route A), part 3: reshape to the cohort columns ----------------------
cohort <- as_tibble(matched) %>%
  transmute(
    pnr,
    index_date = case_index,                 # the case's index date, also on its controls
    exposed    = as.integer(case_flag),      # 1 = exposed (the case), 0 = comparison person
    match_id   = case.id,                    # the matched set
    sex        = as.character(sex)           # back from factor to text
  ) %>%
  left_join(pool %>% select(pnr, foed_dag), by = "pnr") %>%          # birth date (for age)
  left_join(exp_dt, by = "pnr") %>%                                  # own first exposure date; NA = never exposed
  mutate(
    # censoring date if a comparison person is later exposed - the same rule as in Route B
    crossover_date = if_else(exposed == 0L & !is.na(exposure_date) & exposure_date > index_date,
                             exposure_date, as.Date(NA))
  ) %>%
  select(-exposure_date)                     # only needed to make crossover_date

# Step 3 (Route B): manual risk-set loop ---------------------------------------
set.seed(20260620)                                       # fixed seed + fixed row order => reproducible sampling
exp_sorted  <- exposed %>% arrange(index_date, pnr)      # earliest exposed first (chronological); pnr fixes the order on the same date
WITHOUT_REPLACEMENT <- FALSE                             # FALSE = with replacement (default, recommended); TRUE = each person used at most once
used        <- character(0)                              # already-used pnr (only consulted if WITHOUT_REPLACEMENT)
match_list  <- vector("list", nrow(exp_sorted))          # empty list to collect each matched set

for (i in seq_len(nrow(exp_sorted))) {                   # loop one exposed person at a time
  idx <- exp_sorted$index_date[i]                        # this exposed person's index date
  age <- floor(exp_sorted$age_at_index[i])               # integer age at index (from Build your study population)

  # Residence ON this index date, from the residence spells (Step 2). It has to be
  # looked up here inside the loop, not once for everyone, because the answer
  # depends on idx (a person can have left and come back).
  resident_idx <- spells %>%
    filter(spell_start <= idx, is.na(spell_end) | spell_end > idx) %>%  # in a residence spell on idx
    filter(time_length(interval(spell_start, idx), "years") >= 5) %>%  # 5 years continuous residence
    select(pnr)

  eligible <- pool %>%                                                 # find possible controls in the pool
    filter(sex == exp_sorted$sex[i]) %>%                               # same sex
    filter(floor(time_length(interval(foed_dag, idx), "years")) == age) %>%  # same integer age ON idx
    filter(is.na(death_date)         | death_date         >  idx) %>%  # alive on index
    filter(is.na(exposure_date)      | exposure_date      >  idx) %>%  # exposure-free ON index
    filter(is.na(first_outcome_date) | first_outcome_date >  idx) %>%  # outcome-free on index (an outcome ON index is prevalent, as for the exposed)
    semi_join(resident_idx, by = "pnr") %>%                            # resident on idx, 5 years continuous
    filter(!WITHOUT_REPLACEMENT | !pnr %in% used)                      # not already used (only without replacement)

  n <- min(RATIO, nrow(eligible))                        # draw up to RATIO (fewer if the pool is thin)
  if (n == 0L) next                                      # none eligible? skip to the next exposed

  chosen <- eligible %>%
    arrange(pnr) %>%                                     # a fixed order (one row per pnr in the pool): the seed fixes positions, not people
    slice_sample(n = n) %>%                              # draw n random controls
    mutate(
      match_id       = exp_sorted$pnr[i],                # bind the controls to this case (matched set)
      index_date     = idx,                              # controls are assigned the case's index date
      crossover_date = if_else(!is.na(exposure_date) & exposure_date > idx,
                               exposure_date, as.Date(NA))   # censoring date if the control is later exposed
    )
  match_list[[i]] <- chosen                              # store this matched set
  if (WITHOUT_REPLACEMENT) used <- c(used, chosen$pnr)   # mark the chosen as used (only without replacement)
}
comparison_group <- bind_rows(match_list)                # combine all matched sets into one table

pool <- pool %>% mutate(pool_key = paste(sex, birth_year))   # build a key string per stratum
pool_split <- split(pool, pool$pool_key)        # named list; one element (a sub-table) per stratum

# Inside the loop: pull only the candidate strata instead of the whole pool
cand_keys   <- paste(exp_sorted$sex[i], exp_sorted$birth_year[i] + c(-1L, 0L, 1L))  # same sex, birth year ±1
cand_frames <- pool_split[cand_keys]            # look up the relevant strata in the list
candidates  <- bind_rows(cand_frames[!sapply(cand_frames, is.null)]) %>%  # combine them (drop empty strata)
  distinct(pnr, .keep_all = TRUE)               # one row per person across the 3 birth cohorts
# then apply the SAME eligibility filters as above on 'candidates'

# Step 4 - Assemble, validate and save ----------------------------------------

cohort <- bind_rows(
  exposed %>% mutate(exposed = 1L, match_id = pnr), # exposed = 1: the exposed; match_id = own pnr (their matched set)
  comparison_group %>% mutate(exposed = 0L) # exposed = 0: the comparison group
)

# Age at index for EVERY row. The comparison rows come from the pool, which has
# no age column. The same calculation as eligible_on(), so the exposed keep the
# value they already had.
cohort <- cohort %>%
  mutate(age_at_index = time_length(interval(foed_dag, index_date), "years"))

stopifnot(!anyDuplicated(cohort$pnr[cohort$exposed == 1]))   # each exposed person has exactly one exposed row

# Bug check: same comparison person twice in the SAME matched set (should be 0 rows;
# it means duplicate rows per person in the pool)
cohort %>% filter(exposed == 0) %>% count(match_id, pnr) %>% filter(n > 1)

# Info (not an error): a person can appear in several matched sets (replacement) or
# both as a comparison person and later as exposed (crossover). Expected in a risk-set
# design, but requires clustered standard errors in the analysis (see Analysis).
cohort %>% count(pnr) %>% filter(n > 1) %>% nrow()
table(cohort$exposed) # group sizes

# Match rate: how many exposed got fewer than RATIO comparison persons?
n_per_exp <- cohort %>% filter(exposed == 0) %>% count(match_id) # comparison persons per matched set
sum(n_per_exp$n < RATIO) # exposed without full ratio
sum(!cohort$match_id[cohort$exposed == 1] %in% n_per_exp$match_id) # exposed without ANY comparison person

saveRDS(cohort, "path/to/full_cohort.rds")

# Next step: extract outcomes and covariates for both groups ------------------

cohort <- readRDS("path/to/full_cohort.rds")
cohort_pnrs <- unique(cohort$pnr) # vector with all pnr's - both exposed and comparison persons

