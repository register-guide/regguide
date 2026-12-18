# Outcomes: first hospital diagnosis after index
# From https://registerguide.org/outcomes.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Extract the first outcome event after index ---------------------------------

library(fastreg) # read_register(), used inside get_lpr_diagnoses()
library(dplyr) # %>%, select(), inner_join(), filter(), group_by(), arrange(), slice(), left_join()

cohort <- readRDS("path/to/full_cohort.rds") # your cohort (pnr + index_date), saved at the end of your design page
CODES <- c("S720", "S721", "S722") # hip fracture (example study): ICD-10 S72.0-S72.2 - change to your outcome
# get_lpr_diagnoses() keeps the diagnoses that start with D + one of these codes
# (DS720, DS721, DS722); 3-character codes such as "E11" work the same way.
# Index dates before 1994? LPR2 used ICD-8 until 1993: also pass those codes in
# icd8_codes (see Extract from LPR), or outcomes before 1994 are missed.

# Example: first hip fracture diagnosis after index (outcome)
# lpr_diag has no pnr - pnr and contact date live in lpr_adm (join key recnum).
# get_lpr_diagnoses() from Extract from LPR does that join for LPR2 and LPR3
# and keeps ONLY your cohort.
outcome <- get_lpr_diagnoses(unique(cohort$pnr), icd_codes = CODES) %>%
  inner_join(cohort %>% select(pnr, index_date), by = "pnr",
             relationship = "many-to-many") %>% # a pnr can have several diagnoses AND several index dates
  filter(date_contact > index_date) %>% # AFTER index only = outcome
  group_by(pnr, index_date) %>% # pnr + index_date: a person matched with replacement has several index dates
  arrange(date_contact) %>%
  slice(1) %>%
  ungroup() %>% # keep only first event per person and index date
  select(pnr, index_date, event_date = date_contact)

# One row per person and index date; event_date = NA for those with no event
result <- cohort %>%
  distinct(pnr, index_date) %>%
  left_join(outcome, by = c("pnr", "index_date"))

saveRDS(result, "path/to/extract_hip_fracture.rds") # read again in Join extracts and define follow-up

