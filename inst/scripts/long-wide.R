# Collapse and reshape: slice and pivot
# From https://registerguide.org/long-wide.html, guide version 2026-12-16 (6d70fd86)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# `group_by()` + `slice()` - one representative row ---------------------------

library(fastreg) # read_register
library(dplyr) # semi_join, select, collect, group_by, arrange, slice, ungroup

# BEF: keep only the newest snapshot per person
bef_one_per_person <- read_register("bef") %>%
  semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>% # only the cohort's pnr
  select(pnr, referencetid, kom) %>% # kom (municipality) as the example column
  collect() %>% # into R first: slice() does not run on a lazy register
  group_by(pnr) %>% # group: all rows with the same pnr are treated together
  arrange(desc(referencetid)) %>% # sorts the whole table, newest snapshot first (desc = descending); slice(1) below still works per person
  slice(1) %>% # take only the first row per group - i.e. the newest snapshot
  ungroup() # IMPORTANT: release grouping when done

# LPR / all_dx: find first diagnosis AFTER index per person (for outcome definition)
# A diagnosis on or before index is a prevalent case (excluded in Build your study population), not an outcome.
first_hip_fracture <- all_dx %>%
  # only hip fracture codes, ICD-10 (used in LPR from 1994): c_diag starts with D,
  # then S720, S721 or S722. Follow-up before 1994 also needs ICD-8 codes (see Extract from LPR).
  # Filter first: all_dx holds every A and B (action and secondary) diagnosis of the cohort.
  filter(grepl("^D(S720|S721|S722)", c_diag)) %>%
  inner_join(cohort %>% select(pnr, index_date), by = "pnr",
             relationship = "many-to-many") %>% # a pnr can have several diagnoses AND several index dates
  filter(date_contact > index_date) %>% # only diagnoses after index
  group_by(pnr, index_date) %>% # per person and index date: a person matched more than once has several index dates
  arrange(date_contact) %>% # oldest date first (ascending - no desc)
  slice(1) %>% # first diagnosis per person and index date
  ungroup() %>% # release grouping
  select(pnr, index_date, event_date = date_contact)
# → ready for join: cohort %>% left_join(first_hip_fracture, by = c("pnr", "index_date"))

# Long → wide with `pivot_wider()` --------------------------------------------

library(dplyr) # %>%, tibble
library(tidyr) # pivot_wider, pivot_longer

# The long table from the top of this page
df_long <- tibble(
  pnr       = c("001", "001", "002", "002", "003", "003"),
  timepoint = c("baseline", "6mo", "baseline", "6mo", "baseline", "6mo"),
  weight    = c(120, 95, 105, 88, 98, 80)
)

df_wide <- df_long %>%
  pivot_wider(
    names_from = "timepoint", # which column should become column names?
    values_from = "weight", # which column contains the values?
    names_prefix = "weight_" # baseline -> weight_baseline, 6mo -> weight_6mo
  )

# AKM: long -> wide (employment status per year) -------------------------------
library(dplyr)   # %>%
library(tidyr)   # pivot_wider

# AKM in long format - two years per person:
akm_long <- data.frame(
  pnr   = c("001", "001", "002", "002", "003", "003"),
  year   = c(2015, 2020, 2015, 2020, 2015, 2020),
  socio = c(110, 110, 210, 310, 330, 330)   # employment codes from AKM (socio13)
)

# Convert to wide - one column per year:
akm_wide <- akm_long %>%
  pivot_wider(
    names_from   = year,
    values_from  = socio,
    names_prefix = "socio_"   # gives columns: socio_2015, socio_2020
  )

# Result:
#   pnr   socio_2015  socio_2020
#   001          110         110
#   002          210         310
#   003          330         330

# Wide → long with `pivot_longer()` -------------------------------------------

df_long <- df_wide %>%
  pivot_longer(
    cols = c(weight_baseline, weight_6mo), # columns to "fold in"
    names_to = "timepoint", # name for the new timepoint column
    names_prefix = "weight_", # strip "weight_" so timepoint is baseline / 6mo again
    values_to = "weight" # name for the new value column
  )

