# Immigrants and descendants
# From https://registerguide.org/immigrants-and-descendants.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Count the groups in your cohort ---------------------------------------------

library(dplyr) # select, semi_join, distinct, collect, inner_join, mutate, filter, group_by, slice_min, ungroup, left_join, case_when, count
library(fastreg) # read_register

# BEF, lazily (column names in lower case, see Before this page)
bef <- read_register("bef")

# One row per pnr and index date: the snapshot nearest the index date, on or
# before it if there is one, otherwise the first in the year after it.
# Origin is measured at index, so the key is pnr + index_date
# (data-manipulation.qmd#join-key).
origin <- bef %>%
  select(pnr, referencetid, ie_type, opr_land) %>%
  # only the cohort's pnr, filtered in the database: BEF for the whole
  # population over many years is too large to collect
  semi_join(distinct(cohort, pnr), by = "pnr", copy = TRUE) %>%
  collect() %>%
  inner_join(
    distinct(cohort, pnr, index_date),
    by = "pnr",
    relationship = "many-to-many" # a pnr can have several snapshots AND several index dates
  ) %>%
  mutate(days_from_index = as.numeric(referencetid - index_date)) %>% # negative = before index
  filter(days_from_index <= 366) %>% # nothing later than a year after index
  group_by(pnr, index_date) %>%
  # keep the snapshots on or before index; if there are none, keep the ones
  # after it (all within the year)
  filter(days_from_index <= 0 | all(days_from_index > 0)) %>%
  slice_min(abs(days_from_index), n = 1, with_ties = FALSE) %>% # the nearest of those kept
  ungroup() %>%
  mutate(origin_after_index = days_from_index > 0) %>%
  select(pnr, index_date, ie_type, opr_land, origin_after_index)

n_rows <- nrow(cohort)
cohort <- cohort %>%
  left_join(origin, by = c("pnr", "index_date")) %>%
  mutate(
    origin_group = case_when(
      is.na(origin_after_index) ~ "Not in BEF", # no snapshot up to a year after index
      ie_type == 1 ~ "Danish origin",
      ie_type == 2 ~ "Immigrant",
      ie_type == 3 ~ "Descendant",
      TRUE ~ "Missing" # DST's own unknown code (9 or 0), or no value
    )
  )

stopifnot(nrow(cohort) == n_rows) # nobody lost or duplicated
count(cohort, origin_group)
count(cohort, origin_after_index) # TRUE = status taken after index; report how many

# One row per pnr and index date, for Join extracts and define follow-up
saveRDS(
  distinct(cohort, pnr, index_date, origin_group, origin_after_index, ie_type, opr_land),
  "path/to/extract_origin.rds"
)

# Add a country group ---------------------------------------------------------

library(dplyr) # rename_with, arrange, mutate, if_else, filter, transmute, left_join, anti_join, count
library(readr) # read_csv2, cols
library(tidyr) # fill

# DST's CSV is semicolon-separated; read every column as text so the codes stay as written
country_groups <- read_csv2("path/to/lande_psd_vestlige.csv",
                            col_types = cols(.default = "c")) %>%
  rename_with(tolower) %>%
  arrange(as.numeric(sekvens)) %>%                                # DST's order: a group, then its countries
  mutate(country_group = if_else(niveau == "1", titel, NA_character_)) %>%
  fill(country_group) %>%                                         # copy each group's name down to its countries
  filter(niveau == "2") %>%                                       # keep the country rows
  transmute(opr_land = as.numeric(kode), country_group)           # opr_land is a number in BEF

cohort <- cohort %>%
  left_join(country_groups, by = "opr_land")

# Codes in your data that the file does not have, for example retired ones
cohort %>%
  filter(!is.na(opr_land)) %>%
  anti_join(country_groups, by = "opr_land") %>%
  count(opr_land)

count(cohort, country_group)

