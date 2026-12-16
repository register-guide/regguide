# Prescriptions (LMDB)
# From https://registerguide.org/medication.html, guide version 2026-12-16 (6d70fd86)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Extract the dispensings for your cohort -------------------------------------

library(fastreg) # read_register()
library(dplyr)

cohort_pnrs <- unique(readRDS("path/to/full_cohort.rds")$pnr) # pnr from your cohort file

# Open LMDB once. The later examples on this page use `lmdb` from here.
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
lmdb <- read_register("lmdb") # not in fastreg's layout: read_parquet_dataset("path/to/lmdb/")

medication_rx <- lmdb %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>% # ONLY your cohort
  filter(substr(atc, 1, 5) == "A10BJ") %>% # GLP-1 analogues - filter BEFORE collect
  select(pnr, atc, eksd, vnr) %>%
  collect() # only HERE is data pulled into RAM - ALL dispensings, one row per fill

medication <- medication_rx %>%
  # A fixed order: with two fills on the first day, which atc and vnr are
  # kept would otherwise depend on the order the query returned.
  arrange(pnr, eksd, atc, vnr) %>%
  group_by(pnr) %>%
  slice(1) %>%
  ungroup() # first dispensing per person

saveRDS(medication_rx, "path/to/extract_medication_rx.rds") # keep all fills: the steps below need them

# Place the dispensings around the index date ---------------------------------

library(dplyr) # select, distinct, inner_join, filter, mutate, group_by, summarise, left_join

cohort <- readRDS("path/to/full_cohort.rds") %>%
  distinct(pnr, index_date) # one row per person and index date

# Every fill for every index date of the same person
rx_by_index <- cohort %>%
  inner_join(medication_rx, by = "pnr", relationship = "many-to-many")

# Covariate: any fill in the year before index. Strictly before (<): a fill on
# the index day is often the exposure itself (plan-your-study.qmd#baseline-before-index)
baseline_use <- rx_by_index %>%
  filter(eksd < index_date, eksd > index_date - 365) %>%
  distinct(pnr, index_date) %>%
  mutate(rx_baseline = TRUE)

# Outcome: the first fill after index
first_rx_after <- rx_by_index %>%
  filter(eksd > index_date) %>%
  group_by(pnr, index_date) %>% # one row per person AND index date
  summarise(first_rx_after = min(eksd), .groups = "drop")

# One row per cohort row: no fill means FALSE or NA, not a missing row
medication_by_index <- cohort %>%
  left_join(baseline_use, by = c("pnr", "index_date")) %>%
  left_join(first_rx_after, by = c("pnr", "index_date")) %>%
  mutate(rx_baseline = coalesce(rx_baseline, FALSE)) # no fill in the window = not a user

saveRDS(medication_by_index, "path/to/extract_medication.rds") # pnr + index_date, rx_baseline, first_rx_after

# Define users: at least N dispensings within a window ------------------------

library(dplyr) # group_by, mutate, lag, filter, summarise

# Does the person have `min_dispensings` fills inside `window_days`?
# lag() looks back to the (min_dispensings - 1)th previous fill for that person,
# so the gap between them is the span of the whole qualifying run.
flag_users <- function(data, min_dispensings = 2, window_days = 365) {
  data %>%
    arrange(pnr, eksd) %>%                       # lag() needs the rows in date order
    group_by(pnr) %>%
    mutate(
      lookback = lag(eksd, n = min_dispensings - 1),
      gap_days = as.numeric(eksd - lookback)
    ) %>%
    ungroup() %>%
    filter(!is.na(gap_days), gap_days <= window_days) %>%  # the run is short enough
    group_by(pnr) %>%
    summarise(onset_date = min(eksd), .groups = "drop")    # first date the rule is met
}

users <- flag_users(medication_rx, min_dispensings = 2, window_days = 365) # ALL fills, not the first-only table

# remotes::install_github("sara-schwartz/regmorbidity")
library(regmorbidity) # mb_extract_medication_batch(), mb_codelist()
library(DBI)          # dbConnect, dbExecute
library(duckdb)
library(dplyr)        # tbl

# A dbplyr lazy table on one plain DuckDB connection, as linked above.
# This function's window step is written for dbplyr.
# duckplyr::read_parquet_duckdb() gives a
# duckplyr table, and so does read_register() from fastreg 0.14.3 on
# (see "Which fastreg version you have" on Set up register reading). The plain connection
# works whichever fastreg version you have.
con <- dbConnect(duckdb())
dbExecute(con, "CREATE VIEW lmdb AS SELECT * FROM read_parquet(
  'path/to/lmdb/**/*.parquet',
  hive_partitioning = true)")
lmdb <- tbl(con, "lmdb")

# from is required. Omitting it is an error, not "start at the beginning".
# 1997-01-01 is what the package README recommends: children's prescriptions
# were recorded under the mother until 1996 (see the warning higher up on
# this page). Pass a later date if your own study starts later.
rx <- mb_extract_medication_batch(
  lmdb,
  codes = mb_codelist(),          # or conditions = c("diabetes", "pain")
  ids = cohort_pnrs,              # the same cohort as the recipe above
  code_col = "atc",               # the full code, not atc2 or atc4
  date_col = "eksd",
  from = as.Date("1997-01-01"),
  outdir = "path/to/medication-conditions"
)

# Which ATC column? -----------------------------------------------------------

library(dplyr) # filter, select, collect

# Ischaemic heart disease treatment, defined as organic nitrates (C01DA):
ihd <- lmdb %>%
  filter(grepl("^C01DA", atc)) %>% # the full definition, in one filter
  select(pnr, atc, eksd) %>%
  collect()

# Which way should you write the filter? --------------------------------------

library(dplyr) # filter, select, collect

# Four drug groups, all three characters long
my_codes <- c("A10", "C09", "N02", "M01")

lmdb %>%
  mutate(atc_start = substr(atc, 1, 3)) %>% # the first 3 characters, in a new column: LMDB's own atc3 is level 3
  semi_join(tibble(atc_start = my_codes), by = "atc_start", copy = TRUE) %>% # keep those on your list
  select(pnr, atc, eksd) %>%
  collect()

lmdb %>%
  filter(grepl("^N02|^A10BA|^C09AA", atc)) %>% # ^ means "starts with", | means "or"
  select(pnr, atc, eksd) %>%
  collect()

# What the level columns are for: grouping ------------------------------------

lmdb %>% # the register itself: atc2 was not selected into medication_rx
  count(atc2, sort = TRUE) %>% # dispensings per therapeutic subgroup
  collect()

library(dplyr) # select, collect

colnames(lmdb) # do you even have atc1-atc4? Not every delivery does
lmdb %>%
  select(atc, atc1, atc2, atc3, atc4) %>%
  head(20) %>%
  collect()

# Tell products apart when they share an ATC code: `vnr` and `indo` -----------

# 1. Build your own list of the varenumbers that belong to the product
#    (look them up in the medicine taxonomy - one product has several varenumbers):
ozempic_vnr <- c("xxxxxx", "yyyyyy") # placeholders - replace with your looked-up numbers

# 2. Keep only the dispensings whose vnr is on your list:
medication_rx %>%
  filter(atc == "A10BJ06") %>% # semaglutide (Ozempic AND Wegovy)
  filter(vnr %in% ozempic_vnr) # keep only rows with a vnr from your list

