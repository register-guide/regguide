# DST pitfalls
# From https://registerguide.org/dst-pitfalls.html, guide version 2026-12-16 (6d70fd86)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# 2. RAM is shared - clean up after large extractions -------------------------

library(fastreg) # read_register(), read_parquet_dataset()
library(dplyr) # %>%, semi_join(), filter(), select(), collect(), tibble()

# Filter early - never collect() first
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
lmdb <- read_register("lmdb") # lazy connection - no RAM used yet (fastreg gets the path)
# Not in fastreg's layout: read_parquet_dataset("path/to/lmdb/")

result <- lmdb %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>% # only the cohort's pnr's
  filter(substr(atc, 1, 4) == "N06D") %>% # filter before collect
  select(pnr, atc, eksd) %>%
  collect() # only now is data moved to R

# Free large objects when you are done with them
rm(lmdb) # delete the lazy connection - it does not use much, but it is good practice
gc() # free the memory of removed objects

# 3. Column names must be in lower case ---------------------------------------

colnames(read_register("bef")) # colnames(), not names(): names() gives "src" "lazy_query" on fastreg 0.14.2 and older

bef <- read_register("bef") %>%
  rename_all(tolower) # only for files with upper-case names that you cannot rewrite

# 4. Date columns are not always in Date format -------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# # $ does not work on a lazy table, so pull one value into R and check its class
# lpr_a_kontakt %>% select(kont_starttidspunkt) %>% head(1) %>% collect() %>% pull() %>% class() # "POSIXct" "POSIXt" - datetime, not Date
# # Fix - AFTER collect(), when the data are in R (see the warning below):
# mutate(date = as.Date(kont_starttidspunkt))
#
# bef %>% select(foed_dag) %>% head(1) %>% collect() %>% pull() %>% class() # "Date" - can be used directly

# A piece of code shown on its own on the page, not meant to run by itself:
# # Right - make the cut-off a datetime first, then compare datetime with datetime
# cutoff <- as.POSIXct("2023-01-01", tz = "UTC")
# filter(kont_starttidspunkt >= cutoff)

# Which row applies on a date -------------------------------------------------

library(dplyr) # filter, semi_join, group_by, slice_max, collect

# One date for everyone: the status on 30 June 2020 -----------------------------
status_date <- as.Date("2020-06-30")

bef_status <- bef %>%                                         # bef = read_register("bef")
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  filter(referencetid <= !!status_date) %>%                   # snapshots on or before the date
  select(pnr, referencetid, kom) %>%                          # kom (municipality) as the example
  collect() %>%                                               # into R first: grouped slice_max() stops on arrow and on duckplyr tables (fastreg 0.14.3+)
  group_by(pnr) %>%
  slice_max(referencetid, n = 1, with_ties = FALSE) %>%       # the latest of them
  ungroup()

# Each person's own index date: the status at index -----------------------------
# The cohort's rows are collected first (only the cohort's pnr), then each row is
# matched to its own snapshots. pnr + index_date is the key, because the status
# belongs to the date (the link under this block explains the key).
bef_at_index <- bef %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  select(pnr, referencetid, kom) %>%
  collect() %>%
  inner_join(cohort %>% distinct(pnr, index_date), by = "pnr",
             relationship = "many-to-many") %>%               # every snapshot x every index date of that pnr
  filter(referencetid <= index_date) %>%
  group_by(pnr, index_date) %>%
  slice_max(referencetid, n = 1, with_ties = FALSE) %>%
  ungroup()

# 6. The "a" in `lpr_a_diagnose` does not mean A-type diagnoses ---------------

# A piece of code shown on its own on the page, not meant to run by itself:
# lpr_a_diagnose %>%
#   semi_join(tibble(diag_kode_type = c("A", "B")), by = "diag_kode_type", copy = TRUE) %>% # state the types you want; do not assume the table is A only
#   ...

# 7. Categorical codes are not consistent across registers --------------------

register_a %>% count(koen) %>% collect() # the actual values, NA included (works on a lazy table)
register_a %>% select(koen) %>% head(1) %>% collect() %>% pull() %>% class()
register_b %>% count(koen) %>% collect()
register_b %>% select(koen) %>% head(1) %>% collect() %>% pull() %>% class()

# 8. `!!` (bang-bang) forgotten in lazy evaluation ----------------------------

# Example: a year list against bef (the principle applies to any local R vector)
year <- c(2018, 2019, 2020) # local R vector - unluckily named like the column

# CORRECT - !! says: "use the local R vector"
bef %>% filter(year %in% !!year)

