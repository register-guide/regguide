# Laboratory results
# From https://registerguide.org/laboratory-results.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Extract lab results for your cohort -----------------------------------------

library(fastreg) # read_register()
library(dplyr)

cohort_pnrs <- unique(readRDS("path/to/full_cohort.rds")$pnr) # your cohort (Comparison cohort, Case-control or Build your study population)

# Your own list of codes: look them up, the guide gives none.
# NPU and DNK codes both sit in analysiscode. There is no column called npu.
npu_codes <- c("REPLACE_WITH_YOUR_CODE")

# Earlier projects: read_register("lab_dm_forsker") and rename(pnr = patient_cpr)
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
lab <- read_register("laboratorieproevesvar") %>% # not in fastreg's layout: read_parquet_dataset("path/to/laboratorieproevesvar/")
  rename(pnr = cprnummer, value = samplevalue) %>% # the same names as lab_dm_forsker from here on
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>% # ONLY your cohort
  semi_join(tibble(analysiscode = npu_codes), by = "analysiscode", copy = TRUE) %>% # your codes, BEFORE collect (not %in% on a text column: see Read a register)
  select(
    pnr, analysiscode, samplingdate, value, unit,
    any_of(c("operator", "laboratorium_idcode")) # kept where your project ordered them
  ) %>%
  collect() # only HERE is data pulled into RAM

saveRDS(lab, "path/to/extract_laboratory.rds")

# Synthetic data, on your own computer ----------------------------------------

# remotes::install_github("register-guide/fiktive")
options(fiktive.labterm_fetch_ifcc = TRUE) # or set FIKTIVE_LABTERM to a file you have

library(fiktive) # synthetic register data, local only
library(dplyr)

schema <- load_registers_schema()
pop <- generate_background_population(n = 60, seed = 1, schema = schema)
tables <- generate_registers(
  registers = c("laboratorieproevesvar"),
  population = pop,
  schema = schema,
  from = as.Date("2015-01-01"),
  to = as.Date("2020-12-31"),
  seed = 1
)

# Then the same steps as above on tables$laboratorieproevesvar instead of
# read_register().

# Results are text: convert `value` with care ---------------------------------

library(dplyr) # filter, count

lab %>% # the collected extract from above: suppressWarnings() does not run before collect()
  filter(is.na(suppressWarnings(as.numeric(value)))) %>% # everything as.numeric() would turn into NA
  count(analysiscode, value, sort = TRUE)

lab %>%
  count(analysiscode, operator) # rows with operator set are not exact values; skip if your extract has no operator

# The latest result before index ----------------------------------------------

library(dplyr) # distinct, inner_join, filter, group_by, arrange, slice, select
library(tidyr) # pivot_wider

window_days <- 365 # how far back a result counts: your choice, write it in your methods

lab <- readRDS("path/to/extract_laboratory.rds") # the extract saved above, one row per result
cohort <- readRDS("path/to/full_cohort.rds") %>%
  distinct(pnr, index_date) # one row per person and index date

lab_baseline <- cohort %>%
  inner_join(lab, by = "pnr", relationship = "many-to-many") %>% # every result for every index date of the same person
  filter(
    samplingdate < index_date,               # strictly before index
    samplingdate > index_date - window_days  # inside the window
  ) %>%
  group_by(pnr, index_date, analysiscode) %>% # the latest result per code, not the latest of all codes
  arrange(desc(samplingdate)) %>%             # newest first
  slice(1) %>%                                # keeps one row: with two results on the same day, which one is arbitrary
  ungroup() %>%
  select(pnr, index_date, analysiscode, value, unit, samplingdate, any_of("operator")) %>%
  # One row per person and index date, columns per code: value_<code>,
  # unit_<code>, samplingdate_<code>
  pivot_wider(
    names_from = analysiscode,
    values_from = c(value, unit, samplingdate, any_of("operator"))
  )

saveRDS(lab_baseline, "path/to/extract_laboratory_baseline.rds") # pnr + index_date, one set of columns per code

