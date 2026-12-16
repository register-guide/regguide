# Healthcare costs
# From https://registerguide.org/healthcare-costs.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# From the registers to a cost per person -------------------------------------

library(fastreg) # read_register()
library(dplyr)
library(readr)   # read_csv()

# The analysis dataset from Join extracts: one row per cohort row (pnr + index_date
# can repeat), with death_date and emigration_date (NA = alive, did not emigrate)
cohort <- readRDS("path/to/analysis.rds")

HORIZON_YEARS <- 5                       # the horizon of your estimand (Analysing costs)
study_end     <- as.Date("2022-12-31")   # the same study_end as on Join extracts
COUNT_INDEX_COURSE <- TRUE               # FALSE: leave out the course under way at index

# crossover_date from Comparison cohort: the day a comparison person became
# exposed (NA for everyone else). No crossover_date (no comparison group)? Leave
# out this join and crossover_date in pmin() below
cohort <- cohort %>%
  left_join(readRDS("path/to/full_cohort.rds") %>% distinct(pnr, index_date, crossover_date),
            by = c("pnr", "index_date"))

# The end of the cost window. Not censor_date, which also stops at the outcome
cohort <- cohort %>%
  mutate(cost_end = pmin(index_date + round(365.25 * HORIZON_YEARS), # end of the horizon
                         death_date, emigration_date, crossover_date, study_end, na.rm = TRUE))

# price_index: one row per year with the columns year and index, taken from
# StatBank PRIS8 or the Danish Regions' health price index (see Analysing costs)
price_index <- read_csv("path/to/price_index.csv")
PRICE_YEAR  <- 2024                                  # the price year you report in
base_index  <- price_index$index[price_index$year == PRICE_YEAR]
DISCOUNT_RATE <- 0.035                               # the rate you chose on Analysing costs (Discounting)

courses <- read_register("drg_sghforlob") %>%
  # year is the tariff year (the year in the file name). Keep each activity year
  # from the file with the same tariff year; 2019 and 2020 come from the 2021 file
  filter(year == aktivitetsaar | (aktivitetsaar %in% c(2019, 2020) & year == 2021)) %>%
  semi_join(cohort %>% select(pnr), by = "pnr", copy = TRUE) %>%
  select(pnr, tariff_year = year, course_id = id, course_start = indtidspunkt_drgsghf,
         course_end = udtidspunkt_drgsghf, cost = totalpris_drgsghf) %>%
  collect() %>%
  mutate(course_start = as.Date(course_start),      # datetime -> date, now in R
         course_end   = as.Date(course_end))

# Costs are counted relative to each index date, so the key is pnr + index_date:
# a pnr in the cohort twice gets each cost window summed on its own.
courses_kept <- courses %>%
  # distinct(): a pnr + index_date that repeats across matched sets must count its courses once
  inner_join(cohort %>% distinct(pnr, index_date, cost_end), by = "pnr",
             relationship = "many-to-many") %>%      # every course meets every index date of that pnr
  filter(course_end > index_date, course_end <= cost_end) %>%   # ended in the cost window
  filter(COUNT_INDEX_COURSE | course_start > index_date)        # see the text above

hospital_cost <- courses_kept %>%
  left_join(price_index, by = c("tariff_year" = "year")) %>%
  mutate(cost = cost * base_index / index,          # from tariff-year prices to PRICE_YEAR prices
         year_since_index = floor(as.numeric(course_end - index_date) / 365.25), # 0 in the first year
         cost = cost / (1 + DISCOUNT_RATE)^year_since_index) %>%  # discounted to the index date
  group_by(pnr, index_date) %>%
  summarise(hospital_cost = sum(cost), .groups = "drop")

# A person with no course in the cost window has a cost of 0, not a missing value
cohort <- cohort %>%
  left_join(hospital_cost, by = c("pnr", "index_date")) %>%
  mutate(hospital_cost = coalesce(hospital_cost, 0))

# cost: the sum of every source you add (here hospital care only).
# cost_years: the length of the cost window in years, the time Analysing costs
# needs. followup_years stays the follow-up for the outcome; censor_date and
# time_days belong to that follow-up too and are dropped, so they cannot be
# mistaken for the cost window
cohort %>%
  mutate(cost = hospital_cost,
         cost_years = as.numeric(cost_end - index_date) / 365.25) %>%
  select(-censor_date, -time_days) %>%
  saveRDS("path/to/cost_analysis.rds")   # read by Analysing costs

# Needs DST's machines (paths on E:)
# DRG_SGHFORLOB has no specialty column, so look it up on the courses'
# contacts in DRG_KONTAKTER, within the same yearly file (year)
read_register("drg_kontakter") %>%
  select(year, drgsghforlob_id, speciale) %>%
  semi_join(courses_kept %>% distinct(year = tariff_year, drgsghforlob_id = course_id),
            by = c("year", "drgsghforlob_id"), copy = TRUE) %>%
  count(speciale) %>%
  arrange(desc(n)) %>%
  collect()

# Before 2019: LPR2 DRG costs, their dates and the link to LPR ----------------

# Needs DST's machines (paths on E:)
library(fastreg) # read_register()
library(dplyr)

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
lpr_keys <- read_register("lpr_adm") %>%
  distinct(pnr, recnum) %>%
  mutate(found = TRUE)

read_register("drgsoma_hel") %>%
  select(pnr, recnum, v_aar) %>%
  left_join(lpr_keys, by = c("pnr", "recnum")) %>%
  group_by(v_aar) %>%
  summarise(rows = n(), share_found = mean(!is.na(found))) %>%
  arrange(v_aar) %>%
  collect()

