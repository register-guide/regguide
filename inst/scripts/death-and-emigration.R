# Death and emigration
# From https://registerguide.org/death-and-emigration.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Date of death (DOD) ---------------------------------------------------------

library(fastreg) # read_register()
library(dplyr) # %>%, semi_join(), select(), collect(), left_join()
library(tibble) # tibble()

# Date of death (DOD) for the cohort -------------------------------------------
cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort file, with pnr and index_date
  select(pnr, index_date)                        # all this page needs from it

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
death <- read_register("dod") %>% # not in fastreg's layout: read_parquet_dataset("E:/workdata/[projectnumber]/[your-parquet-folder]/dod/")
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%   # only the cohort's pnr's
  select(pnr, death_date = doddato) %>%   # rename doddato to death_date
  collect()                              # fetch into R

stopifnot(!anyDuplicated(death$pnr))   # one row per person, or the join onto the cohort adds rows

saveRDS(death, "path/to/extract_death.rds") # read again in Join extracts and define follow-up

# Emigration date (VNDS) ------------------------------------------------------

library(fastreg) # read_register()
library(dplyr) # %>%, semi_join(), filter(), left_join(), slice()
library(tibble) # tibble()

# Emigration date (VNDS) for the cohort ----------------------------------------
cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort file, with pnr and index_date
  select(pnr, index_date)                        # all this block needs from it

# All emigrations for the cohort's persons:
vnds <- read_register("vnds") %>%              # not in fastreg's layout: read_parquet_dataset("E:/workdata/[projectnumber]/[your-parquet-folder]/vnds/")
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%   # only the cohort's pnr's
  filter(indud_kode == "U") %>%                  # "U" = udvandring/emigration (VNDS holds both in- and out-migration)
  select(pnr, haend_dato) %>%                    # the person and the date of the exit
  collect()                                      # fetch into R

# The first exit after each index date:
emigration <- cohort %>%                         # the cohort has pnr + index_date
  distinct(pnr, index_date) %>%                  # one row per person and index date
  left_join(vnds, by = "pnr", relationship = "many-to-many") %>% # several index dates x several exits per person is expected here
  filter(haend_dato > index_date) %>%            # only exits AFTER index - those are the ones that censor
  group_by(pnr, index_date) %>%                  # per person AND index date: the answer depends on the index date
  arrange(haend_dato) %>%                        # oldest date first
  slice(1) %>%                                   # first exit after that index date
  ungroup() %>%                                  # release grouping
  select(pnr, index_date, emigration_date = haend_dato) # rename haend_dato to emigration_date

saveRDS(emigration, "path/to/extract_emigration.rds") # read again in Join extracts and define follow-up

# Emigrations from the registers that replaced VNDS -----------------------------
vnds <- migrations %>%                            # every migration event, built on Build your study population
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%   # only the cohort's pnr's
  filter(indud_kode == "U") %>%                   # emigrations only
  select(pnr, haend_dato) %>%                     # same two columns as vnds above
  collect()                                       # fetch into R
# Then run the code above from `emigration <- cohort %>%` unchanged.

# The underlying cause of death -----------------------------------------------

library(fastreg) # read_register()
library(dplyr)   # semi_join(), select(), collect(), bind_rows(), distinct()
library(tibble)  # tibble()

# Underlying cause of death for the cohort -----------------------------------
cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort file, with pnr and index_date
  select(pnr)                                    # all this block needs from it

# The same three steps for each register: keep the cohort, give the date and
# the cause the same names, fetch into R.
cause_1970 <- read_register("dodsaars") %>%      # 1970-2001
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%
  select(pnr, death_date = d_dodsdto, cause = c_dod1) %>%
  collect() %>%
  mutate(death_date = as.Date(death_date))   # a Date in all three, or bind_rows() stops

cause_2002 <- read_register("dodsaasg") %>%      # 2002-2022
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%
  select(pnr, death_date = d_dodsdato, cause = c_dodtilgrundl_acme) %>%
  collect() %>%
  mutate(death_date = as.Date(death_date))   # a Date in all three, or bind_rows() stops

cause_2022 <- read_register("dodsaarsager") %>%  # 2022 onwards
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%
  select(pnr, death_date = doedsdato, cause = doedsaarsag_tilgrundliggende) %>%
  collect() %>%
  mutate(death_date = as.Date(death_date))   # a Date in all three, or bind_rows() stops

causes <- bind_rows(
  "dodsaars"     = cause_1970,
  "dodsaasg"     = cause_2002,
  "dodsaarsager" = cause_2022,
  .id = "register"                               # which register each row came from
)

# A person in more than one register: the two last overlap in 2022. Look at
# them before you choose which row to keep.
causes %>% count(pnr) %>% filter(n > 1) %>% nrow()

# One row per person: the earliest death_date. On the same date in dodsaasg and
# dodsaarsager, the dodsaasg row is kept: it comes before dodsaarsager in
# bind_rows(), and arrange() keeps that order on a tie (tested on dplyr 1.2.0).
cause_of_death <- causes %>%
  arrange(pnr, death_date) %>%
  distinct(pnr, .keep_all = TRUE)

saveRDS(cause_of_death, "path/to/extract_cause_of_death.rds")

# A piece of code shown on its own on the page, not meant to run by itself:
# # your_codes: three-character codes without a D in front (I21, not DI21), plus
# # the ICD-8 codes if your study has deaths before 1994
# cohort <- cohort %>%
#   left_join(readRDS("path/to/extract_cause_of_death.rds") %>% select(pnr, cause),
#             by = "pnr") %>%                                   # NA = no cause registered
#   mutate(event_date = if_else(substr(cause, 1, 3) %in% your_codes,
#                               death_date, as.Date(NA)))       # only deaths from your causes are events

