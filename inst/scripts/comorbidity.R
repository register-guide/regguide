# Comorbidity
# From https://registerguide.org/comorbidity.html, guide version 2026-12-17 (a8ab37f2)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Extract diagnoses before index for your cohort ------------------------------

library(fastreg) # read_register(), used inside get_lpr_diagnoses()
library(dplyr) # %>%, inner_join(), filter(), summarise()
library(tidyr) # replace_na()

cohort <- readRDS("path/to/full_cohort.rds") # pnr + index_date
keys <- cohort %>% distinct(pnr, index_date) # one row per person and index date

# Your conditions' ICD-10 codes, without the D prefix (examples: use your own list)
codes <- c("I21", "I50", "J44")

# lpr_diag has no pnr - pnr and contact date live in lpr_adm (join key recnum).
# get_lpr_diagnoses() from Extract from LPR does that join and keeps ONLY your
# cohort and your codes. ICD-8 codes (LPR before 1994) need icd8_codes as well;
# their rows have icd3 = NA, so flag them on c_diag with your ICD-8 list.
diagnoses_before_index <- get_lpr_diagnoses(unique(cohort$pnr), icd_codes = codes) %>%
  inner_join(keys, by = "pnr",
             relationship = "many-to-many") %>% # a pnr can have several diagnoses AND several index dates
  filter(date_contact < index_date) # before index = baseline

# One 0/1 flag per condition: any() = at least one diagnosis in that person's window
comorbidity <- diagnoses_before_index %>%
  mutate(
    dx_mi            = icd3 %in% "I21", # %in%, not ==: icd3 = NA gives FALSE, not NA
    dx_heart_failure = icd3 %in% "I50",
    dx_copd          = icd3 %in% "J44"
  ) %>%
  group_by(pnr, index_date) %>%
  summarise(across(starts_with("dx_"), ~ as.integer(any(.))), .groups = "drop")

# Everyone in the cohort; no diagnosis in the window = 0, not missing
comorbidity <- keys %>%
  left_join(comorbidity, by = c("pnr", "index_date")) %>%
  mutate(across(starts_with("dx_"), ~ replace_na(., 0L)))

saveRDS(comorbidity, "path/to/extract_comorbidity.rds")

# Charlson Comorbidity Index from LPR -----------------------------------------

library(fastreg)  # read_register()
library(dplyr)
library(EpiForsk) # charlson_score()

cohort <- readRDS("path/to/full_cohort.rds") # your cohort: pnr + index_date

# Open the registers, as in get_lpr_diagnoses() on Extract from LPR
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
lpr_adm   <- read_register("lpr_adm")   # LPR2 somatic contacts
lpr_diag  <- read_register("lpr_diag")  # LPR2 somatic diagnoses
# Tables delivered from Sundhedsdatastyrelsen rather than DST can keep its
# names (v_cpr, k_recnum, v_recnum); any_of() renames them only if they are there
psyk_adm  <- read_register("t_psyk_adm") %>%
  rename(any_of(c(pnr = "v_cpr", recnum = "k_recnum")))            # LPR2 psychiatric contacts
psyk_diag <- read_register("t_psyk_diag") %>%
  rename(any_of(c(recnum = "v_recnum")))                             # LPR2 psychiatric diagnoses
lpr3_k    <- read_register("lpr_a_kontakt") %>%
  filter(lprindberetningssystem == "LPR3")   # read the warning linked above first
lpr3_d    <- read_register("lpr_a_diagnose") %>%
  filter(lprindberetningssystem == "LPR3")   # same filter as the contact table

# One row per (pnr, index_date), with each person's own 5-year lookback
# window already attached - this table is the size of your cohort, not the
# register. If your cohort has repeated pnr (e.g. matched with replacement),
# each occurrence gets its own row and its own window here. The window runs
# from window_start up to, but not including, window_end (the index date).
lookback_keys <- cohort %>%
  select(pnr, index_date) %>%
  mutate(window_start = index_date - 1825,   # 5 years = 1825 days
         window_end   = index_date)

# LPR3's contact time is a datetime, so its windows must be datetimes too
lookback_keys_dt <- lookback_keys %>%
  mutate(window_start = as.POSIXct(window_start, tz = "UTC"),
         window_end   = as.POSIXct(window_end, tz = "UTC"))

# The same steps for each source. contacts needs the columns pnr, key and
# date_contact, and diagnoses the columns key and c_diag.
window_dx <- function(contacts, diagnoses, keys) {
  contacts %>%
    # Coarse filter first (cheap): narrow to the union of every window in the
    # cohort, before the join - !! injects a single computed value, not a column
    filter(date_contact >= !!min(keys$window_start)) %>%
    # copy = TRUE: join in the database, not in R
    inner_join(keys, by = "pnr", copy = TRUE) %>%
    # Precise filter (correctness): each row against its OWN window, not the global one
    filter(date_contact >= window_start, date_contact < window_end) %>%
    inner_join(diagnoses, by = "key") %>%
    select(pnr, index_date, date_contact, c_diag) %>%
    collect()
}

# A/B/G: all codes of these types, no ICD filter. G (grundmorbus) was only used
# 1995-2003, so it matters only if your lookback reaches those years.
types <- c("A", "B", "G")

lookback <- bind_rows(
  # LPR2 somatic
  window_dx(
    lpr_adm  %>% select(pnr, key = recnum, date_contact = d_inddto),
    lpr_diag %>%
      semi_join(tibble(c_diagtype = types), by = "c_diagtype", copy = TRUE) %>% # not %in% on a text column: see Read a register
      select(key = recnum, c_diag),
    lookback_keys
  ),
  # LPR2 psychiatric
  window_dx(
    psyk_adm  %>% select(pnr, key = recnum, date_contact = d_inddto),
    psyk_diag %>%
      semi_join(tibble(c_diagtype = types), by = "c_diagtype", copy = TRUE) %>%
      select(key = recnum, c_diag),
    lookback_keys
  ),
  # LPR3, with datetime windows; diagnoses later disproved are left out
  window_dx(
    lpr3_k %>% select(pnr, key = dw_ek_kontakt, date_contact = kont_starttidspunkt),
    lpr3_d %>%
      semi_join(tibble(diag_kode_type = types), by = "diag_kode_type", copy = TRUE) %>%
      filter(is.na(senere_afkraeftet) | senere_afkraeftet != "Ja") %>%
      select(key = dw_ek_kontakt, c_diag = diag_kode),
    lookback_keys_dt
  ) %>%
    mutate(date_contact = as.Date(date_contact))   # datetime -> date, now in R
)

# charlson_score() groups by ONE id column, and the score belongs to a person AND
# an index date (the lookback window). So give each (pnr, index_date) its own id:
# with pnr alone, a pnr in the cohort twice would get the diagnoses from both
# windows pooled into one score.
keys <- cohort %>%
  distinct(pnr, index_date) %>%
  mutate(row_id = row_number())                   # one id per person and index date

charlson <- lookback %>%
  inner_join(keys, by = c("pnr", "index_date")) %>%
  charlson_score(Person_ID = row_id, diagnosis_variable = c_diag) %>%
  select(row_id, charlson = CCI_Christiensen) %>%
  inner_join(keys, by = "row_id") %>%             # back to pnr + index_date
  select(pnr, index_date, charlson)

# charlson_score() only returns people who had a diagnosis in the window.
# Everyone else has a Charlson score of 0, not a missing value.
cohort_charlson <- cohort %>%
  left_join(charlson, by = c("pnr", "index_date")) %>%
  mutate(charlson = coalesce(charlson, 0))

saveRDS(cohort_charlson %>% distinct(pnr, index_date, charlson),
        "path/to/extract_charlson.rds") # one row per person and index date

