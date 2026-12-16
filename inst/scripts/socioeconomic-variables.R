# Socioeconomic variables
# From https://registerguide.org/socioeconomic-variables.html, guide version 2026-12-16 (6d70fd86)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# The cohort: a row id and a baseline year ------------------------------------

library(dplyr) # mutate, left_join, group_by, summarise
library(lubridate) # year()

cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort: pnr + index_date
  mutate(
    row_id = row_number(), # one id per cohort row - stays unique even if a pnr repeats
    year_baseline = year(index_date) - 1 # the year before index, see the timing table above
  )

# Open the registers ----------------------------------------------------------

library(DBI) # dbConnect, dbExecute
library(duckdb) # the database engine every query below runs in

con <- dbConnect(duckdb())

# Optional, and worth it for the income recipe: cap DuckDB's RAM (its default
# is 80% of the machine) and give it a folder to spill to instead of running
# out of memory. Remove the # and set a folder in your own project.
# dbExecute(con, "SET memory_limit = '8GB'")
# dbExecute(con, "SET temp_directory = 'E:/workdata/[projectnumber]/duckdb_tmp'")

# The folder that holds one subfolder per register - edit to your project
parquet_dir <- "path/to/parquet-registers/"

# open_register("akm") makes a view of that register's parquet files and
# returns it as a lazy table: nothing is read until a query needs it.
#   **                = the register's folder and every subfolder
#   hive_partitioning = true reads the year from folder names like year=2015/
open_register <- function(name) {
  dbExecute(con, paste0(
    "CREATE OR REPLACE VIEW ", name, " AS SELECT * FROM read_parquet('",
    parquet_dir, name, "/**/*.parquet', hive_partitioning = true)"
  ))
  tbl(con, name) # column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
}

# Education - UDDA (`hfaudd`) -------------------------------------------------

# 1. Open the register
udda <- open_register("udda")

# 2. Fetch every education record up to the latest baseline year in the cohort
udda_data <- udda %>%
  semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>% # only the cohort; copy = TRUE sends the pnr list into DuckDB
  filter(year <= !!max(cohort$year_baseline)) %>%
  select(pnr, year, hfaudd) %>%
  collect()

# 3. Attach: for each cohort row, its own most recent record in or before its
#    baseline year
cohort_udda <- cohort %>%
  select(row_id, pnr, year_baseline) %>%
  left_join(udda_data, by = "pnr", relationship = "many-to-many") %>% # every row x every record of that pnr, on purpose
  filter(is.na(year) | year <= year_baseline) %>% # keep only records up to this row's baseline
  group_by(row_id) %>%
  slice_max(year, n = 1, with_ties = FALSE) %>% # this row's most recent record
  ungroup() %>%
  select(-pnr, -year_baseline) %>%
  # back onto the full cohort: a row whose records ALL fall after its baseline
  # was dropped by the filter above; it returns here with NA -> "Missing" in step 5
  right_join(cohort %>% select(row_id, pnr, year_baseline), by = "row_id")

stopifnot(nrow(cohort_udda) == nrow(cohort))

# Tab "DST's format (SEPLINE's source)" on the page
# Needs DST's machines (paths on E:)
# 4. The lookup, from DST's format
library(haven) # read_sas()
library(stringr) # str_pad()

# The folder behind the desktop shortcut named above. The path and file name
# below are examples, not checked on the server: list the folder and pick the
# newest completed-education (audd), main-area (hoved), level 1 -> 5 (l1l5),
# character (c_), code-only (_k) file.
fmt_dir <- "E:/Formater/SAS formater i Danmarks Statistik/SAS_datasaet/Disced/"
list.files(fmt_dir, pattern = "hoved", ignore.case = TRUE)

edu_format <- read_sas(paste0(fmt_dir, "c_audd2023_hoved_l1l5_k.sas7bdat")) # (example) EDIT to the newest file
names(edu_format) # expect START (the four-digit code) and one label column
label_col <- setdiff(names(edu_format), "START")[1] # the label column; check it against names() above

edu_lookup <- edu_format %>%
  select(hfaudd = START, main_area = all_of(label_col)) %>% # the code and its main area
  mutate(
    hfaudd = str_pad(trimws(as.character(hfaudd)), width = 4, pad = "0"), # "1" -> "0001"; trimws() drops padding
    main_area = as.numeric(main_area)
  )

# Alternative (tab "`heaven` (outside DST)" on the page): use it instead of the code above if it fits your project
# # 4. The lookup, from heaven (for testing outside DST)
# library(heaven) # for edu_code; installing heaven: packages-overview.qmd
# library(stringr) # str_pad()
# data(edu_code) # one row per education code
#
# edu_lookup <- edu_code %>%
#   as_tibble() %>% # edu_code is a data.table
#   transmute(
#     hfaudd = str_pad(as.character(hfaudd), width = 4, pad = "0"), # stored as a number: 1 -> "0001"
#     main_area = as.numeric(number) # number = the two-digit main area
#   )

# 5. Categorise per SEPLINE Table 3
birth <- open_register("bef") %>%
  semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>%
  filter(!is.na(foed_dag)) %>%
  group_by(pnr) %>%
  slice_max(year, n = 1, with_ties = FALSE) %>% # the latest record, so a corrected birth date wins
  ungroup() %>%
  select(pnr, foed_dag) %>%
  collect()

cohort_udda <- cohort_udda %>%
  mutate(hfaudd = str_pad(as.character(hfaudd), width = 4, pad = "0")) %>% # as in the lookup: 1 -> "0001"
  left_join(edu_lookup, by = "hfaudd") %>%
  left_join(birth, by = "pnr") %>%
  mutate(
    education_cat = case_when(
      year(foed_dag) <= 1920 ~ "Missing", # SEPLINE Table 3
      main_area %in% c(10, 15) ~ "Short",
      main_area %in% c(20, 30, 35) ~ "Medium",
      main_area %in% c(40, 50, 60, 70, 80) ~ "Long",
      TRUE ~ "Missing" # 90, no record, no match in the lookup, or a main area SEPLINE does not list
    )
  )

# 6. Check
cohort_udda %>%
  summarise(no_match = sum(!is.na(hfaudd) & is.na(main_area)), total = n())

cohort_udda %>% count(main_area, education_cat)

education_ses <- cohort_udda %>% select(row_id, education_cat)
stopifnot(nrow(education_ses) == nrow(cohort))

# Imputed education and `hf_kilde` --------------------------------------------

"hf_kilde" %in% colnames(udda) # TRUE: use the first tab. FALSE: the second

# Tab "You have `hf_kilde`" on the page
# 7. Fetch the source of every record, the same way as in step 2
udda_source <- udda %>%
  semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>%
  filter(year <= !!max(cohort$year_baseline)) %>%
  select(pnr, year, hf_kilde) %>%
  collect()

# 8. Set imputed records to Missing. Joining on pnr + year gives the source
#    of exactly the record that step 3 picked for each row.
education_ses <- cohort_udda %>%
  left_join(udda_source, by = c("pnr", "year")) %>%
  mutate(
    # 9, 10, 18: immigrants' education imputed by DST (SEPLINE Table 2 and 3)
    imputed = as.numeric(hf_kilde) %in% c(9, 10, 18),
    education_cat = if_else(imputed, "Missing", education_cat)
  ) %>%
  select(row_id, education_cat) # replaces education_ses from step 6

stopifnot(nrow(education_ses) == nrow(cohort))

# Alternative (tab "You do not have `hf_kilde`" on the page): use it instead of the code above if it fits your project
# Needs DST's machines (paths on E:)
# library(haven) # read_sas()
#
# # n_max = 0 reads the column names only, so the size of the file does not matter
# names(read_sas("<path to a raw UDDA file>.sas7bdat", n_max = 0))

# Alternative (tab "You do not have `hf_kilde`" on the page): use it instead of the code above if it fits your project
# # 7. Everyone in the cohort who is registered as an immigrant in BEF
# bef <- open_register("bef")
#
# immigrants <- bef %>%
#   semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>%
#   filter(as.numeric(ie_type) == 2) %>% # 2 = immigrant (DST's ie_type)
#   distinct(pnr) %>% # registered as an immigrant in any year: broad on purpose
#   collect()
#
# # 8. Sensitivity version: immigrants' education set to Missing. Keep
# #    education_ses from step 6 for the main analysis.
# education_ses_sensitivity <- cohort_udda %>%
#   mutate(education_cat = if_else(pnr %in% immigrants$pnr, "Missing", education_cat)) %>%
#   select(row_id, education_cat)
#
# stopifnot(nrow(education_ses_sensitivity) == nrow(cohort))

# Employment - AKM (`socio13`) ------------------------------------------------

# 1. Open the register
akm <- open_register("akm")

# 2. Fetch the status for the baseline years the cohort needs. unique() only
#    avoids asking for the same year twice; step 3 pairs each row with its
#    own year.
baseline_years <- unique(cohort$year_baseline)

akm_data <- akm %>%
  semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>% # only the cohort
  filter(year %in% !!baseline_years) %>%
  select(pnr, year, socio13) %>%
  collect()

# 3. Attach: each cohort row gets the status for its own baseline year
cohort_akm <- cohort %>%
  select(row_id, pnr, year_baseline) %>%
  left_join(akm_data, by = c("pnr", "year_baseline" = "year"))

stopifnot(nrow(cohort_akm) == nrow(cohort))

# 4. Categorise per SEPLINE Table 6
cohort_akm <- cohort_akm %>%
  mutate(
    occupation_cat = case_when(
      socio13 %in% c(110:114, 120, 131:135, 139, 310) ~ "A: Working",
      socio13 %in% c(210, 410) ~ "B: Temporarily unemployed",
      socio13 %in% c(220, 321, 330) ~ "C: Outside workforce",
      socio13 %in% c(322, 323) ~ "D: Retired",
      TRUE ~ "Missing/other" # 0, 420 (children under 15), no record, any other code
    ),
    occupation_sub = case_when(
      socio13 %in% c(110:114, 120) ~ "A1.1 Self-employed",
      socio13 %in% c(131, 132) ~ "A1.2 Manager or high-level employee",
      socio13 %in% c(133:135, 139) ~ "A1.3 Employee",
      socio13 == 310 ~ "A2 Student",
      socio13 %in% c(210, 410) ~ "B1 Unemployed (210) or other (410)",
      socio13 == 330 ~ "C1 Social security",
      socio13 == 220 ~ "C2 Leave",
      socio13 == 321 ~ "C3 Disability pension (incl. senior and early pension)",
      socio13 == 323 ~ "D1.1 Post-employment pension",
      socio13 == 322 ~ "D1.2 Age retirement pension",
      TRUE ~ "Missing/other"
    )
  )

# 5. Check
cohort_akm %>% count(occupation_cat)

employment_ses <- cohort_akm %>% select(row_id, occupation_cat, occupation_sub)
stopifnot(nrow(employment_ses) == nrow(cohort))

akm %>% count(year, version) %>% arrange(year) %>% collect()

akm_data %>% count(pnr, year) %>% filter(n > 1)

# Income - FAIK via BEF (`famaekvivadisp_13`) ---------------------------------

# 1. Open the registers
bef <- open_register("bef")
faik <- open_register("faik") %>%
  distinct(familie_id, year, famaekvivadisp_13) # one row per family per year

# More than one row per person per year: keep the December snapshot
n_repeats <- bef %>% count(pnr, year) %>% filter(n > 1) %>% count() %>% pull(n)
if (n_repeats > 0) {
  bef <- bef %>% filter(month(referencetid) == 12) # the December snapshot only
}

# 2. The years needed: each baseline year and the two years before it
income_years <- unique(c(cohort$year_baseline, cohort$year_baseline - 1, cohort$year_baseline - 2))

# 3. One row per cohort row and year in its window
cohort_income_years <- bind_rows(
  cohort %>% transmute(row_id, pnr, year = year_baseline),
  cohort %>% transmute(row_id, pnr, year = year_baseline - 1),
  cohort %>% transmute(row_id, pnr, year = year_baseline - 2)
)

# 4. Fetch the cohort's families and their income for those years
cohort_family_income <- bef %>%
  semi_join(tibble(pnr = unique(cohort$pnr)), by = "pnr", copy = TRUE) %>% # only the cohort
  filter(year %in% !!income_years) %>%
  select(pnr, year, familie_id, koen, foed_dag) %>% # koen + foed_dag for the sex x age strata in step 8
  left_join(faik %>% filter(year %in% !!income_years), by = c("familie_id", "year")) %>% # that family's income
  collect()

# 5. Each cohort row's 3-year mean
income_mean <- cohort_income_years %>%
  left_join(cohort_family_income, by = c("pnr", "year")) %>% # this row's family income in that year
  group_by(row_id) %>%
  summarise(
    n_years = sum(!is.na(famaekvivadisp_13)),
    mean_income = mean(famaekvivadisp_13, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(mean_income = if_else(n_years == 0L, NA_real_, mean_income)) # mean() of nothing is NaN, not NA

# At most 3 years per row. More means a join repeated rows: one of the
# registers is not one row per person or family per year in your delivery.
stopifnot(max(income_mean$n_years) <= 3)

# 6. Negative means: count them
income_mean %>% summarise(n_negative = sum(mean_income < 0, na.rm = TRUE), total = n())

# 7. Cutpoints from the whole population, computed inside DuckDB
population <- bef %>%
  filter(year %in% !!income_years) %>% # everyone, not just the cohort
  select(pnr, year, familie_id, koen, foed_dag) %>%
  left_join(faik %>% filter(year %in% !!income_years), by = c("familie_id", "year"))

ref_years <- tibble(ref_year = unique(cohort$year_baseline))

# Reduce(union_all, ...) does the stacking. Do not write union_all(a, b, c):
# union_all() takes two tables (checked with dbplyr 2.5.2: a third table
# goes to its `copy` argument and is silently left out).
cutpoints <- Reduce(union_all, list(
  population %>% mutate(ref_year = year),
  population %>% mutate(ref_year = year + 1L),
  population %>% mutate(ref_year = year + 2L)
)) %>%
  semi_join(ref_years, by = "ref_year", copy = TRUE) %>% # only the reference years the cohort uses
  group_by(ref_year, pnr, koen, foed_dag) %>%
  summarise(mean_income = mean(famaekvivadisp_13, na.rm = TRUE), .groups = "drop") %>% # each person's 3-year mean
  # year() runs inside DuckDB here: dbplyr turns it into SQL (EXTRACT(year ...)).
  mutate(age_group = floor((ref_year - year(foed_dag)) / 5) * 5) %>% # 5-year bands: 0, 5, 10, ...
  group_by(koen, age_group, ref_year) %>%
  summarise(
    q20 = quantile(mean_income, 0.2, na.rm = TRUE),
    q80 = quantile(mean_income, 0.8, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  collect() # only the cutpoints reach R

# 8. Classify against the population cutpoints
person_info <- cohort_family_income %>%
  filter(!is.na(foed_dag)) %>%
  distinct(pnr, .keep_all = TRUE) %>% # one row per person
  select(pnr, koen, foed_dag)

cohort_income <- cohort %>%
  select(row_id, pnr, year_baseline) %>%
  left_join(person_info, by = "pnr") %>%
  mutate(age_group = floor((year_baseline - year(foed_dag)) / 5) * 5) %>% # same rule as step 7
  left_join(income_mean, by = "row_id") %>%
  left_join(cutpoints, by = c("koen", "age_group", "year_baseline" = "ref_year")) %>%
  mutate(
    income_cat = case_when(
      is.na(mean_income) ~ "Missing", # no income in any of the three years
      is.na(q20) ~ "Missing", # no cutpoints for this sex x age band x year
      mean_income <= q20 ~ "Low", # quintile 1
      mean_income > q80 ~ "High", # quintile 5
      TRUE ~ "Medium" # quintiles 2-4
    )
  )

income_ses <- cohort_income %>% select(row_id, mean_income, income_cat)
stopifnot(nrow(income_ses) == nrow(cohort))

faik_raw <- open_register("faik") # before distinct()

# Check 1: every copy of a family-year carries the same income
faik_raw %>%
  group_by(familie_id, year) %>%
  summarise(n_values = n_distinct(famaekvivadisp_13), .groups = "drop") %>%
  filter(n_values > 1) %>%
  count() %>%
  collect()

# Check 2: after distinct(), one row per family-year is left
faik_raw %>%
  distinct(familie_id, year, famaekvivadisp_13) %>%
  count(familie_id, year) %>%
  filter(n > 1) %>%
  count() %>%
  collect()

# Assemble the socioeconomic variables onto the cohort ------------------------

cohort_ses <- cohort %>%
  left_join(education_ses, by = "row_id") %>% # from the education recipe
  left_join(employment_ses, by = "row_id") %>% # from the employment recipe
  left_join(income_ses, by = "row_id") # from the income recipe

stopifnot(nrow(cohort_ses) == nrow(cohort))

# The Missing categories are people, not errors. Look at how many there are
# in each, and whether they differ on your outcome (SEPLINE recommends it).
cohort_ses %>% count(education_cat)
cohort_ses %>% count(occupation_cat)
cohort_ses %>% count(income_cat)

# Save for the page Join extracts and define follow-up. pnr + index_date
# identify the cohort row there; row_id is only used inside this script.
saveRDS(
  cohort_ses %>% select(pnr, index_date, education_cat, occupation_cat, income_cat),
  "path/to/extract_ses.rds"
)

