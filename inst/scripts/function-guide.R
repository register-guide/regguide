# Functions: overview
# From https://registerguide.org/function-guide.html, guide version 2026-12-16 (5566d6a4)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# What is a function? ---------------------------------------------------------

library(dplyr)     # %>%, tibble(), filter(), select(), mutate(), joins, group_by()
library(tidyr)     # pivot_longer(), replace_na()
library(stringr)   # str_detect()
library(lubridate) # year(), ymd(), dmy(), time_length()
library(arrow)     # open_dataset(), schema(), write_parquet()
library(fastreg)   # read_register(), read_parquet_dataset()

# The pipe - `%>%` ------------------------------------------------------------

lpr_adm %>%
  semi_join(tibble(pnr = my_pnrs), by = "pnr", copy = TRUE) %>%
  select(pnr, recnum) %>% # recnum: the contact ID in LPR2
  collect()

# Without the pipe - from inside out, like Russian dolls:
collect(select(
  semi_join(lpr_adm, tibble(pnr = my_pnrs), by = "pnr", copy = TRUE),
  pnr,
  recnum
))

# With the pipe - from top to bottom, like a recipe:
lpr_adm %>%
  semi_join(tibble(pnr = my_pnrs), by = "pnr", copy = TRUE) %>%
  select(pnr, recnum) %>%
  collect()

# Pseudocode on the page, not runnable as it stands:
# # Works - %>% at the end of the line:
# bef <- bef %>%
#   filter(year == 2015) %>%
#   collect()

# `read_register("name")` <small>- `fastreg`</small> --------------------------

# Tab "fastreg (recommended)" on the page
library(fastreg)
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
bef <- read_register("bef") # by name - fastreg knows the path

# Alternative (tab "From a path (fastreg)" on the page): use it instead of the code above if it fits your project
# Needs DST's machines (paths on E:)
# library(fastreg)
# bef <- read_parquet_dataset(
#   "E:/workdata/[projectnumber]/[your-parquet-folder]/bef/"
# )

# Alternative (tab "Local synthetic data (fiktive)" on the page): use it instead of the code above if it fits your project
# library(arrow) # open_dataset()
# bef <- open_dataset("synth_data/bef/") # path to locally saved synthetic register

library(arrow) # open_dataset, to_duckdb
bef <- open_dataset("path/to/bef/") %>%
  to_duckdb() # hand the data over to DuckDB

# `collect()` -----------------------------------------------------------------

result <- large_register %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>% # only the cohort's pnr's
  select(pnr, d_inddto) %>% # only the two columns we use (d_inddto: admission date, the start of the contact)
  collect() # data is pulled into R's memory

# `readRDS("path/file.rds")` --------------------------------------------------

full_cohort <- readRDS("path/to/full_cohort.rds") # fetch saved dataset from disk

# `saveRDS(object, "path/file.rds")` ------------------------------------------

saveRDS(full_cohort, "path/to/full_cohort.rds") # save dataset to disk

# `rename_with(tolower)` ------------------------------------------------------

example <- tibble(PNR = "id1", KOEN = 1) %>% rename_with(tolower) # the columns become pnr, koen

# `rename(new_name = old_name)` -----------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# rename(surgery_date = index_date) # index_date is renamed to surgery_date

# `names(df)` -----------------------------------------------------------------

names(full_cohort) # prints all column names

# `arrow::schema(lazy_table)` <small>- `arrow`</small> ------------------------

library(arrow) # open_dataset, schema

lpr <- open_dataset("path/to/lpr_adm/")
arrow::schema(lpr) # column names + types, nothing read into memory

# `select(col1, col2, new = old, -remove)` ------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# select(pnr, recnum, date = d_inddto) # keeps three columns; d_inddto is renamed to date
# select(-year) # removes the column year; keeps all others

# `pull(column)` --------------------------------------------------------------

last_contact_date <- lpr_adm %>%
  summarise(max_date = max(d_inddto, na.rm = TRUE)) %>%
  collect() %>%
  pull(max_date) # a single Date value, not a 1x1 tibble

# `mutate(new_column = expression)` -------------------------------------------

library(dplyr)

df <- df %>%
  mutate(
    bmi = weight / (height^2), # new column computed from two existing ones
    obesity = bmi >= 30 # TRUE/FALSE - a newly created column is usable right away
  )

df <- df %>%
  mutate(
    bmi = weight / (height^2),
    obesity_class = case_when(
      # case_when: several conditions; the FIRST true one wins
      bmi < 25 ~ "Normal",
      bmi < 30 ~ "Overweight",
      bmi >= 30 ~ "Obesity" # a missing bmi matches none of the conditions and stays NA
    )
  )

df <- df %>%
  mutate(height_m = height_cm / 100) %>% # cm -> m FIRST
  mutate(bmi = weight / (height_m^2)) # ... then BMI is correct

# A piece of code shown on its own on the page, not meant to run by itself:
# mutate(icd3 = substr(c_diag, 2, 4)) # new column: ICD code without D-prefix, 3 characters
# mutate(birth_year = lubridate::year(foed_dag)) # birth year from date of birth (after collect(), see year() below)

# `transmute(new_column = expression)` ----------------------------------------

df %>% mutate(event = 1L) # keeps ALL columns + the new 'event'
df %>% transmute(pnr, event = 1L) # keeps ONLY 'pnr' and 'event'

# `case_when(condition1 ~ value1, condition2 ~ value2, TRUE ~ default)` -------

# A piece of code shown on its own on the page, not meant to run by itself:
# mutate(
#   education_cat = case_when(
#     edu_level == 1 ~ "Short",
#     edu_level == 2 ~ "Medium",
#     edu_level == 3 ~ "Long",
#     TRUE ~ "Unknown"
#   )
# )

# `if_else(condition, true_value, false_value)` -------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# if_else(is.na(death_date), 0L, 1L) # 1 if the person has died, 0 if not

# `coalesce(x, replacement)` --------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# coalesce(mi_flag, 0L) # NA (= not found) -> 0 (= absent)

# `replace_na(x, replacement)` <small>- `tidyr`</small> -----------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# mutate(across(starts_with("dx_"), ~ replace_na(., 0))) # every dx_ column: NA -> 0 (no match found)

# `across(columns, function)` -------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# mutate(across(starts_with("dx_"), ~ coalesce(.x, 0L))) # every dx_ flag column: NA -> 0

# `filter(condition1, condition2, ...)` ---------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# # %in% on a text column: on data in R, or see the %in% entry below for lazy fastreg tables
# filter(c_diagtype %in% c("A", "B")) # only main (A) and secondary (B) diagnoses
# filter(date_contact >= surgery_date) # only post-operative contacts
# filter(icd3 == "S72") # only femur fracture codes (all of S72; hip fracture alone is S72.0-S72.2)

# `%in%` - "is in the list" ---------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# icd3 %in% c("G30", "F00", "F03") # TRUE for these three codes, FALSE for everything else
# atc %in% !!my_atc # TRUE for all ATC codes on your local list (!! - see below)

# `slice(n)` ------------------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# group_by(pnr) %>% # group per person
#   arrange(desc(year)) %>% # newest year first
#   slice(1) # keeps the newest record per person

# A piece of code shown on its own on the page, not meant to run by itself:
# group_by(pnr) %>%
#   slice_max(date_contact, n = 1, with_ties = FALSE) # one row per person, also if dates tie

# `group_by(col1, col2)` ------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# group_by(pnr) %>% # group per person
#   arrange(date_contact) %>% # oldest date first
#   slice(1) %>% # earliest contact per person (after collect(), see slice())
#   ungroup() # remove the grouping afterwards

# `summarise(new_col = function(col), .groups = "drop")` ----------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# group_by(pnr) %>% # group per person
#   summarise(first_e66 = min(date_contact, na.rm = TRUE)) # earliest E66 date per person

# `count(col1, col2)` ---------------------------------------------------------

all_dx %>% # already collected into R, so year() is safe here (see year() below)
  mutate(contact_year = year(date_contact)) %>%
  count(contact_year) %>% # one row per year, with n = number of contacts
  arrange(contact_year)

# `inner_join(y, by = "key")` -------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# inner_join(cohort %>% select(pnr, surgery_date), by = "pnr") # only contacts from cohort members

# `semi_join(y, by = "key")` --------------------------------------------------

lpr_adm %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) # keep only the cohort's rows

# `left_join(y, by = "key")` --------------------------------------------------

full_cohort %>% # start with all cohort members
  left_join(hip_fracture, by = c("pnr", "index_date")) # all retained; only those with a hip fracture get a date

# `anti_join(y, by = "key")` --------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# anti_join(cohort, death, by = "pnr") # cohort members with no death record

# Join on several keys: `by = c("pnr", "year")` -------------------------------

# Join on pnr AND year: a row matches only when BOTH columns are equal
bef_akm <- bef %>%
  left_join(akm, by = c("pnr", "year")) # 2018 BEF joins only to 2018 AKM

# n > 1 means the same person appears more than once in one year. bef is the
# lazy register (read_register("bef")): the counting runs in the database, and
# collect() fetches only the final number into R.
bef %>% count(pnr, year) %>% filter(n > 1) %>% count() %>% collect()

# `bind_rows(df1, df2, ...)` --------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# bind_rows(lpr2 = lpr2_dm, lpr3 = lpr3_dm, .id = "source") # .id: a column saying where each row came from

# `pivot_longer(cols, names_to, values_to)` -----------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# library(tidyr) # pivot_longer()
#
# df %>%
#   pivot_longer(cols = starts_with("weight_"), names_to = "timepoint", values_to = "weight")

# `!!` (bang-bang, two exclamation marks) -------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# filter(atc %in% !!my_atc) # !! says: "my_atc is an R vector, not a column name"

# `substr(string, start, end)` ------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# substr(c_diag, 2, 4) # 3-digit code: "DG30" -> "G30"
# substr(c_diag, 2, 5) # 4-digit code: "DI110" -> "I110"

# `paste0(x, y)` --------------------------------------------------------------

paste0("C", 10:43) # creates "C10", "C11", "C12", ..., "C43"

# `paste(x, y, sep = "_")` ----------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# paste(koen, birth_year, sep = "_") # creates e.g. "1_1975" as a matching key

# `toupper(x)` / `tolower(x)` -------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# toupper(c_opr) # ensures procedure codes match regardless of capitalisation

# `grepl(pattern, x)` ---------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# grepl("^C34", icd4) # TRUE for "C340", "C341", "C342", etc.

# `str_detect(x, pattern)` <small>- `stringr`</small> -------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# str_detect(c_diag, "^DE1[0-4]") # TRUE for any diabetes code E10-E14 (with D-prefix)

# `as.Date(x)` ----------------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# as.Date(kont_starttidspunkt) # "2021-03-15 14:32:00" -> 2021-03-15 (after collect())

# `ymd(x)` / `dmy(x)` (from `lubridate`) --------------------------------------

ymd("2021-03-15") # year-month-day -> 2021-03-15
dmy("15/03/2021") # day-month-year -> 2021-03-15  (as.Date() gives 0015-03-20)

# `year(date)` (from `lubridate`) ---------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# year(surgery_date) # 2021-03-15 -> 2021

# `difftime(date1, date2, units = "days")` ------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# as.numeric(difftime(surgery_date, foed_dag, units = "days")) # days from birth to surgery

# `time_length(interval(start, end), "years")` (from `lubridate`) -------------

# A piece of code shown on its own on the page, not meant to run by itself:
# time_length(interval(foed_dag, index_date), "years") # age at index in years

# `min(x, na.rm = TRUE)` / `max(x, na.rm = TRUE)` -----------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# summarise(first_date = min(date_contact, na.rm = TRUE)) # earliest contact date per person

# `pmin(x, y)` / `pmax(x, y)` -------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# pmin(death_date, as.Date("2022-12-31"), na.rm = TRUE) # censoring date: either death date or study end date (na.rm: NA death = alive)

# `is.na(x)` ------------------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# filter(!is.na(pnr)) # remove rows without person ID
# filter(!is.na(date_hip_fracture)) # remove rows without hip fracture date

# `set.seed(n)` ---------------------------------------------------------------

set.seed(42) # fix random seed for reproducibility
sample(sort(pool_pnrs), size = 5) # sorted first, so the same 5 pnr's every run

# `class(x)` ------------------------------------------------------------------

class(my_object)
# "tbl_df" "data.frame"        -> data is in R's memory
# "prudent_duckplyr_df" ...    -> lazy duckplyr table (fastreg 0.14.3 or newer): says "data.frame", but nothing is fetched yet
# "tbl_duckdb_connection"      -> lazy DuckDB query, not yet fetched
# "arrow_dplyr_query"          -> lazy Arrow query, not yet fetched
# "FileSystemDataset" ...      -> Arrow dataset straight from open_dataset()

# `stopifnot(condition)` ------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# n_start <- nrow(cohort) # before the join
# cohort <- cohort %>% left_join(ses_data, by = c("pnr", "index_date"))
# stopifnot(nrow(cohort) == n_start) # stops if the join added rows

# A piece of code shown on its own on the page, not meant to run by itself:
# ses_data %>% count(pnr, index_date) %>% filter(n > 1) # the keys that repeat

# `gc()` ----------------------------------------------------------------------

rm(large_register) # remove the object from R
gc() # free its memory

