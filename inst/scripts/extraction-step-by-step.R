# Read a register: open, filter, select, collect
# From https://registerguide.org/extraction-step-by-step.html, guide version 2026-12-16 (6d70fd86)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# The pattern: open → filter → select → collect -------------------------------

# Tab "fastreg (recommended)" on the page
library(fastreg)
library(dplyr) # %>%

bef <- read_register("bef") # assumes lower-case column names, see the note below

# Alternative (tab "From a path (fastreg)" on the page): use it instead of the code above if it fits your project
# Needs DST's machines (paths on E:)
# library(fastreg) # read_parquet_dataset()
# library(dplyr) # %>%
# bef <- read_parquet_dataset(
#   "E:/workdata/[projectnumber]/[your-parquet-folder]/bef/"
# )

library(dplyr) # filter, select, collect

# 2. Filter rows and select columns - still no data in R
# Note: from 2008 one year of BEF holds up to four rows per person (quarterly
# snapshots). Which row applies on a date: see the link below the code.
bef_filtered <- bef %>%
  filter(year == 2020) %>%
  select(pnr, koen, foed_dag, familie_id) # person ID, sex, date of birth, family ID

# 3. collect() - HERE the selected data is moved into R's memory
bef_data <- bef_filtered %>% collect()

# Filter rows and select columns before `collect()` ---------------------------

# CORRECT - filter rows and select columns BEFORE collect
result <- large_register %>%
  filter(year == 2020) %>% # keep only the rows you need
  select(pnr, koen, foed_dag) %>% # keep only the columns you use
  collect() # only now is data moved into R

# Very large registers: `compute()` instead of `collect()` --------------------

library(fastreg) # read_register(): returns a DuckDB-backed table
library(dplyr) # filter, select, compute, collect

# compute(): run the query and keep the result as a table inside DuckDB
lmdb_cohort <- read_register("lmdb") %>%
  filter(year >= 2010) %>% # reduce rows first - compute() is not a shortcut
  # reduce columns first: person ID, ATC (Anatomical Therapeutic Chemical)
  # drug code, dispensing date
  select(pnr, atc, eksd) %>%
  compute()

# lmdb_cohort is still lazy: you can keep filtering and joining on it,
# and every later query reads the stored result instead of the whole register.
# collect() only at the end, once the result is small:
statins <- lmdb_cohort %>%
  # C10AA = statins as single substances. C10A alone would also catch
  # fibrates, ezetimibe and other lipid-modifying drugs; combination
  # products are in C10B. Decide which of these your study needs.
  filter(substr(atc, 1, 5) == "C10AA") %>%
  collect()

# Filter on a list of values --------------------------------------------------

my_codes <- c("DE10", "DE11", "DE14")   # local R vector you created
register %>% filter(substr(c_diag, 1, 4) %in% !!my_codes)   # first 4 characters, so DE109, DE112 ... also match

# Check: do you have data or just a connection? -------------------------------

class(my_object)

rm(bef_data)         # the collected data frame; removing a lazy connection frees almost nothing
gc()                 # frees memory R no longer uses, so it can be handed back

# The pattern as a diagram ----------------------------------------------------

bef <- open_dataset("path/to/bef/") %>% to_duckdb()   # now queried by DuckDB

