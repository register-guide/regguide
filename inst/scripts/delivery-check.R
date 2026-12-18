# Check what your project received
# From https://registerguide.org/delivery-check.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

library(fastreg) # read_register(): opens a parquet register by name
library(dplyr) # summarise, count, filter, collect and the pipe

# 1. Does each register reach the end of your follow-up? ----------------------

library(fastreg) # read_register()
library(dplyr) # summarise, collect

# Yearly registers (BEF, AKM, UDDA, FAIK ...): look at the year column.
# If first_year equals last_year, or year is missing or NA, the register did not
# come as one folder per year and year says nothing: use a date column instead.
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
read_register("akm") %>%
  summarise(first_year = min(year), last_year = max(year)) %>%
  collect()

# Event registers (LMDB, LPR, DOD ...): look at the event date itself
read_register("lmdb") %>%
  summarise(first_date = min(eksd, na.rm = TRUE), last_date = max(eksd, na.rm = TRUE)) %>%
  collect()

# Rows per year of the event date: look for a year that is missing or much smaller
read_register("lmdb") %>%
  count(eksd) %>% # rows per date, counted in DuckDB: one row per day comes back
  collect() %>%
  mutate(event_year = as.integer(format(eksd, "%Y"))) %>% # the year the event happened, now in R
  count(event_year, wt = n) %>% # add up the daily counts per year
  arrange(event_year) # oldest year first

registers <- list_parquet_datasets() # every register fastreg can see, with its full path
data.frame(register = basename(registers), changed = file.info(registers)$mtime)

# 2. Does each register have the columns DST documents? -----------------------

read_register("lpr_sksube") %>% # replace with the register you need
  head(0) %>% # zero rows: only the structure
  collect() %>%
  names() # the columns you actually have

# 3. Are the join keys named as documented? -----------------------------------

read_register("t_psyk_adm") %>%
  head(0) %>% # zero rows: only the structure
  collect() %>%
  names() # is the person key pnr? is the contact key recnum?

# 4. Are the join keys actually filled in? ------------------------------------

read_register("lpr_a_procregistrering") %>% # replace with your table
  summarise(
    rows = n(),
    missing_contact = sum(is.na(dw_ek_kontakt)), # replace with your join key
    missing_course = sum(is.na(dw_ek_forloeb)) # the other key: filled where the contact key is empty
  ) %>%
  collect()

# 5. Is there one row per key, as documented? ---------------------------------

read_register("faik") %>%
  count(familie_id, year) %>% # replace with the key DST documents
  filter(n > 1) %>%
  count() %>% # how many keys have more than one row - expect 0
  collect()

# 6. Is every register in the parquet folder? ---------------------------------

list.files("path/to/parquet-registers/") # replace with your project's path

