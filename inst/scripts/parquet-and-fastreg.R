# Set up register reading (parquet and fastreg)
# From https://registerguide.org/parquet-and-fastreg.html, guide version 2026-12-17 (a8ab37f2)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Step 2 - Install fastreg ----------------------------------------------------

install.packages("fastreg") # once; again if library(fastreg) stops finding it
library(fastreg)

# Step 3 - Point fastreg at your registers ------------------------------------

# Needs DST's machines (paths on E:)
# Point fastreg at the converted registers - done once per script
library(fastreg)

options(
  fastreg.project_workdata_dir = "E:/workdata/[projectnumber]/[your-parquet-folder]/",
  fastreg.project_rawdata_dir = "E:/rawdata/[projectnumber]/"
)

# Step 4 - Test: read one register --------------------------------------------

library(fastreg)
library(dplyr) # %>%, head(), collect()

# Run the options() call from step 3 first, in the same R session.

# Which registers can fastreg see under the two folders you set?
list_parquet_datasets()

# Read five rows of one of them. Use a register your project has.
read_register("bef") %>%
  head(5) %>%
  collect()

# Convert a whole file with haven and arrow -----------------------------------

# Needs DST's machines (paths on E:)
library(haven) # read_sas() - reads a SAS file
library(arrow) # write_dataset() - writes parquet
library(dplyr) # %>%, rename_with(), mutate()
library(lubridate) # year()

sas_file <- "E:/rawdata/[projectnumber]/Grunddata/[register-folder]/my_register.sas7bdat" # EDIT: the file's path in File Explorer, with / not backslashes
out_dir <- "E:/workdata/[projectnumber]/[your-parquet-folder]/my_register/"

# 1. Read the whole SAS file into R - the whole register is now in RAM.
#    We call it "df", but you can use any name.
df <- read_sas(sas_file) %>%
  rename_with(tolower) # column names in lower case before writing (#lower-case-names)

# 2. A year column, made from one of the register's own date columns.
#    EDIT: eksd is the dispensing date in LMDB; use your register's date column.
#    If the date is stored as text (e.g. "20190316"), use
#    as.integer(substr(eksd, 1, 4)) instead of year(eksd).
df <- df %>% mutate(year = year(eksd))

# 3. Write one folder per year: my_register/year=2019/part-0.parquet, ...
#    This is the layout read_register() looks for.
write_dataset(df, out_dir, partitioning = "year")

# 4. Give the RAM back to the other users
rm(df)
gc()

# Needs DST's machines (paths on E:)
library(arrow) # open_dataset(), write_dataset()
library(dplyr) # %>%, mutate()
library(lubridate) # year()

open_dataset("E:/workdata/[projectnumber]/[your-parquet-folder]/my_register.parquet") %>%
  mutate(year = year(eksd)) %>% # EDIT: the register's own date column
  write_dataset(
    "E:/workdata/[projectnumber]/[your-parquet-folder]/my_register/",
    partitioning = "year"
  )

# When `read_register()` cannot find the register -----------------------------

# Needs DST's machines (paths on E:)
# Find the register when read_register() cannot look the name up
library(fastreg)
library(dplyr)

# 1. Which names does read_register() know? It lists the datasets it can find
#    under the paths you set with options() - always start here.
list_parquet_datasets()

# 2. If the register is not on the list, point at the folder with the full path
lmdb <- read_parquet_dataset(
  "E:/workdata/[projectnumber]/[your-parquet-folder]/lmdb"
)

# 3. If it is a single file rather than a folder, use read_parquet_file()
my_table <- read_parquet_file(
  "E:/workdata/[projectnumber]/[your-parquet-folder]/my_table.parquet"
)

# From there the code is the same as after read_register()
# No year= folders: year is NA or missing altogether (depends on fastreg
# version), so filter on a date column (eksd below), never on year
lmdb %>%
  filter(eksd >= as.Date("2010-01-01")) %>%
  select(pnr, atc, eksd) %>%
  collect()

# Several registers on one DuckDB connection ----------------------------------

# Needs DST's machines (paths on E:)
library(DBI) # dbConnect, dbExecute
library(duckdb) # the DuckDB database engine
library(dplyr)

# 1. Open an empty DuckDB database in memory
con <- dbConnect(duckdb())

# 2. Optional: cap how much RAM DuckDB may use (its default is 80% of the
#    machine) and give it a folder to spill to when it needs more. Without
#    these, a big query can fill the machine's memory; with them it slows
#    down instead. Use a folder in your own project.
dbExecute(con, "SET memory_limit = '8GB'")
dbExecute(con, "SET temp_directory = 'E:/workdata/[projectnumber]/duckdb_tmp'")

# 3. One view per register. A view stores no data - it is a saved query that
#    reads the parquet files when you use it.
#    **                = this folder and every subfolder
#    *.parquet         = every file ending in .parquet
#    hive_partitioning = true reads the year from folder names like year=2015/
parquet_dir <- "E:/workdata/[projectnumber]/[your-parquet-folder]/" # one subfolder per register

open_register <- function(name) {
  dbExecute(con, paste0(
    "CREATE OR REPLACE VIEW ", name, " AS SELECT * FROM read_parquet('",
    parquet_dir, name, "/**/*.parquet', hive_partitioning = true)"
  ))
  tbl(con, name) # column names in lower case (#lower-case-names)
}

# 4. Lazy dplyr tables - nothing is loaded into R yet
bef <- open_register("bef")
faik <- open_register("faik")

# ... filter(), left_join(), summarise() as usual, collect() at the end ...

# 5. When finished
dbDisconnect(con, shutdown = TRUE)

