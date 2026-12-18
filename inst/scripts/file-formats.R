# Your project folder and its file types
# From https://registerguide.org/file-formats.html, guide version 2026-12-18 (af5428a9)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Ways to open parquet --------------------------------------------------------

# Needs DST's machines (paths on E:)
library(duckplyr) # read_parquet_duckdb()

bef <- read_parquet_duckdb(
  "E:/workdata/[projectnumber]/[your-parquet-folder]/bef",
  options = list(union_by_name = TRUE)
)

# Reading a register that is split by year ------------------------------------

library(fastreg) # read_register()
library(dplyr)   # filter(), %>%

bef <- read_register("bef") # the whole folder, all years, opened lazily
bef %>% filter(year == 2015) # keeps the rows from the year=2015 folder

# RDS: the format you write yourself ------------------------------------------

# cohort: any data frame you made in this script
saveRDS(cohort, "path/to/full_cohort.rds") # save an R object to disk
cohort <- readRDS("path/to/full_cohort.rds") # read it back in the next script

# SAS and CSV -----------------------------------------------------------------

# Needs DST's machines (paths on E:)
library(haven) # read_sas()
df <- read_sas("E:/rawdata/[projectnumber]/Grunddata/[your-file].sas7bdat")

library(readr) # write_csv()
# my_table: a finished, aggregated table
write_csv(my_table, "output/table1.csv")

