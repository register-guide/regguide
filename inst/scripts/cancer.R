# Cancer (the Cancer Register)
# From https://registerguide.org/cancer.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Code: the first cancer per person -------------------------------------------

library(fastreg) # read_register(), list_parquet_datasets()
library(dplyr)   # rename(), semi_join(), filter(), collect(), slice_min()
library(tibble)  # tibble()

cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort: pnr + index_date
  select(pnr, index_date)

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
tumours <- read_register("cancer") %>%           # your project's name for the Cancer Register table
  rename(pnr = k_cprnr) %>%                      # the person key has another name here
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>% # only your cohort
  select(pnr, k_tumornr, diag_date = d_diagnosedato, icd10 = c_icd10) %>%
  collect()                                      # one row per tumour

first_cancer <- tumours %>%
  filter(substr(icd10, 1, 1) == "C",             # malignant neoplasms (C00-C97)
         substr(icd10, 1, 3) != "C44") %>%       # without non-melanoma skin cancer - your choice
  group_by(pnr) %>%
  slice_min(diag_date, n = 1, with_ties = FALSE) %>% # the earliest tumour per person
  ungroup() %>%
  select(pnr, first_cancer_date = diag_date, first_cancer_icd10 = icd10)

saveRDS(first_cancer, "path/to/extract_first_cancer.rds")

