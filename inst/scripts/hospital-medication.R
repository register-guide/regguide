# Medicine given in hospital (SMR)
# From https://registerguide.org/hospital-medication.html, guide version 2026-12-16 (5566d6a4)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Check your drugs before you use them ----------------------------------------

library(fastreg) # read_register
library(dplyr)   # filter, select, collect, mutate, count
library(ggplot2) # ggplot, geom_col, facet_wrap

smr <- read_register("smr") # your SMR table's name; SMR comes from SDS, not DST

smr_counts <- smr %>%
  # monoclonal antibodies: L01XC before 2022 (two combinations L01XY before 2024), L01F now
  filter(grepl("^L01XC|^L01XY0[23]|^L01F", c_atc)) %>%
  select(k_region_id, d_adm, v_adm_dosis, c_slettet) %>% # no c_slettet in your delivery: drop it here
  collect() %>%
  filter(c_slettet == 0) %>%                  # ... and drop this line
  mutate(month = as.Date(format(d_adm, "%Y-%m-01"))) %>% # first day of the month of d_adm
  count(k_region_id, month,
        dose_0 = v_adm_dosis == 0)            # administrations per region and month, dose 0 or not

ggplot(smr_counts, aes(x = month, y = n, fill = dose_0)) +
  geom_col() +                                 # stacked: the dose-0 rows show as their own colour
  facet_wrap(~ k_region_id, scales = "free_y") # one panel per region

