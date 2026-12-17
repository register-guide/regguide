# Primary care (GP and specialist contacts)
# From https://registerguide.org/primary-care.html, guide version 2026-12-17 (a8ab37f2)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Code: general practice contacts in the year before index --------------------

library(fastreg) # read_register()
library(dplyr)   # semi_join(), filter(), collect(), inner_join(), summarise()
library(tibble)  # tibble()

cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort: pnr + index_date
  select(pnr, index_date)

GP_SPEC2 <- sprintf("%02d", 70:80) # general practice in DST's SPEC2 value set: "70" to "80"

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
gp <- read_register("sssy") %>%                   # 2005 on
  semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%    # only your cohort
  semi_join(tibble(spec2 = GP_SPEC2), by = "spec2", copy = TRUE) %>%  # only general practice
  filter(kontakt > 0) %>%                         # only services that are contacts
  select(pnr, honuge, kontakt) %>%
  collect() %>%
  mutate(
    honuge   = sprintf("%04d", as.integer(honuge)),    # assumed YYWW, see above
    fee_year = 2000L + as.integer(substr(honuge, 1, 2)), # sssy starts in 2005
    fee_week = as.integer(substr(honuge, 3, 4)),
    fee_date = as.Date(paste0(fee_year, "-01-01")) + 7 * (fee_week - 1) # first day of the billing week, roughly
  )

gp_year_before <- gp %>%
  inner_join(cohort, by = "pnr", relationship = "many-to-many") %>% # a person can have several index dates
  filter(fee_date >= index_date - 365, fee_date < index_date) %>%   # billed in the 365 days before index
  group_by(pnr, index_date) %>%
  summarise(gp_contacts = sum(kontakt), .groups = "drop")

cohort_gp <- cohort %>%
  left_join(gp_year_before, by = c("pnr", "index_date")) %>%
  mutate(gp_contacts = coalesce(gp_contacts, 0)) # no row = no contacts billed in the window

saveRDS(cohort_gp, "path/to/extract_gp_contacts.rds")

