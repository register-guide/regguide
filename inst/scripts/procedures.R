# Procedures and operations (SKS codes)
# From https://registerguide.org/procedures.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Code: procedures for your cohort, LPR2 and LPR3 in one table ----------------

library(fastreg) # read_register()
library(dplyr)   # semi_join(), select(), inner_join(), collect(), bind_rows()
library(tibble)  # tibble()

cohort <- readRDS("path/to/full_cohort.rds") %>% # your cohort: pnr + index_date
  select(pnr, index_date)

SKS_CODES <- c("KJDF10", "KJDF11", "KJDF40", "KJDF41") # your codes, exactly as in SKS

# LPR2 operations (1996 to March 2019): the code and date are in lpr_sksopr,
# the person in lpr_adm, joined on recnum.
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
proc_lpr2 <- read_register("lpr_sksopr") %>%
  semi_join(tibble(c_opr = SKS_CODES), by = "c_opr", copy = TRUE) %>% # only your codes
  select(recnum, proc_date = d_odto, proc_code = c_opr) %>%
  inner_join(
    read_register("lpr_adm") %>%
      semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>% # only your cohort
      select(recnum, pnr),
    by = "recnum"
  ) %>%
  select(pnr, proc_date, proc_code) %>%
  collect()

# LPR3 procedures (from 2019): the code and time are in lpr_a_procregistrering,
# the person in lpr_a_kontakt, joined on dw_ek_kontakt.
proc_lpr3 <- read_register("lpr_a_procregistrering") %>%
  filter(lprindberetningssystem == "LPR3") %>%   # read pitfall 12 before you rely on this filter
  semi_join(tibble(proc_kode = SKS_CODES), by = "proc_kode", copy = TRUE) %>%
  select(dw_ek_kontakt, proc_date = proc_starttidspunkt, proc_code = proc_kode) %>%
  inner_join(
    read_register("lpr_a_kontakt") %>%
      filter(lprindberetningssystem == "LPR3") %>%
      semi_join(tibble(pnr = cohort$pnr), by = "pnr", copy = TRUE) %>%
      select(dw_ek_kontakt, pnr),
    by = "dw_ek_kontakt"
  ) %>%
  select(pnr, proc_date, proc_code) %>%
  collect() %>%                                  # fetch into R first ...
  mutate(proc_date = as.Date(proc_date))         # ... then the datetime becomes a date

procedures <- bind_rows(lpr2 = proc_lpr2, lpr3 = proc_lpr3, .id = "source") # one row per procedure

saveRDS(procedures, "path/to/extract_procedures.rds")

