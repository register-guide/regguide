# Understand LPR
# From https://registerguide.org/understand-lpr.html, guide version 2026-12-17 (a8ab37f2)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# ICD codes and the D-prefix --------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# mutate(icd3 = substr(c_diag, 2, 4)) # "DG30" → "G30" (3-digit code)
# mutate(icd4 = substr(c_diag, 2, 5)) # "DI219" → "I219" (4-digit code)

# Before 1994 the codes are ICD-8 ---------------------------------------------

library(dplyr) # filter, select, inner_join, mutate, count

lpr_adm %>% # your lpr_adm extract, fetched into R with collect()
  filter(d_uddto >= as.Date("1994-01-01"),
         d_uddto <= as.Date("1994-12-31")) %>% # discharged in 1994
  select(recnum) %>%
  inner_join(lpr_diag, by = "recnum") %>% # your lpr_diag extract: the codes
  mutate(starts_with_d = grepl("^D", c_diag)) %>% # ICD-10 in LPR starts with D, ICD-8 never does
  count(starts_with_d)

# Diagnosis types -------------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# # For outcomes and exclusion diagnoses:
# filter(c_diagtype %in% c("A", "B"))
#
# # For baseline comorbidity:
# filter(c_diagtype %in% c("A", "B", "G")) # note: "G" only exists 1995-2003

# Patient type in LPR2: `c_pattype` -------------------------------------------

library(dplyr) # mutate, case_when

lpr2_type <- lpr_adm %>% # your lpr_adm extract
  mutate(
    patienttype = case_when(
      c_pattype %in% c("0", "1") ~ "inpatient", # "0" full/admitted, "1" part-day
      c_pattype == "3" ~ "emergency", # explicit ER, discontinued in 2014
      c_pattype == "2" & c_indm == "1" ~ "emergency", # from 2014: "3" became "2" + acute
      c_pattype == "2" ~ "outpatient",
      TRUE ~ NA_character_
    )
  )

# Patient type in LPR3: the hospital stay (`lpr_a_sghophold`) -----------------

# Pseudocode on the page, not runnable as it stands:
# library(dplyr) # count, filter, select, left_join
#
# # lpr_a_sghophold: your extract of the stay table, fetched into R with collect()
# lpr_a_sghophold %>% count(sgh_oph_type, sgh_oph_prioritet) # which codes your delivery uses
# lpr_a_sghophold %>% count(dw_sk_sygehusophold) %>% filter(n > 1) # should be empty: one row per stay; if not, the join below gives those contacts more than one row
#
# lpr3_type <- lpr3_k %>% # your lpr_a_kontakt extract
#   left_join(
#     lpr_a_sghophold %>% select(dw_sk_sygehusophold, sgh_oph_type, sgh_oph_prioritet),
#     by = "dw_sk_sygehusophold" # the link DST documents from contact to stay
#   )

library(dplyr) # filter, mutate, case_when

lpr3_type <- lpr3_k %>% # your lpr_a_kontakt extract, already fetched into R with collect() - datetime arithmetic is not reliable on a lazy table
  filter(kont_type == "ALCA00") %>% # physical attendances only; drops home visits, virtual, death and diagnosis-only contacts
  mutate(
    duration_hours = as.numeric(
      difftime(kont_sluttidspunkt, kont_starttidspunkt, units = "hours") # verify the end-time column name
    ),
    patienttype = case_when(
      is.na(duration_hours) ~ NA_character_, # contact not ended: duration unknown
      duration_hours >= 8 ~ "inpatient", # >= 8 hours ~ admission
      prioritet == "ATA1" ~ "emergency", # acute and shorter than 8 hours
      TRUE ~ "outpatient"
    )
  )

# Retracted diagnoses in LPR3 (`senere_afkraeftet`) ---------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# filter(is.na(senere_afkraeftet) | senere_afkraeftet != "Ja")

# Check your own diagnoses across the transition ------------------------------

library(dplyr)     # mutate, count, arrange
library(lubridate) # year
all_dx %>%
  # not `year`: that name belongs to the parquet partition column, and
  # assigning to it would overwrite it
  mutate(contact_year = lubridate::year(date_contact)) %>% # date_contact from your extract
  count(contact_year) %>%
  arrange(contact_year)
# plot n against contact_year and look for a jump around 2019-2020

