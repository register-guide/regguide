# Pregnancy and birth variables
# From https://registerguide.org/pregnancy-and-birth.html, guide version 2026-12-16 (5566d6a4)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Which table holds what ------------------------------------------------------

library(dplyr) # mutate, across, na_if

# births_2019 = your mfr_nyfoedte table: read_register("mfr_nyfoedte") %>% collect()
# Add the other -1 fields you use
births_2019 <- births_2019 %>%
  mutate(across(c(vaegt_barn, paritet), ~ na_if(.x, -1))) # -1 = not stated

# Preterm categories ----------------------------------------------------------

library(fastreg) # read_register()
library(dplyr)   # mutate, case_when

# The 1997-2018 table; from 2019 it is mfr_nyfoedte, with other column names
# (see the table at the top of this page)
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
# This collects every child born 1997-2018: filter() before collect() if your
# study needs fewer years
births <- read_register("mfr") %>%
  select(cpr_barn, cpr_moder, foedselsdato, koen_barn, levende_eller_doedfoedt,
         gestationsalder_dage, vaegt_barn, paritet) %>%
  collect()

# WHO's preterm groups are for live births. DST gives no value labels for
# levende_eller_doedfoedt, so look at the values before you filter on them
count(births, levende_eller_doedfoedt)

births <- births %>%
  mutate(
    ga_weeks = floor(gestationsalder_dage / 7), # completed weeks
    ga_group = case_when(
      is.na(ga_weeks) ~ NA_character_,
      ga_weeks < 28 ~ "extremely preterm",
      ga_weeks < 32 ~ "very preterm",
      ga_weeks < 37 ~ "moderate to late preterm",
      TRUE ~ "term or later"
    )
  )

count(births, ga_group) # missing values show up as their own row
count(births, ga_weeks) # the extremes: decide your rule for implausible values here

# Small and large for gestational age -----------------------------------------

library(dplyr) # left_join, mutate, case_when, count

# ref: one row per sex and completed week, from the chart you chose
#   koen_barn | ga_weeks | sga_cut | lga_cut   (weights in grams: below sga_cut
#   is SGA, above lga_cut is LGA, under your rule)
# koen_barn must be coded the same way in ref as in births: check with count()
births <- births %>%
  left_join(ref, by = c("koen_barn", "ga_weeks")) %>% # adds sga_cut and lga_cut to each birth
  mutate(
    size_for_ga = case_when(
      is.na(vaegt_barn) | is.na(sga_cut) ~ NA_character_, # no weight, or a week the chart does not cover
      vaegt_barn < sga_cut ~ "SGA",
      vaegt_barn > lga_cut ~ "LGA",
      TRUE ~ "AGA"                                         # appropriate for gestational age
    )
  )

count(births, size_for_ga) # missing values show up as their own row

# Deriving parity from successive births --------------------------------------

library(dplyr) # count, filter, arrange, group_by, mutate, ungroup, select, na_if

# births = your mfr table, collected, lower-case column names, one row per child

births <- births %>%
  mutate(
    cpr_moder    = na_if(cpr_moder, ""),    # after conversion from SAS a missing id can be "" instead of NA
    foedselsdato = as.Date(foedselsdato)    # a date: on a datetime, diff() below would count hours
  )

# A row without the mother's number or the birth date cannot be placed in a
# delivery. Count them, so you can report how many you leave out
count(births, no_mother_or_date = is.na(cpr_moder) | is.na(foedselsdato))

births <- births %>%
  filter(!is.na(cpr_moder), !is.na(foedselsdato)) %>% # one NA would make every later count NA
  arrange(cpr_moder, foedselsdato) %>%                 # each mother's children in date order
  group_by(cpr_moder) %>%
  mutate(
    # TRUE for the first child of a delivery: the mother's first child in the
    # table, or a child born 30 days or more after her previous child
    new_delivery   = c(TRUE, diff(foedselsdato) >= 30),
    # running count of her deliveries: 1 = her first delivery in the table
    parity_derived = cumsum(new_delivery)
  ) %>%
  ungroup() %>%
  # one id per delivery, shared by twins: the mother plus her delivery number
  mutate(delivery_id = paste(cpr_moder, parity_derived))

# one row per delivery (its first child), for the time-varying code below
deliveries <- births %>%
  filter(new_delivery) %>%
  select(cpr_moder, foedselsdato, parity_derived)

# Parity that changes during follow-up ----------------------------------------

library(dplyr) # transmute

# measurements in the shape Time-varying variables expects: pnr, meas_date, value.
# That page joins them onto your cohort and times them from each index date.
measurements <- deliveries %>%
  transmute(
    pnr       = cpr_moder,      # the mother's pnr
    meas_date = foedselsdato,   # the delivery day
    value     = parity_derived  # parity after this delivery
  )

# Approaches ------------------------------------------------------------------

# A piece of code shown on its own on the page, not meant to run by itself:
# library(dplyr)   # mutate, arrange
# library(geepack) # geeglm()
#
# # births: one row per child, with ga_weeks from the preterm code and
# # delivery_id from the parity code above
# births <- births %>%
#   mutate(
#     preterm     = as.integer(ga_weeks < 37), # 1 = born before 37 completed weeks, NA if unknown
#     delivery_id = factor(delivery_id)        # geepack 1.3.13 reads a character id as ONE cluster, with only warnings
#   ) %>%
#   arrange(delivery_id)                       # geeglm wants the rows of a cluster next to each other
#
# fit <- geeglm(preterm ~ exposure + parity_cat,  # your exposure and covariates
#               id = delivery_id,                 # children of the same delivery form a cluster
#               family = binomial,
#               corstr = "exchangeable",          # the same correlation between any two children of a delivery
#               data = births)
# summary(fit)

