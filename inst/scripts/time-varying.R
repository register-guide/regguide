# Time-varying variables
# From https://registerguide.org/time-varying.html, guide version 2026-12-17 (a8ab37f2)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Build start/stop data with tmerge() -----------------------------------------

library(survival) # tmerge() (with tdc() and event() inside it), coxph(), Surv()
library(dplyr) # mutate(), select(), inner_join(), summarise()

# df = the analysis-ready dataset (Join extracts and define follow-up).
# tmerge() needs ONE id column, and a pnr can be in df more than once (matching
# with replacement, crossover), sometimes even with the same index date. So each
# row gets its own id: row_id (see the join key on Assemble and prepare the dataset).
df <- readRDS("path/to/analysis.rds") %>%
  mutate(row_id = row_number())

# tmerge() needs ONE time scale: days since index, for both the exit and the measurements
# base = one row per cohort row: row_id, exit_day (end of follow-up, = time_days), status (1 = outcome)
base <- df %>%
  select(row_id, pnr, exposure, age, any_of("match_id"), exit_day = time_days, status = outcome)

# measurements = your repeated measurements, many rows per person: pnr, meas_date, value.
# Each measurement is attached to every row of that pnr and timed from that row's index date.
measurements_tv <- measurements %>%
  inner_join(df %>% select(row_id, pnr, index_date), by = "pnr",
             relationship = "many-to-many") %>%
  mutate(day = as.numeric(meas_date - index_date)) %>% # a negative day (before index) sets the baseline value; the latest one wins, however old
  select(row_id, day, value)

d <- tmerge(
  base,
  base,
  id = row_id, # initialise start/stop data from base
  outcome = event(exit_day, status)
) # define the event at the exit time

d <- tmerge(
  d,
  measurements_tv,
  id = row_id, # add the time-varying variable
  measure = tdc(day, value)
) # tdc = time-dependent covariate
# -> d now has tstart, tstop, outcome and measure (one row per interval)

# Rows, person-time and events with measure = NA, which coxph() would drop:
d %>%
  summarise(
    rows_na = sum(is.na(measure)),
    share_person_time_na = sum((tstop - tstart)[is.na(measure)]) / sum(tstop - tstart),
    events_na = sum(outcome[is.na(measure)])
  )

# Analyse in a Cox model ------------------------------------------------------

# cluster = pnr: the same pnr can be on several cohort rows, which are not independent
coxph(Surv(tstart, tstop, outcome) ~ exposure + measure + age, data = d, cluster = pnr) # time-varying Cox model

# An exposure that starts during follow-up ------------------------------------

library(survival) # tmerge(), tdc(), event(), coxph()
library(dplyr)    # left_join(), distinct(), mutate(), filter(), select()

# df and base: from "Build start/stop data with tmerge()" above.
# starts = one row per cohort row whose exposure starts on or after index:
# row_id and start_day (days from index). Here the exposed (day 0) and the
# comparison persons who cross over (crossover_date from Comparison cohort);
# for a surgery, use the days from index to the surgery date.
starts <- df %>%
  left_join(readRDS("path/to/full_cohort.rds") %>% distinct(pnr, index_date, crossover_date),
            by = c("pnr", "index_date")) %>%
  mutate(start_day = if_else(exposure == 1L, 0, as.numeric(crossover_date - index_date))) %>%
  filter(!is.na(start_day)) %>% # never exposed: no row here, so 0 all through follow-up
  select(row_id, start_day)

d_exp <- tmerge(base, base, id = row_id, outcome = event(exit_day, status))
d_exp <- tmerge(d_exp, starts, id = row_id,
                exposed_now = tdc(start_day)) # no value given: 0 before start_day, 1 from it

coxph(Surv(tstart, tstop, outcome) ~ exposed_now + age, data = d_exp, cluster = pnr)

