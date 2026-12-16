# Algorithms & special packages
# From https://registerguide.org/packages-overview.html, guide version 2026-12-16 (6d70fd86)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# `heaven` - Danish register data toolkit -------------------------------------

library(heaven)
library(dplyr) # filter()

# Age bands: the split points are added to each person's birth date
df_split <- lexisSeq(
  indat       = cohort,
  invars      = c("pnr", "inn", "out", "event"),   # id, start date, end date, outcome (0/1) - in that order
  varname     = "birth_date",                       # date the split points are added to
  splitvector = round(c(40, 50, 60, 70) * 365.25),  # age boundaries, in days
  format      = "vector",
  value       = "age_band"                          # 0 before age 40, then +1 at each boundary
)
# Calendar periods: fixed dates, nothing added (varname = NULL)
df_split <- lexisSeq(
  indat       = df_split,
  invars      = c("pnr", "inn", "out", "event"),
  splitvector = as.Date(c("2010-01-01", "2015-01-01", "2020-01-01")),
  format      = "vector",
  value       = "period"
)
# Returns: a data.table with MORE rows per person - one per time interval.
# The new columns (age_band, period) count how many split points have passed.
# Ready for a Cox model with time-varying covariates. To split on event dates
# (e.g. comorbidity onset) instead, use lexisTwo().

# A split point that falls exactly on a person's start date (for example
# follow-up starting on 2010-01-01) leaves a row with out == inn. coxph()
# turns such rows into NA with a warning, so drop them:
df_split <- df_split %>% filter(out > inn)

# One list per drug: the ATC codes, and per pack strength (value) the assumed
# minimum, maximum and default daily dose - the numbers here are illustrative.
metformin <- list(
  atc      = "A10BA02",
  maxdepot = 4000,                                # max total dose a person can stockpile
  period   = as.Date(c("1995-01-01", "2024-12-31")),
  prescriptionwindow = 2,
  doses    = list(value = c(500, 850, 1000),     # strengths (strnum) in your data
                  min   = c(500, 850, 1000),
                  max   = c(3000, 3000, 3000),
                  def   = c(1000, 1700, 2000))
)
exp_table <- medicinMacro(
  drugs  = list(metformin = metformin),
  drugdb = data.table::as.data.table(lmdb_data),  # pnr, eksd, atc, strnum, packsize, apk; heaven needs a data.table
  admdb  = NULL        # or admissions from getAdmLimits() to pause exposure during stays
)
# Returns: a list with one data.table per drug (exp_table$metformin): one row
# per exposure period per person, with firstday, lastday and the estimated
# daily dose. Use subsequent joins to determine exposure at index date.

charlson_data <- charlsonIndex(data = lpr_diag_data, ptid = "pnr",
                               vars = "c_diag",              # D-prefixed codes, as in LPR
                               data.date = "d_inddto",       # date of each diagnosis
                               charlson.date = "index_date", # a column in lpr_diag_data: join index_date from the cohort first
                               look.back = 5)                # years
# The window runs up to AND INCLUDING the index date, so diagnoses from that
# day (e.g. the index admission itself) count. To stop the day before, as on
# the Comorbidity page, make a column with index_date - 1 and pass that name
# as charlson.date; the result is then keyed by that column, not index_date.
# Returns: a list of two data.tables - [[1]] the Charlson index per (pnr,
# index_date), [[2]] binary indicators per Charlson disease group. People with
# no Charlson diagnosis are missing from both: set them to 0 after joining.

library(dplyr) # arrange()

# incidenceMatch() draws controls by row position, and a DuckDB or Arrow query
# does not promise a row order: sort first, so the seed gives the same controls
cohort <- cohort %>% arrange(pnr)
matched <- incidenceMatch(ptid = "pnr", event = "case",     # case: 1 for case, 0 for potential control
                          terms = c("sex", "birth_year"),    # exact matching - character/factor
                          data = cohort, n.controls = 5,
                          case.index = "event_date",         # NA for non-cases
                          end.followup = "end_date",         # death, emigration, study end
                          seed = 20260620)                   # reproducible draw
# Returns: data.table of cases and their selected controls, with case.id
# linking each case to its controls.

# averageIncome() only accepts data.tables: a tibble or data.frame stops with
# an error, so convert both inputs with data.table::as.data.table() first.
income <- averageIncome(
  data       = data.table::as.data.table(cohort),      # id + the date to look back from
  income     = data.table::as.data.table(faik_linked), # id + year + income, already linked to pnr
  datvars    = c("pnr", "index_date"),
  incomevars = c("pnr", "year", "famaekvivadisp_13"),
  numyears   = 3                                # default is 5; SEPLINE uses 3
)
# Returns: one row per person and index year, with the columns pnr, year (the
# index year) and income (the average).
# It uses only years STRICTLY BEFORE the index year, and it keeps one row per
# person-year, so repeated rows for the same person and year collapse.
# It does NOT build the familie_id bridge for you - the income table you pass in
# must already be linked to pnr.

data(edu_code)  # 4,621 rows: hfaudd -> education category
# Columns: hfaudd (an integer: pad it to four characters before joining),
# number (the main area: 5, 10, ..., 90), edu_uk / edu_dk (15 categories),
# code5 / code5txt (5 levels; NA for labour market (AMU) courses, "not stated"
# and pre-school), isced / isced_code (International Standard Classification
# of Education, ISCED 0-9). edu_uk, edu_dk and isced end in spaces: trimws() them
# before you filter on them.
# edu_code is a copy of the classification made at one point in time: use it
# to test code, and DST's current format for the analysis (see
# socioeconomic-variables.qmd and register-reference.qmd, UDDA).

data(hypertensionATC)  # ATC codes per class of antihypertensive drug

# A piece of code shown on its own on the page, not meant to run by itself:
# income <- averageIncome(...) %>% as_tibble()

# `EpiForsk` - register data helper functions from SSI ------------------------

library(EpiForsk)

lpr_flat <- flatten_date_intervals(
  data = lpr_contacts, id = pnr,        # bare column names, no quotes
  in_date = d_inddto, out_date = d_uddto
)
# Returns: a data frame with merged start/end per person -
# overlapping periods are reduced to the total covered period.

charlson <- charlson_score(data = lpr_diag_data, Person_ID = pnr, diagnosis_variable = c_diag)
# Returns: one row per person with any diagnosis row (the id column keeps
# its name, here pnr), with three
# Charlson variants: CCI_Quan, CCI_Christiensen, CCI_Charlson_Deyo.
# Use CCI_Christiensen. People with no diagnosis are missing: set them to 0.

# `dataReporter` - automatic data quality report ------------------------------

library(dataReporter)
# my_extract must be a data frame in R: collect() it (or a sample of it) first.
# makeDataReport() stops on a lazy table straight from read_register().
makeDataReport(my_extract) # opens report in browser

# `survival` - the foundation for survival analysis ---------------------------

library(survival)
cox <- coxph(Surv(time, event) ~ age + sex + nmi, data = cohort)
summary(cox) # hazard ratios (HR), 95% CI, p-values - pass to Publish or gtsummary for formatted output

# `MatchIt` - propensity score and exact matching -----------------------------

library(MatchIt)

m <- matchit(exposed ~ age + sex + nmi,
             data   = cohort,
             method = "nearest",   # nearest-neighbour matching
             ratio  = 1)           # 1:1

# Balance check - SMD < 0.1 is a common rule of thumb:
summary(m, standardize = TRUE)

# Matched dataset:
matched <- match.data(m)

# `kinship2` - pedigrees and kinship matrices ---------------------------------

library(kinship2)
library(dplyr) # mutate(), across(), coalesce()

# family: one row per person, with koen and the parents' pnr in pnr_father and
# pnr_mother (BEF's far_id and mor_id, see family-links.qmd).
# pedigree() stops when a parent is not a row of its own, and when a person
# has one known parent but not the other. fixParents() adds the missing parent
# rows, and a placeholder parent where only one is known. Code an unknown
# parent as "0" and tell both functions so (missid = "0").
family <- family %>%
  mutate(across(c(pnr_father, pnr_mother), ~ coalesce(.x, "0")))
ped_df <- fixParents(id = family$pnr, dadid = family$pnr_father,
                     momid = family$pnr_mother, sex = family$koen, missid = "0")

# Create pedigree:
# DST's koen variable (1 = male, 2 = female) matches kinship2's expectation directly
ped <- pedigree(id = ped_df$id, dadid = ped_df$dadid, momid = ped_df$momid,
                sex = ped_df$sex, missid = "0")

# Kinship coefficients:
km <- kinship(ped)

# Visualise family tree:
plot(ped)

