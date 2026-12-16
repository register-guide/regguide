# Build your study population
# From https://registerguide.org/build-study-population.html, guide version 2026-12-16 (ce8b8a99)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Step 1: the person table, migrations and residence ---------------------------
library(fastreg)   # read_register()
library(dplyr)     # the verbs are translated to SQL and run in DuckDB
library(lubridate) # interval(), time_length() - exact age in years

# 1.1 The person table: one row per person (lazy - nothing is read in yet) -----
# BEF can correct a birth date (or sex) between snapshots, so take each person's
# latest snapshot, which holds the corrected value. This is not the status on a
# date (that rule is in DST pitfalls 5): birth date and sex do not depend on one.
# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
dod <- read_register("dod") %>%
  select(pnr, death_date = doddato)

persons <- read_register("bef") %>%
  group_by(pnr) %>%
  slice_max(referencetid, n = 1, with_ties = FALSE) %>%   # latest snapshot per person
  ungroup() %>%
  select(pnr, foed_dag, koen) %>%
  left_join(dod, by = "pnr")                               # NA = no registered death

# 1.2 All migration events: one row per immigration ("I") or emigration ("U") --
migrations <- read_register("vnds") %>%
  select(pnr, indud_kode, haend_dato)

# 1.3 Residence spells: one row per period of residence in Denmark --------------
# A spell starts at birth or at an immigration and ends at the next migration
# event (NA = no later event: still resident). A person whose first event is an
# immigration was born abroad, so they get no spell from birth.
# Only the people in 'pnrs' are fetched: pass the pnr's you need.
# join_by(closest()) needs dplyr 1.1.0 or newer.
residence_spells <- function(pnrs, persons, migrations) {
  ids <- tibble(pnr = unique(pnrs))
  people <- persons %>%
    semi_join(ids, by = "pnr", copy = TRUE) %>%   # copy = TRUE sends ids into DuckDB
    select(pnr, foed_dag) %>%
    collect() %>%
    mutate(foed_dag = as.Date(foed_dag))
  events <- migrations %>%
    semi_join(ids, by = "pnr", copy = TRUE) %>%
    distinct(pnr, indud_kode, haend_dato) %>%     # VNDS has duplicate events: one row per event
    collect()

  # Born abroad = the first migration event is an immigration
  born_abroad <- events %>%
    group_by(pnr) %>%
    slice_min(haend_dato, n = 1, with_ties = FALSE) %>%   # each person's first event
    ungroup() %>%
    filter(indud_kode == "I")

  bind_rows(
    people %>%
      anti_join(born_abroad, by = "pnr") %>%
      select(pnr, spell_start = foed_dag),                      # from birth
    events %>%
      filter(indud_kode == "I") %>%
      select(pnr, spell_start = haend_dato)                     # from each immigration
  ) %>%
    left_join(events %>% distinct(pnr, spell_end = haend_dato),       # distinct: two events on one date give one end
              join_by(pnr, closest(spell_start < spell_end)))   # the next migration event after the start
}

# 1.4 Eligible on a given date --------------------------------------------------
# dates: one row per person and date, with the columns pnr and index_date.
# Adds date of birth, sex and date of death, and on that date: age, alive,
# resident (inside a residence spell) and years of continuous residence.
# An event ON the date counts: an emigration on the index date means not resident.
eligible_on <- function(dates, persons, migrations) {
  people <- persons %>%
    semi_join(dates %>% distinct(pnr), by = "pnr", copy = TRUE) %>%
    collect() %>%
    mutate(foed_dag = as.Date(foed_dag), death_date = as.Date(death_date))
  spells <- residence_spells(dates$pnr, persons, migrations) %>%
    mutate(spell_end = coalesce(spell_end, as.Date("9999-12-31")))   # open spell = no end

  dates %>%
    left_join(people, by = "pnr") %>%
    left_join(spells, join_by(pnr, index_date >= spell_start, index_date < spell_end)) %>%   # the spell the date falls in
    mutate(
      # Exact years, calendar-based: 18.0 on the 18th birthday. Days / 365.25
      # is fine for a continuous covariate in a model, but at a cutoff such as
      # age_at_index >= 18 it can give 17.9986 on the birthday (four 29 Februaries
      # in the 18 years) and drop that person.
      age_at_index   = time_length(interval(foed_dag, index_date), "years"),
      alive          = is.na(death_date) | death_date > index_date,
      resident       = !is.na(spell_start),                            # no spell on the date = not resident
      years_resident = time_length(interval(spell_start, index_date), "years")   # continuous residence, same reason; NA if not resident
    ) %>%
    select(-spell_start, -spell_end)
}

# 1.2 with the registers that replaced VNDS -------------------------------------
migrations <- read_register("vnds_hist") %>%                 # 1973-2004, same columns as the old VNDS
  select(pnr, indud_kode, haend_dato) %>%
  union_all(read_register("vnds_ind") %>%                     # immigrations from 2005
              transmute(pnr, indud_kode = "I", haend_dato)) %>%
  union_all(read_register("vnds_ud") %>%                      # emigrations from 2005
              transmute(pnr, indud_kode = "U", haend_dato))

check_pnrs <- migrations %>% count(pnr) %>% filter(n >= 3) %>% head(5) %>% collect() %>% pull(pnr)
migrations %>% semi_join(tibble(pnr = check_pnrs), by = "pnr", copy = TRUE) %>% collect() %>% arrange(pnr, haend_dato)
residence_spells(check_pnrs, persons, migrations) %>% arrange(pnr, spell_start)

# Tab "Example A: surgery or procedure (SKS codes)" on the page
# Step 2A: identify the exposed via SKS codes ----------------------------------
library(fastreg) # read_register - read a register by name
library(dplyr)   # filter, select, group_by, slice, ungroup, bind_rows, mutate
# not in fastreg's layout: read_parquet_dataset("E:/workdata/[projectnumber]/[your-parquet-folder]/<register>/") for each register

# Adapt these codes to your study
# Code texts from the SKS browser (medinfo.dk/sks/brows.php). Check the validity
# dates for your study period in SKS: KJDF40/KJDF41 are not in the 2005 edition of the
# SKS operation classification, so they cannot catch sleeve operations before
# they were introduced.
RYGB     <- c("KJDF10", "KJDF11") # "Gastric bypass", "Laparoskopisk gastric bypass"
SG       <- c("KJDF40", "KJDF41") # "Sleeve gastrektomi", "Laparoskopisk sleeve gastrektomi"
# KJDF96/KJDF97 are "Anden (laparoskopisk) volumenindskrænkende operation på
# mavesæk" (other volume-reducing stomach operation), not sleeve codes as such.
# Add them only if "other" belongs in your exposure definition.
BS_CODES <- c(RYGB, SG)           # combined vector

# 2A.1 LPR2: procedures 1996 to 31 March 2019 ----------------------------------
lpr_sksopr <- read_register("lpr_sksopr")
lpr_adm    <- read_register("lpr_adm")

exp_lpr2 <- lpr_sksopr %>%
  semi_join(tibble(c_opr = BS_CODES), by = "c_opr", copy = TRUE) %>% # only bariatric procedures (not filter(%in%): see Extract from LPR)
  select(recnum, sks_code = c_opr, index_date = d_odto) %>% # the operation's own date, not the admission date
  inner_join(
    lpr_adm %>% select(pnr, recnum),                        # attach pnr; recnum is the join key
    by = "recnum"
  ) %>%
  collect()

# 2A.2 LPR3: procedures from 2019 onwards --------------------------------------
# LPR_A also holds LPR1, LPR2 and MiniPas rows (DST's remark on the table), so
# both tables get the same filter as on Procedures. The filter can also drop
# real contacts: read the pitfall on lpr_a not being pure LPR3
# (dst-pitfalls.qmd#lpr-a-not-pure-lpr3) first.
proc <- read_register("lpr_a_procregistrering") %>%
  filter(lprindberetningssystem == "LPR3")
lpr_a_k  <- read_register("lpr_a_kontakt") %>%
  filter(lprindberetningssystem == "LPR3")

exp_lpr3 <- proc %>%
  semi_join(tibble(proc_kode = BS_CODES), by = "proc_kode", copy = TRUE) %>% # only bariatric procedures
  select(dw_ek_kontakt, sks_code = proc_kode,
         index_date = proc_starttidspunkt) %>%              # the procedure's own time, not the contact start
  inner_join(
    lpr_a_k %>% select(pnr, dw_ek_kontakt),                 # dw_ek_kontakt joins to the contact
    by = "dw_ek_kontakt"
  ) %>%
  collect() %>%
  mutate(index_date = as.Date(index_date))                  # datetime → date

# 2A.3 Combine and take one procedure per person (the first) -------------------
exposure_events <- bind_rows(exp_lpr2, exp_lpr3)           # every bariatric procedure, LPR2 and LPR3
saveRDS(exposure_events, "path/to/exposure_events.rds")   # Comparison cohort reads every event, not only the first

# The result is called "exposed" - only the exposed group, NOT the full cohort yet
exposed <- exposure_events %>%
  group_by(pnr) %>%                                        # group per person
  arrange(index_date, sks_code) %>%                         # oldest date first; sks_code decides a same-day tie, so every run keeps the same code
  slice(1) %>%                                              # one procedure per person (the first)
  ungroup() %>%                                             # release grouping (see Collapse and reshape)
  mutate(exposed = 1L)                                      # mark as exposed (1 = yes)

nrow(exposed)                                              # number of unique operated individuals

# Alternative (tab "Example B: hospital diagnosis (ICD-10 codes)" on the page): use it instead of the code above if it fits your project
# # Step 2B: identify the exposed via ICD diagnosis ------------------------------
# # Same LPR pattern as in Extract from LPR, but without the semi_join() on the
# # cohort's pnr's, as the cohort does not yet exist. You query the full
# # population to identify the exposed.
# lpr_diag <- read_register("lpr_diag")
# lpr_adm  <- read_register("lpr_adm")
#
# exposure_events <- lpr_adm %>%
#   inner_join(
#     lpr_diag %>%
#       semi_join(tibble(c_diagtype = c("A", "B")), by = "c_diagtype", copy = TRUE) %>%
#       filter(substr(c_diag, 2, 4) == "E11") %>%             # T2D: "DE11" → strip D-prefix
#       select(recnum, c_diag),
#     by = "recnum"
#   ) %>%
#   select(pnr, index_date = d_inddto) %>%
#   collect()                                                 # every T2D contact
# saveRDS(exposure_events, "path/to/exposure_events.rds")   # Comparison cohort reads every event, not only the first
#
# exposed <- exposure_events %>%
#   group_by(pnr) %>%
#   arrange(index_date) %>%
#   slice(1) %>%                                              # first diagnosis per person
#   ungroup() %>%
#   mutate(exposed = 1L)

# Step 3: exclude prevalent cases ----------------------------------------------
OUTCOME_CODES <- c("S720", "S721", "S722")   # hip fracture (example study): ICD-10 S72.0-S72.2 - ICD-10 for your outcome, adapt

# diagnoses = every contact with an outcome code, for EVERYONE in BEF (not only
# the exposed), so the same table can be reused for the comparison pool later.
# get_lpr_diagnoses() is the helper from the page Extract from LPR: define it first.
all_pnrs <- persons %>%            # the person table from Step 1 (one row per person, still lazy)
  select(pnr) %>%
  collect() %>%
  pull(pnr)                        # vector with every pnr in BEF
# Millions of pnr's are copied into DuckDB for each register the helper reads,
# so this step can take a while. It runs once: the result is saved below.

diagnoses <- get_lpr_diagnoses(
  pnr_vector = all_pnrs,           # everyone, not only the exposed
  icd_codes  = OUTCOME_CODES       # only the outcome codes are fetched
)
# Columns: source | pnr | c_pattype | date_contact | date_end | c_diag | c_diagtype | icd3
saveRDS(diagnoses, "path/to/outcome_diagnoses.rds") # Comparison cohort and Case-control read it
# With contacts for everyone in BEF, this is usually the largest file the cohort
# pages save, and readRDS() loads all of it into RAM. If it is too big for that,
# save it as Parquet instead (good-coding-practice.qmd#mind-your-ram).

# We make our OWN function (a reusable block of code). It takes three arguments:
#   diagnoses = your LPR diagnosis extract (columns: pnr, date_contact, c_diag)
#   codes     = the ICD codes that define your outcome (here OUTCOME_CODES)
#   cohort    = the group to check, with pnr + index_date
# It returns the rows (pnr + index_date) with the outcome ON or BEFORE that
# index date. pnr + index_date, not pnr alone: the check is relative to the
# index date (see the rule on Assemble and prepare the dataset).
prior_outcomes <- function(diagnoses, codes, cohort) {
  # c("S720", "S721", "S722") -> "^D(S720|S721|S722)": starts with D, then one of
  # the codes ("|" means "or"). Match on c_diag, not icd3: icd3 is only 3
  # characters. See Extract from LPR, "Match on c_diag".
  pattern <- paste0("^D(", paste(codes, collapse = "|"), ")")
  diagnoses %>%
    filter(grepl(pattern, c_diag)) %>%
    inner_join(cohort %>% select(pnr, index_date), by = "pnr",
               relationship = "many-to-many") %>%                   # attach each row's index date
    filter(date_contact <= index_date) %>%                           # contacts ON or BEFORE index
    distinct(pnr, index_date)                                        # one row per person and index date
}

prevalent <- prior_outcomes(diagnoses, OUTCOME_CODES, exposed)

n_before <- nrow(exposed)                     # nrow() = number of rows (here: number of persons)
exposed <- exposed %>%
  anti_join(prevalent, by = c("pnr", "index_date"))   # keep only those WITHOUT a prevalent outcome

# cat() simply prints a readable line in the console so you can follow the attrition.
cat("After prevalence exclusion:", nrow(exposed),
    "| excluded:", n_before - nrow(exposed), "\n")
# If the message is only for yourself, you can settle for:  nrow(exposed)   # number remaining

stopifnot(n_distinct(exposed$pnr) == nrow(exposed))   # check: one row per person

# Step 4: inclusion criteria on each person's own index date -------------------
n_before <- nrow(exposed)
exposed <- exposed %>%
  eligible_on(persons, migrations) %>%   # adds foed_dag, koen, death_date, age_at_index, alive, resident, years_resident
  filter(alive, resident) %>%            # alive and resident in Denmark ON the index date
  filter(age_at_index >= 18) %>%         # e.g. adults only - adapt
  filter(years_resident >= 5)            # 5 years CONTINUOUS residence - adapt, see below the code
cat("After inclusion criteria:", nrow(exposed),
    "| excluded:", n_before - nrow(exposed), "\n")

stopifnot(n_distinct(exposed$pnr) == nrow(exposed))   # check: one row per person

saveRDS(exposed, "path/to/exposed.rds") # Comparison cohort starts from this file

# No comparison group: save the cohort file the later pages read ---------------
library(dplyr) # mutate, case_when, select

cohort <- exposed %>%
  mutate(sex = case_when(koen == 1 ~ "Male", koen == 2 ~ "Female")) %>%   # 1 = male, 2 = female; 9 (not stated) becomes NA
  select(pnr, index_date, exposed, sex, foed_dag)

stopifnot(n_distinct(cohort$pnr) == nrow(cohort)) # check: one row per person

saveRDS(cohort, "path/to/full_cohort.rds")

