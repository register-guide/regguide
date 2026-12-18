# Extract from LPR
# From https://registerguide.org/extract-from-lpr.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Before you run the code -----------------------------------------------------

library(fastreg) # read_register
library(dplyr)   # summarise, collect

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
read_register("lpr_adm") %>%
  summarise(max_date = max(d_inddto, na.rm = TRUE)) %>%
  collect()

# head(0) %>% collect() fetches the column names with zero rows
"lprindberetningssystem" %in% names(read_register("lpr_a_kontakt") %>% head(0) %>% collect())
"lprindberetningssystem" %in% names(read_register("lpr_a_diagnose") %>% head(0) %>% collect())

# One outcome: filter on your codes -------------------------------------------

library(fastreg) # read_register - read a register by name
library(dplyr)

cohort      <- readRDS("path/to/full_cohort.rds") # your cohort: pnr + index_date
cohort_pnrs <- unique(cohort$pnr)
CODES_REGEX <- "^DE1[0-4]"   # diabetes mellitus (E10-E14) - with D-prefix

# Step 1: LPR2 somatic --------------------------------------------------------

lpr_adm  <- read_register("lpr_adm")
lpr_diag <- read_register("lpr_diag")

lpr2_dm <- lpr_adm %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%   # ONLY your cohort. OMIT this line if you want the WHOLE population
  # d_inddto is RENAMED to date_contact (see below); c_pattype and d_uddto
  # are kept for the sensitivity analyses in step 4. any_of(): not every
  # delivery has c_pattype (Understand LPR, Patient type)
  select(pnr, recnum, any_of("c_pattype"), date_contact = d_inddto, date_end = d_uddto) %>%
  inner_join(
    lpr_diag %>%                                    # diagnosis register: has recnum + ICD code, but neither pnr nor date
      semi_join(tibble(c_diagtype = c("A", "B")),   # A + B = action/secondary diagnoses; add "G" if you also want underlying conditions
                by = "c_diagtype", copy = TRUE) %>%
      filter(grepl(CODES_REGEX, c_diag)) %>%        # keep only your codes - filter BEFORE collect (D-prefix in the regex)
      select(recnum, c_diag, c_diagtype),
    by = "recnum"                                   # recnum = the key linking contact and diagnosis in LPR2
  ) %>%
  collect() %>%                                      # ONLY here is data pulled into RAM (everything above runs in the database)
  mutate(icd3 = if_else(grepl("^D", c_diag), substr(c_diag, 2, 4), NA_character_)) # strip the D-prefix: "DE11" -> "E11"; NA for ICD-8 (no D)

# LPR2 contacts that never closed ---------------------------------------------

uaf_adm  <- read_register("uaf_adm")
uaf_diag <- read_register("uaf_diag")

uaf_last_year <- uaf_adm %>%                        # the last year of the open tables (2019 in DST's files)
  summarise(last_year = max(year, na.rm = TRUE)) %>%
  collect() %>%
  pull(last_year)

lpr2_open_dm <- uaf_adm %>%
  filter(year == !!uaf_last_year) %>%               # ONLY the last year: the contacts still open when DST took its copy
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  # d_inddto = the date the contact started; d_uddto is empty, the contact
  # has not ended
  select(pnr, recnum, any_of("c_pattype"), date_contact = d_inddto, date_end = d_uddto) %>%
  inner_join(
    uaf_diag %>%
      filter(year == !!uaf_last_year,               # the same year on the diagnosis table
             grepl(CODES_REGEX, c_diag)) %>%
      semi_join(tibble(c_diagtype = c("A", "B")), by = "c_diagtype", copy = TRUE) %>%
      select(recnum, c_diag, c_diagtype),
    by = "recnum"
  ) %>%
  collect() %>%
  mutate(icd3 = substr(c_diag, 2, 4))

uaf_adm %>%
  filter(year == !!uaf_last_year) %>%
  semi_join(lpr_adm, by = c("pnr", "c_sgh", "c_afd", "c_pattype",
                            "d_inddto", "v_indtime", "v_indminut")) %>%
  count() %>%
  collect()

# Step 2: LPR3 ----------------------------------------------------------------

lpr3_k <- read_register("lpr_a_kontakt") %>%
  filter(lprindberetningssystem == "LPR3")   # keep only LPR3-system rows (avoid the LPR2 overlap)
lpr3_d <- read_register("lpr_a_diagnose") %>%
  filter(lprindberetningssystem == "LPR3")   # same column on the diagnosis table; the join key does not carry it

lpr3_dm <- lpr3_k %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  select(pnr, dw_ek_kontakt, date_contact = kont_starttidspunkt) %>%  # LPR3's date column renamed to the SAME name
  inner_join(
    lpr3_d %>%
      semi_join(tibble(diag_kode_type = c("A", "B")), by = "diag_kode_type", copy = TRUE) %>%
      filter(is.na(senere_afkraeftet) | senere_afkraeftet != "Ja",  # drop withdrawn diagnoses (LPR3 only)
             grepl(CODES_REGEX, diag_kode)) %>%
      select(dw_ek_kontakt, c_diag = diag_kode, c_diagtype = diag_kode_type),  # rename LPR3 names -> same names as LPR2
    by = "dw_ek_kontakt"                               # LPR3's contact key (NOT recnum as in LPR2)
  ) %>%
  collect() %>%
  mutate(date_contact = as.Date(date_contact),         # the LPR3 date is a datetime -> make it a plain date
         icd3 = substr(c_diag, 2, 4))

# Step 3: LPR2 psychiatric, only if you need F-codes --------------------------

# any_of(): rename the keys only if your delivery kept Sundhedsdatastyrelsen's names (v_cpr, k_recnum, v_recnum)
psyk_adm  <- read_register("t_psyk_adm")  %>%
  rename(any_of(c(pnr = "v_cpr", recnum = "k_recnum")))
psyk_diag <- read_register("t_psyk_diag") %>%
  rename(any_of(c(recnum = "v_recnum")))

lpr2_psyk_dm <- psyk_adm %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  select(pnr, recnum, any_of("c_pattype"), date_contact = d_inddto, date_end = d_uddto) %>%
  inner_join(
    psyk_diag %>%
      semi_join(tibble(c_diagtype = c("A", "B")), by = "c_diagtype", copy = TRUE) %>%
      filter(grepl(CODES_REGEX, c_diag)) %>%          # same codes as above
      select(recnum, c_diag, c_diagtype),
    by = "recnum"
  ) %>%
  collect() %>%
  mutate(icd3 = substr(c_diag, 2, 4))

# Step 4: stack the four extracts ---------------------------------------------

dm_dx <- bind_rows(
  lpr2      = lpr2_dm,
  lpr2_open = lpr2_open_dm,
  lpr2_psyk = lpr2_psyk_dm,   # drop this line if you skipped step 3
  lpr3      = lpr3_dm,
  .id = "source"              # the names above become the column source
)
# Columns: source | pnr | recnum | c_pattype | date_contact | date_end |
#          c_diag | c_diagtype | icd3 | dw_ek_kontakt
# (recnum, c_pattype and date_end are empty on LPR3 rows, dw_ek_kontakt on LPR2 rows)

dm_dx_no_open <- dm_dx %>%
  filter(source != "lpr2_open")

dm_dx_end_date <- dm_dx %>%
  mutate(date_contact = if_else(
    source %in% c("lpr2", "lpr2_psyk") & c_pattype %in% "2" & !is.na(date_end),
    date_end,       # "2" = outpatient, a course with an end date
    date_contact
  ))

codes <- c("E10", "E11", "E12", "E13", "E14")
CODES_REGEX <- paste0("^D(", paste(codes, collapse = "|"), ")")

# A piece of code shown on its own on the page, not meant to run by itself:
# lpr <- left_join(lpr_adm, lpr_diag, by = "RECNUM") %>%
#   filter(C_DIAGTYPE == "A",
#          grepl("^S72", C_DIAG)) %>%
#   group_by(PNR) %>%
#   filter(D_INDDTO == min(D_INDDTO)) %>%
#   slice(1) %>%
#   ungroup()

# `get_lpr_diagnoses()` - the whole pattern as one function -------------------

library(fastreg) # read_register - read a register by name
library(dplyr)

# Function: get_lpr_diagnoses() - reusable LPR extract -------------------------
get_lpr_diagnoses <- function(pnr_vector, icd_codes = NULL, icd8_codes = NULL,
                              diagtypes = c("A", "B"), open_contacts = TRUE) {
  # Arguments:
  #   pnr_vector : your cohort's pnr, e.g. unique(cohort$pnr)
  #   icd_codes  : optional vector of ICD-10 codes to pull, e.g. c("E11", "I50") or
  #                your own code list. Matches ICD-10 codes on the D-prefix, so both
  #                3-char ("E11" -> all E11x) and 4-char ("I700") work. ICD-8 codes
  #                (LPR2 before 1994) never match: pass them in icd8_codes.
  #   icd8_codes : optional vector of ICD-8 codes, matched from the start of c_diag
  #                (no D-prefix). These rows get icd3 = NA: match them on c_diag.
  #                icd_codes and icd8_codes both NULL = pull ALL diagnoses (run
  #                once, save, filter locally).
  #   diagtypes  : "A"=action, "B"=secondary, "G"=grundmorbus (LPR2 only)
  #   open_contacts : TRUE = also read LPR2's open contacts (uaf_adm, uaf_diag).
  #                If your delivery does not have them, the function warns and
  #                goes on without them. FALSE = do not read them.
  # read_register (fastreg) reads each register by name - not in fastreg's layout: read_parquet_dataset("E:/workdata/[projectnumber]/[your-parquet-folder]/<register>/")

  # keep_codes() applies the code filter to EACH of the four register queries
  # below, BEFORE collect(), so only the wanted rows are pulled (that's why it appears
  # four times). icd_codes and icd8_codes both NULL -> no filter (pull everything).
  keep_codes <- function(x) {
    if (is.null(icd_codes) && is.null(icd8_codes)) return(x)         # nothing given = pull everything
    patterns <- c(
      if (!is.null(icd_codes))  paste0("^D(", paste(icd_codes,  collapse = "|"), ")"), # ICD-10: D-prefix + code (3 or 4 chars)
      if (!is.null(icd8_codes)) paste0("^(",  paste(icd8_codes, collapse = "|"), ")")  # ICD-8: no prefix, e.g. "250"
    )
    pattern <- paste(patterns, collapse = "|")                        # built here, outside the query
    x %>% filter(grepl(pattern, c_diag))
  }

  # Open registers
  lpr_adm   <- read_register("lpr_adm")   # LPR2 somatic contacts
  lpr_diag  <- read_register("lpr_diag")  # LPR2 somatic diagnoses
  if (open_contacts) {
    # Not every delivery has the open-contact tables: warn and go on without them
    uaf_adm  <- tryCatch(read_register("uaf_adm"),  error = function(e) NULL)
    uaf_diag <- tryCatch(read_register("uaf_diag"), error = function(e) NULL)
    if (is.null(uaf_adm) || is.null(uaf_diag)) {
      warning("uaf_adm or uaf_diag not found, so LPR2 contacts that never closed ",
              "are left out. Set open_contacts = FALSE to drop this warning.")
      open_contacts <- FALSE
    }
  }
  if (open_contacts) {
    uaf_years <- uaf_adm %>% distinct(year) %>% collect() %>% pull(year)
    # One year value can mean the column labels the delivery, not the year, and
    # then every yearly table would be stacked (step 1 above)
    if (length(uaf_years) == 1) {
      warning("uaf_adm has a single value of year. Check that it is split by year ",
              "(Extract from LPR, step 1), or open contacts may be counted twice.")
    }
    uaf_last_year <- max(uaf_years, na.rm = TRUE)                    # last year of the open tables
  }
  # Some deliveries keep Sundhedsdatastyrelsen's names for the psychiatric keys (v_cpr, k_recnum, v_recnum).
  # any_of() renames them if they are there and does nothing if they are not.
  psyk_adm  <- read_register("t_psyk_adm") %>%
    rename(any_of(c(pnr = "v_cpr", recnum = "k_recnum")))            # LPR2 psychiatric contacts
  psyk_diag <- read_register("t_psyk_diag") %>%
    rename(any_of(c(recnum = "v_recnum")))                             # LPR2 psychiatric diagnoses
  lpr3_k    <- read_register("lpr_a_kontakt") %>%
    filter(lprindberetningssystem == "LPR3")
  lpr3_d    <- read_register("lpr_a_diagnose") %>%
    filter(lprindberetningssystem == "LPR3")                            # same filter as the contact table

  # LPR2 somatic
  lpr2_dx <- lpr_adm %>%
    semi_join(tibble(pnr = pnr_vector), by = "pnr", copy = TRUE) %>%
    select(pnr, recnum, any_of("c_pattype"), date_contact = d_inddto, date_end = d_uddto) %>% # any_of(): not every delivery has c_pattype
    inner_join(
      lpr_diag %>%
        semi_join(tibble(c_diagtype = diagtypes), by = "c_diagtype", copy = TRUE) %>% # not %in%: see above
        select(recnum, c_diag, c_diagtype),
      by = "recnum"
    ) %>%
    keep_codes() %>% # filter to icd_codes (before collect)
    collect() %>%
    mutate(icd3 = if_else(grepl("^D", c_diag), substr(c_diag, 2, 4), NA_character_)) # strip D-prefix; NA for ICD-8 (no ICD-10 code)

  # LPR2 somatic, contacts that never closed: last year of the open tables only.
  # NULL when open_contacts = FALSE; bind_rows() below skips a NULL.
  lpr2_open_dx <- NULL
  if (open_contacts) {
    lpr2_open_dx <- uaf_adm %>%
      filter(year == !!uaf_last_year) %>%
      semi_join(tibble(pnr = pnr_vector), by = "pnr", copy = TRUE) %>%
      select(pnr, recnum, any_of("c_pattype"), date_contact = d_inddto, date_end = d_uddto) %>%
      inner_join(
        uaf_diag %>%
          filter(year == !!uaf_last_year) %>%
          semi_join(tibble(c_diagtype = diagtypes), by = "c_diagtype", copy = TRUE) %>%
          select(recnum, c_diag, c_diagtype),
        by = "recnum"
      ) %>%
      keep_codes() %>% # filter to icd_codes (before collect)
      collect() %>%
      mutate(icd3 = if_else(grepl("^D", c_diag), substr(c_diag, 2, 4), NA_character_))
  }

  # LPR2 psychiatric
  lpr2_psyk_dx <- psyk_adm %>%
    semi_join(tibble(pnr = pnr_vector), by = "pnr", copy = TRUE) %>%
    select(pnr, recnum, any_of("c_pattype"), date_contact = d_inddto, date_end = d_uddto) %>% # any_of(): not every delivery has c_pattype
    inner_join(
      psyk_diag %>%
        semi_join(tibble(c_diagtype = diagtypes), by = "c_diagtype", copy = TRUE) %>%
        select(recnum, c_diag, c_diagtype),
      by = "recnum"
    ) %>%
    keep_codes() %>% # filter to icd_codes (before collect)
    collect() %>%
    mutate(icd3 = if_else(grepl("^D", c_diag), substr(c_diag, 2, 4), NA_character_))

  # LPR3
  lpr3_dx <- lpr3_k %>%
    semi_join(tibble(pnr = pnr_vector), by = "pnr", copy = TRUE) %>%
    select(pnr, dw_ek_kontakt, date_contact = kont_starttidspunkt) %>%
    inner_join(
      lpr3_d %>%
        semi_join(tibble(diag_kode_type = diagtypes), by = "diag_kode_type", copy = TRUE) %>%
        filter(is.na(senere_afkraeftet) | senere_afkraeftet != "Ja") %>%
        select(dw_ek_kontakt, c_diag = diag_kode, c_diagtype = diag_kode_type),
      by = "dw_ek_kontakt"
    ) %>%
    keep_codes() %>% # filter to icd_codes (before collect)
    collect() %>%
    mutate(date_contact = as.Date(date_contact),               # datetime → date
           icd3 = substr(c_diag, 2, 4))                       # LPR3 is ICD-10 only

  # combine the four sources; source, c_pattype and date_end are for the
  # sensitivity analyses on the LPR2 diagnosis date (step 4 above)
  bind_rows(lpr2 = lpr2_dx, lpr2_open = lpr2_open_dx,
            lpr2_psyk = lpr2_psyk_dx, lpr3 = lpr3_dx, .id = "source") %>%
    # drop the join keys (recnum, dw_ek_kontakt)
    select(source, pnr, any_of("c_pattype"), date_contact, date_end, c_diag, c_diagtype, icd3)
}

cohort      <- readRDS("path/to/full_cohort.rds") # your cohort: pnr + index_date, as in the Setup
cohort_pnrs <- unique(cohort$pnr)

# all_dx: every A and B diagnosis for the cohort (no icd_codes = no filter on codes)
all_dx <- get_lpr_diagnoses(
  pnr_vector    = cohort_pnrs,
  diagtypes     = c("A", "B")    # A=action, B=secondary. To also include grundmorbus, add "G" (LPR2 only): c("A", "B", "G")
)
# Returns: source | pnr | c_pattype | date_contact | date_end | c_diag | c_diagtype | icd3

saveRDS(all_dx, "path/to/all_dx.rds") # later scripts reuse it instead of querying LPR again

# From `all_dx` to one outcome: first event per person ------------------------

library(dplyr) # filter, inner_join, group_by, arrange, slice, left_join

CODES_REGEX <- "^D(S720|S721|S722)" # hip fracture (example study): ICD-10 S72.0-S72.2 - change to your outcome
# How to read the pattern "^D(S720|S721|S722)":
#   ^                 = "starts with"
#   D                 = the letter D (LPR writes every ICD-10 code with a D in front)
#   (S720|S721|S722)  = followed by one of the codes in the brackets; | means "or"
# So: keep the diagnoses whose c_diag starts with DS720, DS721 or DS722.
# Only the start is checked, so a longer code such as DS720A counts too.

outcome <- all_dx %>%
  # 1. Keep only the diagnoses that count as your outcome. Match on c_diag, not on
  #    icd3: icd3 is only the first 3 characters ("S72" = every femur fracture).
  filter(grepl(CODES_REGEX, c_diag)) %>%

  # 2. Attach each person's index_date. inner_join also DROPS anyone who is not
  #    in the cohort, so this filters and adds a column in one step.
  inner_join(cohort %>% select(pnr, index_date), by = "pnr",
             relationship = "many-to-many") %>% # a pnr can have several diagnoses AND several index dates

  # 3. Keep only contacts AFTER index. This is what makes it an outcome rather
  #    than pre-existing disease. For a baseline covariate use < instead
  #    (strictly before index, see plan-your-study.qmd#baseline-before-index).
  filter(date_contact > index_date) %>%

  # 4. Reduce to the FIRST event per person and index date (a person matched
  #    with replacement is in the cohort once per index date):
  group_by(pnr, index_date) %>%  #    handle each person and index date separately
  arrange(date_contact) %>%      #    oldest contact first
  slice(1) %>%                   #    keep row 1 of each person = earliest contact
  ungroup() %>%                  #    remove the grouping again (see note below)

  # 5. Rename the surviving date to something that says what it is
  select(pnr, index_date, event_date = date_contact)

# Back onto the full cohort. left_join keeps EVERYONE, so people with no
# diagnosis get NA in event_date - that is the correct value for "no event",
# and they are censored at end of follow-up rather than dropped.
result <- cohort %>%
  distinct(pnr, index_date) %>%   # one row per person and index date
  left_join(outcome, by = c("pnr", "index_date"))

# Outcomes (outcomes.qmd) saves this table as extract_hip_fracture.rds, the file
# Joins reads. Save another outcome under its own name, e.g. extract_<outcome>.rds.

# Install fiktive for the first time:
# install.packages("remotes"); remotes::install_github("register-guide/fiktive")

library(fiktive)    # synthetic DST register data
library(dplyr)      # filter, select, mutate, inner_join, bind_rows
library(arrow)      # open_dataset, write_parquet

# Preparation: generate synthetic data (run only once) -------------------------
# One call, same n / window / seed as the Practice run page. Child tables only join their
# parent when they share that population. LPR2 somatic contacts stop around
# 2019-03 and lpr_a_diagnose starts in 2019, so the window covers both.
schema <- load_registers_schema()
pop <- generate_background_population(n = 60, seed = 1, schema = schema)
tables <- generate_registers(
  registers = c("lpr_adm", "lpr_diag", "lpr_a_kontakt", "lpr_a_diagnose"),
  population = pop,
  schema = schema,
  from = as.Date("2015-01-01"),
  to = as.Date("2020-12-31"),
  seed = 1
)

dir.create("synth_data/lpr_adm",        recursive = TRUE, showWarnings = FALSE)
dir.create("synth_data/lpr_diag",       recursive = TRUE, showWarnings = FALSE)
dir.create("synth_data/lpr_a_kontakt",  recursive = TRUE, showWarnings = FALSE)
dir.create("synth_data/lpr_a_diagnose", recursive = TRUE, showWarnings = FALSE)
write_parquet(tables$lpr_adm,        "synth_data/lpr_adm/lpr_adm.parquet")
write_parquet(tables$lpr_diag,       "synth_data/lpr_diag/lpr_diag.parquet")
write_parquet(tables$lpr_a_kontakt,  "synth_data/lpr_a_kontakt/lpr_a_kontakt.parquet")
write_parquet(tables$lpr_a_diagnose, "synth_data/lpr_a_diagnose/lpr_a_diagnose.parquet")

# Extract CVD diagnoses (step 1 and step 2 above) ------------------------------
# The ICD codes we are looking for - change these to your own outcome
CVD_CODES <- c("I20", "I21", "I22", "I23", "I24", "I25")   # ischaemic heart disease

# LPR2 somatic (up to March 2019) ----------------------------------------------
lpr_adm  <- open_dataset("synth_data/lpr_adm/")  # LPR2 contact table - synthetic
lpr_diag <- open_dataset("synth_data/lpr_diag/") # LPR2 diagnosis table - synthetic

lpr2_cvd <- lpr_adm %>%
  select(pnr, recnum, date_contact = d_inddto) %>%           # select only necessary columns
  inner_join(
    lpr_diag %>%
      filter(c_diagtype %in% c("A", "B"),                    # only action and secondary diagnoses (%in% on text works on arrow; on read_register() use semi_join, see above)
             substr(c_diag, 2, 4) %in% !!CVD_CODES) %>%       # !! puts the local R vector into the query
      select(recnum, c_diag),                    # only join key and diagnosis code
    by = "recnum"                                             # join key in LPR2
  ) %>%
  collect() %>%                                              # HERE data is fetched into R
  mutate(icd3 = substr(c_diag, 2, 4))                        # save cleaned code as new column

# LPR3 (February/March 2019 and onwards) ---------------------------------------
lpr3_k <- open_dataset("synth_data/lpr_a_kontakt/") %>%  # LPR3 contact table - synthetic
  filter(lprindberetningssystem == "LPR3")                # keep only LPR3-system rows, as in step 2
lpr3_d <- open_dataset("synth_data/lpr_a_diagnose/") %>% # LPR3 diagnosis table - synthetic
  filter(lprindberetningssystem == "LPR3")

lpr3_cvd <- lpr3_k %>%
  select(pnr, dw_ek_kontakt, date_contact = kont_starttidspunkt) %>%   # dw_ek_kontakt is join key to lpr_a_diagnose
  inner_join(
    lpr3_d %>%
      filter(diag_kode_type %in% c("A", "B"),
             is.na(senere_afkraeftet) | senere_afkraeftet != "Ja",  # exclude retracted diagnoses; on this fixture the synthetic flag is never "Ja", so the filter removes nothing
             substr(diag_kode, 2, 4) %in% !!CVD_CODES) %>%   # !! puts the local R vector into the query
      select(dw_ek_kontakt, c_diag = diag_kode),             # rename to c_diag for consistency with LPR2
    by = "dw_ek_kontakt"                                     # join key in LPR3
  ) %>%
  collect() %>%                                              # fetch into R
  mutate(
    date_contact = as.Date(date_contact),                    # datetime → date
    icd3         = substr(c_diag, 2, 4)                      # strip D-prefix: "DI21" → "I21"
  )

# Combine and save -------------------------------------------------------------
all_cvd <- bind_rows(lpr2_cvd, lpr3_cvd)                   # stack LPR2 and LPR3

nrow(all_cvd)                                               # check: number of diagnosis rows
length(unique(all_cvd$pnr))                                 # check: number of unique individuals
table(all_cvd$icd3)                                         # distribution across codes

saveRDS(all_cvd, "synth_data/extract_cvd.rds")            # on DST: your project's datasets/ folder

# From event log to one row per person ----------------------------------------

library(dplyr)
library(stringr)
library(tidyr) # replace_na

# 1. Build your flags (one expression per variable)
diagnosis_flags <- all_dx %>%
  inner_join(cohort %>% distinct(pnr, index_date), by = "pnr",
             relationship = "many-to-many") %>% # attach index_date (every index date the person has); a pnr can have several diagnoses AND several index dates
  filter(date_contact < index_date) %>% # before index only (baseline covariate)
  mutate(
    # icd3 is NA for ICD-8 rows (before 1994): add an ICD-8 pattern on c_diag if your lookback reaches that far
    dx_diabetes = icd3 %in% c("E10", "E11", "E12", "E13", "E14"), # diabetes mellitus, as in the Setup
    dx_copd = str_detect(c_diag, "^DJ4[1-4]"),
    dx_heart_failure = str_detect(c_diag, "^DI50")
  )

# 2. Collapse to one row per person and index date: any() = at least one in that window?
#    index_date is in the grouping because the window "before index" is
#    different for each index date the person has.
diagnosis_flags_collapsed <- diagnosis_flags %>%
  group_by(pnr, index_date) %>%
  summarise(across(starts_with("dx_"), ~ as.integer(any(.))), .groups = "drop")

# 3. Merge onto the cohort; people with no diagnosis get NA -> set to 0
cohort_diagnoses <- cohort %>%
  left_join(diagnosis_flags_collapsed, by = c("pnr", "index_date")) %>%
  mutate(across(starts_with("dx_"), ~ replace_na(., 0)))

