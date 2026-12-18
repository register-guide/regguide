# NMI - Nordic Multimorbidity Index
# From https://registerguide.org/nmi.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/full_cohort.rds
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# 1. EXTRACT diagnoses and prescriptions ---------------------------------------
library(dplyr)

cohort <- readRDS("path/to/full_cohort.rds") # your cohort: pnr + index_date

# NMI diagnosis codes (3-char ICD, no D-prefix).
# paste0("C", 76:80) makes "C76".."C80" - glues the letter onto each number
# in the range, so we don't type every code by hand.
nmi_icd <- c(
  "B18", # chronic viral hepatitis
  "C34", # lung cancer
  "C50", # breast cancer
  "C61", # prostate cancer
  "C67", # bladder cancer
  # NMI predictor "tumour of brain or meninges" (only the subcodes below score, see the computation):
  "C70", # cancer of the meninges
  "C71", # brain cancer
  "C75", # cancer of other endocrine glands (only C751-753 score)
  "D32", # benign meningeal tumour
  "D33", # benign brain/nervous-system tumour (only D330-332)
  "D35", # benign endocrine-gland tumour (only D352-354)
  "D42", # meningeal tumour, uncertain behaviour
  "D43", # brain/nervous-system tumour, uncertain behaviour (only D430-432)
  "D44", # endocrine-gland tumour, uncertain behaviour (only D443-445)
  paste0("C", 76:80), # secondary/metastatic and ill-defined cancer (C76-C80)
  paste0("C", 91:95), # leukaemia (C91-C95)
  paste0("D", 50:64), # anaemias (D50-D64)
  "E11", # type 2 diabetes
  "E86", # volume depletion (dehydration)
  paste0("F0", 0:3), # dementia (F00-F03, scores together with G30)
  "G30", # Alzheimer's disease (dementia)
  "F10", # alcohol use disorder
  "F17", # tobacco/nicotine use disorder
  paste0("G", 20:22), # Parkinson's disease and parkinsonism (G20-G22)
  "G35", # multiple sclerosis
  "G40", # epilepsy (G40-G41)
  "G41", # status epilepticus (epilepsy predictor)
  # NMI predictor "aortic and mitral valve disease" (I05/I06/I34/I35):
  "I05", # rheumatic mitral valve disease
  "I06", # rheumatic aortic valve disease
  "I34", # non-rheumatic mitral valve disorder
  "I35", # non-rheumatic aortic valve disorder
  # NMI predictor "heart failure" (only subcodes I110/I13[02]/I42[06789]/I50 score):
  "I11", # hypertensive heart disease (only I110)
  "I13", # hypertensive heart and kidney disease (only I130/I132)
  "I42", # cardiomyopathy (only I420/I426-429)
  "I50", # heart failure
  paste0("I", 60:69), # cerebrovascular disease / stroke (I60-I69)
  # NMI predictor "atherosclerosis / peripheral arterial disease" (I70/I73/I74/I77):
  "I70", # atherosclerosis
  "I73", # peripheral vascular disease
  "I74", # arterial embolism and thrombosis
  "I77", # other arterial disorders
  "I71", # aortic aneurysm and dissection (I71-I72)
  "I72", # other aneurysm (aneurysm predictor)
  paste0("J1", 2:8), # pneumonia (J12-J18)
  # NMI predictor "chronic lower respiratory disease" (J41-44, J47, J961/J969):
  "J41", # simple chronic bronchitis
  "J42", # unspecified chronic bronchitis
  "J43", # emphysema
  "J44", # COPD (chronic obstructive pulmonary disease)
  "J47", # bronchiectasis
  "J96", # respiratory failure (only J961/J969)
  "J84", # other interstitial lung disease
  paste0("K0", c(2, 3, 4, 5, 6, 8)), # dental and periodontal disease (K02-K06, K08)
  # NMI predictor "alcoholic liver disease" (K70/K72/K74/K766/K767):
  "K70", # alcoholic liver disease
  "K72", # hepatic failure
  "K74", # fibrosis and cirrhosis of the liver
  "K76", # other liver disease (only K766/K767)
  "L89", # pressure ulcer
  "N18", # chronic kidney disease (N18-N19)
  "N19" # unspecified kidney failure
)

# Extract with get_lpr_diagnoses() from Extract from LPR (or its step-by-step code).
# get_lpr_diagnoses() is not a package function: run its definition first
# (Extract from LPR, "the whole pattern as one function"), or the next line stops with
# 'could not find function'.
nmi_diagnoses <- get_lpr_diagnoses(
  pnr_vector = unique(cohort$pnr), # all the cohort's pnr
  icd_codes = nmi_icd, # only NMI codes are collected
  diagtypes = c("A", "B") # action (A) and secondary (B) diagnoses, as in the article; report any other types you add
)
stopifnot(nrow(nmi_diagnoses) > 0) # catch an empty extraction here, not three steps later
saveRDS(nmi_diagnoses, "path/to/nmi_diagnoses.rds") # columns: source, pnr, c_pattype, date_contact, date_end, c_diag, c_diagtype, icd3

library(fastreg) # read_register()
library(dplyr)

# NMI drug classes (ATC) as one regex. Each class:
#   A06A       laxatives
#   A07DA      antipropulsives (antidiarrhoeals)
#   A10A       insulins and analogues
#   B01AC      antiplatelet drugs
#   B03A       iron preparations
#   C01AA      digitalis glycosides (digoxin)
#   C03C       loop (high-ceiling) diuretics
#   C03EB      loop + potassium-sparing diuretics
#   C03DA      aldosterone antagonists (e.g. spironolactone)
#   C09C/C09D  angiotensin II receptor blockers (ARBs), plain and combinations
#   C10AA      statins
#   H02AB      systemic glucocorticoids
#   J01C       penicillins (beta-lactam antibacterials)
#   N02A       opioids
#   N02BE      anilides (paracetamol)
#   N05BA      benzodiazepine anxiolytics
#   N05CD/CF   benzodiazepine and related hypnotics (z-drugs)
#   N05AA-AL   antipsychotics
#   N05AX      other antipsychotics
#   N06A       antidepressants
#   N06D       anti-dementia drugs
#   N07BC      drugs used in opioid dependence
#   R03AC02-05 short-acting inhaled beta-2 agonists
#   R03BB04-07 long-acting inhaled anti-muscarinics (anticholinergics)
nmi_atc <- "^(A06A|A07DA|A10A|B01AC|B03A|C01AA|C03C|C03EB|C03DA|C09[CD]|C10AA|H02AB|J01C|N02A|N02BE|N05BA|N05C[DF]|N05A[A-L]|N05AX|N06A|N06D|N07BC|R03AC0[2-5]|R03BB0[4-7])"

# One row per (pnr, index_date), with the 6-month window already attached -
# this table is the size of your cohort, not the register. If your cohort
# has repeated pnr (e.g. matched with replacement), each occurrence gets its
# own row and its own window here - that is what keeps them apart correctly.
rx_keys <- cohort %>%
  mutate(window_start = index_date - 180L,
         window_end   = index_date - 1L)

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
nmi_lmdb <- read_register("lmdb") %>% # not in fastreg's layout: read_parquet_dataset("path/to/lmdb/")
  select(pnr, eksd, atc) %>%
  # Coarse filter first (cheap): narrow to the union of every window in the
  # cohort, before the join - !! injects a single computed value, not a column
  filter(eksd >= !!min(rx_keys$window_start),
         eksd <= !!max(rx_keys$window_end)) %>%
  # copy = TRUE sends the small rx_keys table into the database, so the join
  # runs there, not in R - see semi_join() in the function guide for the same trick
  inner_join(rx_keys, by = "pnr", copy = TRUE) %>%
  # Precise filter (correctness): each row against its OWN window, not the global one
  filter(eksd >= window_start, eksd <= window_end) %>%
  filter(grepl(nmi_atc, atc)) %>% # keep only NMI's drug classes - still before collect()
  select(pnr, index_date, eksd, atc) %>%
  collect() %>%
  mutate(eksd = as.Date(eksd))

stopifnot(nrow(nmi_lmdb) > 0) # catch an empty extraction here, not three steps later
stopifnot(all(nmi_lmdb$eksd < nmi_lmdb$index_date &
              nmi_lmdb$eksd >= nmi_lmdb$index_date - 180))

saveRDS(nmi_lmdb, "path/to/nmi_lmdb.rds") # pnr, index_date, eksd, atc - already windowed

# 2. COMPUTE the NMI score -----------------------------------------------------
library(dplyr)
library(stringr)
library(lubridate)
library(tidyr)

# 2.0 Load data ----------------------------------------------------------------
cohort <- readRDS("path/to/full_cohort.rds")   # pnr, index_date
dx_raw <- readRDS("path/to/nmi_diagnoses.rds")  # from get_lpr_diagnoses(): pnr, date_contact, c_diag
rx_raw <- readRDS("path/to/nmi_lmdb.rds")       # from the windowed LMDB extraction: pnr, index_date, eksd, atc - already windowed

# 2.1 Diagnoses: 5-year lookback before index (Stata: 1825 days) ---------------
# Four steps, one at a time - we keep reassigning dx all the way through.

# 2.1.1 Attach the index date to each diagnosis (inner join, so only cohort members are kept)
dx <- dx_raw %>%
  inner_join(cohort %>% select(pnr, index_date), by = "pnr",
             relationship = "many-to-many") # a pnr can have several diagnoses AND several index dates

# 2.1.2 Keep only diagnoses inside the 5-year window before index
dx <- dx %>%
  filter(date_contact >= index_date - days(1825),  # 1825 days = 5 years before index (date_contact = d_inddto in LPR2 / kont_starttidspunkt in LPR3, renamed in Extract from LPR)
         date_contact <= index_date - days(1))      # up to the day before index (not index day itself)

# 2.1.3 Set one TRUE/FALSE flag per NMI predictor (str_detect() matches c_diag with D-prefix against the predictor's ICD codes)
dx <- dx %>%
  mutate(
    dx_B18      = str_detect(c_diag, "^DB18"),
    dx_C34      = str_detect(c_diag, "^DC34"),
    dx_C50      = str_detect(c_diag, "^DC50"),
    dx_C61      = str_detect(c_diag, "^DC61"),
    dx_C67      = str_detect(c_diag, "^DC67"),
    dx_C70_D432 = str_detect(c_diag, "^DC7[01]|^DC75[1-3]|^DD32|^DD33[0-2]|^DD35[2-4]|^DD42|^DD43[0-2]|^DD44[3-5]"),
    dx_C76_C80  = str_detect(c_diag, "^DC7[6-9]|^DC80"),
    dx_C91_C95  = str_detect(c_diag, "^DC9[1-5]"),
    dx_D50_D64  = str_detect(c_diag, "^DD5[0-9]|^DD6[0-4]"),
    dx_E11      = str_detect(c_diag, "^DE11"),
    dx_E86      = str_detect(c_diag, "^DE86"),
    dx_F00_G319 = str_detect(c_diag, "^DF0[0-3]|^DG30"),
    dx_F10      = str_detect(c_diag, "^DF10"),
    dx_F17      = str_detect(c_diag, "^DF17"),
    dx_G20_G22  = str_detect(c_diag, "^DG2[0-2]"),
    dx_G35      = str_detect(c_diag, "^DG35"),
    dx_G40_G41  = str_detect(c_diag, "^DG4[0-1]"),
    dx_I05_35   = str_detect(c_diag, "^DI0[56]|^DI3[45]"),
    dx_I110_I50 = str_detect(c_diag, "^DI110|^DI13[02]|^DI42[06789]|^DI50"),
    dx_I60_I69  = str_detect(c_diag, "^DI6[0-9]"),
    dx_I70_I77  = str_detect(c_diag, "^DI7[0347]"),  # I70, I73, I74, I77 (Stata: ^I7[0347])
    dx_I71_I72  = str_detect(c_diag, "^DI7[12]"),
    dx_J12_J18  = str_detect(c_diag, "^DJ1[2-8]"),
    dx_J41_J47  = str_detect(c_diag, "^DJ4[12347]|^DJ96[19]"),
    dx_J84      = str_detect(c_diag, "^DJ84"),
    dx_K02_K08  = str_detect(c_diag, "^DK0[234568]"),
    dx_K70_K767 = str_detect(c_diag, "^DK7[024]|^DK76[67]"),
    dx_L89      = str_detect(c_diag, "^DL89"),
    dx_N18_N19  = str_detect(c_diag, "^DN1[89]")
  )

# 2.1.4 Collapse to one row per (pnr, index_date) (one column per dx_
# predictor valued 0/1; any() = 1 if at least one matching diagnosis in the
# 5-year window, else 0). Grouped on both columns, not pnr alone: if your
# cohort has repeated pnr (e.g. a comparison group matched with replacement,
# so the same pnr has several index_dates), grouping on pnr alone would merge
# a person's different index_dates' windows back together and attach the
# wrong flags to each (see Comparison cohort, Step 4: why pnr alone is not a
# safe key). Since index_date was already
# attached in 2.1.1, grouping on both here costs nothing even if your cohort
# has no repeats.
dx <- dx %>%
  group_by(pnr, index_date) %>%
  summarise(across(starts_with("dx_"), ~ as.integer(any(.))), .groups = "drop")

# 2.2 Prescriptions: 6-month lookback before index -----------------------------
# rx_raw is already filtered to your cohort AND windowed to each (pnr,
# index_date)'s 6 months before index - that happened at extraction (see
# above), specifically so this step never has to join the full LMDB extract
# to cohort in R's memory. Only the flagging and collapse happen here.
rx <- rx_raw %>%
  # One TRUE/FALSE flag per drug predictor: matches atc against the ATC prefix
  mutate(
    rx_A06A            = str_detect(atc, "^A06A"),
    rx_A07DA           = str_detect(atc, "^A07DA"),
    rx_A10A            = str_detect(atc, "^A10A"),
    rx_B01AC           = str_detect(atc, "^B01AC"),
    rx_B03A            = str_detect(atc, "^B03A"),
    rx_C01AA           = str_detect(atc, "^C01AA"),
    rx_C03C_C03EB      = str_detect(atc, "^C03C|^C03EB"),
    rx_C03DA           = str_detect(atc, "^C03DA"),
    rx_C09C_C09D       = str_detect(atc, "^C09[CD]"),
    rx_C10AA           = str_detect(atc, "^C10AA"),
    rx_H02AB           = str_detect(atc, "^H02AB"),
    rx_J01C            = str_detect(atc, "^J01C"),
    rx_N02A            = str_detect(atc, "^N02A"),
    rx_N02BE           = str_detect(atc, "^N02BE"),
    rx_N05BA_N05CF     = str_detect(atc, "^N05BA|^N05C[DF]"),
    rx_N05AA_N05AX     = str_detect(atc, "^N05A[A-L]|^N05AX"),
    rx_N06A            = str_detect(atc, "^N06A"),
    rx_N06D            = str_detect(atc, "^N06D"),
    rx_N07BC           = str_detect(atc, "^N07BC"),
    rx_R03AC02_R03AC05 = str_detect(atc, "^R03AC0[2-5]"),
    rx_R03BB04_R03BB07 = str_detect(atc, "^R03BB0[4-7]")
  ) %>%
  # Collapse to one row per (pnr, index_date): 1 = at least one fill in that
  # window, else 0. Grouped on both columns, not pnr alone, because rx_raw
  # can hold several windows per pnr (one per index_date) - collapsing on
  # pnr alone here would merge them back together and undo the windowing
  # from extraction.
  group_by(pnr, index_date) %>%
  summarise(across(starts_with("rx_"), ~ as.integer(any(.))), .groups = "drop")

# 2.3 Combine and score (weights from Table 2 in Kristensen et al. 2022) -------
nmi_data <- cohort %>%   # reload your cohort here if needed (the name may be something other than "cohort")
  left_join(dx, by = c("pnr", "index_date")) %>%   # attach the diagnosis flags to every cohort member
  left_join(rx, by = c("pnr", "index_date")) %>%   # and the drug flags
  # people with no diagnosis/prescription aren't in dx/rx -> left_join gives NA -> set to 0 (they have none)
  mutate(across(c(starts_with("dx_"), starts_with("rx_")), ~ replace_na(., 0))) %>%
  # mutate(across(any_of(c("dx_F00_G319", "rx_N06D")), ~ 0L)) %>%   # drop predictors that are your exposure or outcome (here: dementia)
  mutate(
    nmi =
      10 * dx_B18 + 19 * dx_C34 + 4 * dx_C50 + 5 * dx_C61 + 8 * dx_C67 +
      8 * dx_C70_D432 + 22 * dx_C76_C80 + 8 * dx_C91_C95 + 5 * dx_D50_D64 +
      2 * dx_E11 +
      6 * dx_E86 + 9 * dx_F00_G319 + 12 * dx_F10 + 4 * dx_F17 +
      7 * dx_G20_G22 + 7 * dx_G35 + 5 * dx_G40_G41 +
      2 * dx_I05_35 + 4 * dx_I110_I50 + 4 * dx_I60_I69 +
      5 * dx_I70_I77 + 4 * dx_I71_I72 +
      4 * dx_J12_J18 + 4 * dx_J41_J47 + 7 * dx_J84 +
      5 * dx_K02_K08 +
      13 * dx_K70_K767 +
      11 * dx_L89 + 7 * dx_N18_N19 +
      8 * rx_A06A + 5 * rx_A07DA +
      4 * rx_A10A +
      2 * rx_B01AC + 5 * rx_B03A + 4 * rx_C01AA + 5 * rx_C03C_C03EB + 3 * rx_C03DA +
      (-2) * rx_C09C_C09D + (-3) * rx_C10AA +   # the two negative weights lower the score; the authors warn they are not protective effects
      2 * rx_H02AB + 1 * rx_J01C + 2 * rx_N02A + 2 * rx_N02BE +
      1 * rx_N05BA_N05CF + 7 * rx_N05AA_N05AX + 3 * rx_N06A + 11 * rx_N06D +
      7 * rx_N07BC + 3 * rx_R03AC02_R03AC05 + 5 * rx_R03BB04_R03BB07
  )

# Catch a join mistake here, not in the analysis: same number of rows as the
# cohort you started from (a join that lost or multiplied rows would show up
# here), and every row actually got a score (a bad join can leave NA instead).
stopifnot(nrow(nmi_data) == nrow(cohort))
stopifnot(!anyNA(nmi_data$nmi))

saveRDS(nmi_data %>% select(pnr, index_date, nmi), "path/to/extract_nmi.rds")

# 3. Look at and describe the score -------------------------------------------

library(dplyr)

analysis <- readRDS("path/to/analysis.rds") # your assembled dataset (Join extracts and define follow-up) - it already holds nmi

# Distribution overall
summary(analysis$nmi) # Min and Max are single persons' values: look, but do not export them
hist(analysis$nmi)    # check for bars with few people before you export a histogram

# By group (e.g. exposed vs comparison cohort): mean + 95% CI and median [IQR]
analysis %>%
  group_by(exposure) %>% # 1 = exposed, 0 = comparison cohort
  summarise(
    n = n(),
    mean_nmi = mean(nmi, na.rm = TRUE), # na.rm = TRUE: remove NA (missing values) before computing
    sd_nmi = sd(nmi, na.rm = TRUE),
    median_nmi = median(nmi, na.rm = TRUE),
    q1 = quantile(nmi, 0.25, na.rm = TRUE),
    q3 = quantile(nmi, 0.75, na.rm = TRUE)
  ) %>%
  mutate(
    # 95% CI for the mean: mean ± 1.96 * standard error (SE = sd / sqrt(n))
    ci_low = mean_nmi - 1.96 * sd_nmi / sqrt(n),
    ci_high = mean_nmi + 1.96 * sd_nmi / sqrt(n)
  )

