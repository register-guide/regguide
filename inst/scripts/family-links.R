# Family links: parents, siblings and parents' characteristics
# From https://registerguide.org/family-links.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Step 1: one mother and one father per child, from BEF ------------------------
library(fastreg) # read_register()
library(dplyr)   # the verbs are translated to SQL and run in DuckDB

# pnrs: the children you want parents for. Returns one row per child with at
# least one registered parent: pnr | foed_dag | mor_id | far_id
parents_from_bef <- function(pnrs) {
  # column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
  bef <- read_register("bef") %>%
    semi_join(tibble(pnr = pnrs), by = "pnr", copy = TRUE) %>%
    # a missing id is an empty string, not NA, in parquet converted from SAS
    mutate(mor_id = na_if(mor_id, ""), far_id = na_if(far_id, ""))
  # Columns: pnr | foed_dag | mor_id | far_id | referencetid

  # The first non-missing mother id in a snapshot at or after birth
  mother <- bef %>%
    filter(referencetid >= foed_dag, !is.na(mor_id)) %>%
    group_by(pnr) %>%
    slice_min(referencetid, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(pnr, mor_id)

  father <- bef %>%
    filter(referencetid >= foed_dag, !is.na(far_id)) %>%
    group_by(pnr) %>%
    slice_min(referencetid, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(pnr, far_id)

  # BEF can correct a birth date between snapshots, so the birth date comes
  # from the child's latest snapshot, not from the snapshot the parent came from
  birth_date <- bef %>%
    group_by(pnr) %>%
    slice_max(referencetid, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(pnr, foed_dag)

  # full_join on pnr: a child with only one registered parent keeps its row,
  # with NA for the other
  mother %>%
    full_join(father, by = "pnr") %>%
    left_join(birth_date, by = "pnr") %>%
    select(pnr, foed_dag, mor_id, far_id) %>%
    collect()
}

# cohort_pnrs: the pnr of the people in your cohort
parents <- parents_from_bef(cohort_pnrs)

library(dplyr)     # distinct, left_join, count
library(lubridate) # year()

# cohort (full_cohort.rds) can repeat a pnr across matched sets: one row per
# child here, so each child is counted once
cohort_parents <- cohort %>%
  distinct(pnr, foed_dag) %>%
  mutate(birth_year = year(foed_dag)) %>%
  # foed_dag is in both tables, so keep the cohort's; no parent in BEF -> NA for both
  left_join(parents %>% select(-foed_dag), by = "pnr")

count(cohort_parents, birth_year, no_parent = is.na(mor_id) & is.na(far_id))

# One row per child. The link does not depend on the index date, so it is
# joined on pnr alone (data-manipulation.qmd#join-key)
saveRDS(cohort_parents, "path/to/extract_parents.rds")

# The parents at birth from MFR (births 1997-2018), beside BEF's -------------
mfr_parents <- read_register("mfr") %>%
  select(pnr = cpr_barn, mor_mfr = cpr_moder, far_mfr = cpr_fader) %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  collect() %>%
  # a missing id can be "" in parquet converted from SAS: make it NA, or every
  # blank would count as the same mother
  mutate(mor_mfr = na_if(mor_mfr, ""), far_mfr = na_if(far_mfr, ""))

# How often is BEF's mother not the mother at birth?
parents %>%
  inner_join(mfr_parents, by = "pnr") %>%
  count(same_mother = mor_id == mor_mfr)

# Step 2: adoption markers for the cohort (FTBARN) ------------------------------
ftbarn <- read_register("ftbarn") %>%
  semi_join(tibble(pnr = cohort_pnrs), by = "pnr", copy = TRUE) %>%
  select(pnr, foedaar, mor1, far1, mor_foed_adop, far_foed_adop) %>%
  collect()

# How does your delivery code the fathers of children born before 1991?
count(ftbarn, born_before_1991 = foedaar < 1991, far_foed_adop)

# DST's groups for the codes in mor_foed_adop and far_foed_adop
foed_adop_group <- function(code) {
  code <- as.integer(code)
  case_when(
    code %in% 21:23 ~ "presumed biological",
    code %in% 11:18 ~ "presumed non-biological",
    code == 35      ~ "adopted, born abroad or before 1973", # DST groups 35 under 30-39, but it marks an adoption
    code == 0       ~ "no parent",
    .default        = "unknown"   # 31-33, 39, 99 (2019-2023) and missing;
                                  # for fathers, probably most children born before 1991
  )
}

ftbarn <- ftbarn %>%
  mutate(
    mother_relation = foed_adop_group(mor_foed_adop),
    father_relation = foed_adop_group(far_foed_adop)
  )

# Step 3: sibling pairs and their type ----------------------------------------

# 3a: everyone who has the same mother or father as someone in the cohort
parent_ids <- tibble(id = unique(c(na.omit(parents$mor_id), na.omit(parents$far_id))))
bef_all    <- read_register("bef")
family_pnrs <- union(
  bef_all %>% semi_join(parent_ids, by = c("mor_id" = "id"), copy = TRUE) %>% distinct(pnr),
  bef_all %>% semi_join(parent_ids, by = c("far_id" = "id"), copy = TRUE) %>% distinct(pnr)
) %>%
  collect() %>%
  pull(pnr)

# 3b: the same rule as in Step 1, for the cohort and their siblings
family <- parents_from_bef(union(cohort_pnrs, family_pnrs))

# 3c (if your design needs biological siblings): Step 2's groups for everyone
# in `family`, not only the cohort. A child with an adoption marker for either
# parent is dropped for both parents, because code 12 may concern the other one.
# A child with a co-mother (code 14) is therefore dropped on the mother's side too
adoption_groups <- c("presumed non-biological", "adopted, born abroad or before 1973")
family_relation <- read_register("ftbarn") %>%
  semi_join(tibble(pnr = family$pnr), by = "pnr", copy = TRUE) %>%
  select(pnr, mor1, far1, mor_foed_adop, far_foed_adop) %>%
  collect() %>%
  mutate(
    mother_relation = foed_adop_group(mor_foed_adop),
    father_relation = foed_adop_group(far_foed_adop)
  )

family <- family %>%
  left_join(family_relation, by = "pnr") %>%
  # %in% is FALSE for NA, so a child with no FTBARN row stays, as "unknown"
  filter(!mother_relation %in% adoption_groups, !father_relation %in% adoption_groups)

# The markers describe mor1 and far1: how often is the parent from Step 1 someone else?
count(family, same_mother_as_mor1 = mor_id == mor1, same_father_as_far1 = far_id == far1)

# 3d: pairs of children with the same id in `key` (mor_id or far_id)
pairs_by <- function(key) {
  a <- family %>% rename_with(~ paste0(.x, "_a"))
  b <- family %>% rename_with(~ paste0(.x, "_b"))
  by <- setNames(paste0(key, "_b"), paste0(key, "_a"))
  a %>%
    filter(!is.na(.data[[paste0(key, "_a")]])) %>%
    # keep = TRUE: both id columns stay. many-to-many: a mother with three
    # children matches each child three times, which is what we want here.
    inner_join(b, by = by, keep = TRUE, relationship = "many-to-many") %>%
    filter(pnr_a < pnr_b)
}

# 3e: the type of each pair. A pair found through both parents appears twice,
# with the same type, and distinct() keeps one.
sibling_pairs <- bind_rows(pairs_by("mor_id"), pairs_by("far_id")) %>%
  mutate(
    same_mother = coalesce(mor_id_a == mor_id_b, FALSE),
    same_father = coalesce(far_id_a == far_id_b, FALSE),
    father_unknown = is.na(far_id_a) | is.na(far_id_b),
    mother_unknown = is.na(mor_id_a) | is.na(mor_id_b),
    type = case_when(
      same_mother & same_father    ~ "full",
      same_mother & father_unknown ~ "maternal, father unknown",
      same_father & mother_unknown ~ "paternal, mother unknown",
      same_mother                  ~ "maternal half",
      same_father                  ~ "paternal half"
    )
  ) %>%
  distinct(pnr_a, pnr_b, type)

# Step 4 - A parent's characteristic at the child's birth ---------------------

library(dplyr) # filter, transmute

# One row per mother and child in the cohort. child_pnr takes the result back
# to the child.
mothers <- cohort_parents %>%
  filter(!is.na(mor_id)) %>%
  transmute(child_pnr = pnr, pnr = mor_id, index_date = foed_dag)

