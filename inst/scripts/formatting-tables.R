# What a code means: DST's format tables
# From https://registerguide.org/formatting-tables.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Load a format table ---------------------------------------------------------

# Needs DST's machines (paths on E:)
library(haven) # read_sas - loading SAS files

mun_table <- read_sas(
  # fetch format table as data frame
  "E:/Formater/SAS formater i Danmarks Statistik/SAS_datasaet/Geokoder/c_kom_v4_t.sas7bdat"
)

# Municipality names ----------------------------------------------------------

# Needs DST's machines (paths on E:)
mun_table <- read_sas(
  "E:/Formater/SAS formater i Danmarks Statistik/SAS_datasaet/Geokoder/c_kom_v4_t.sas7bdat"
)
# Columns: START (municipality number), KOM_V4_T (municipality name)
# Use for years after the 2007 municipal reform (V4)

bef_with_mun <- bef %>%
  filter(year == 2020) %>% # only the rows you need (your cohort, your years)
  select(pnr, year, kom) %>% # only the columns you use
  collect() %>% # into R before joining with the SAS file
  mutate(kom = as.character(kom)) %>% # c_ file: START is character, kom is often numeric
  left_join(mun_table, by = c("kom" = "START")) # attach municipality name via the kom code

# Employment status (socio13) -------------------------------------------------

# Needs DST's machines (paths on E:)
socio13_table <- read_sas(
  # fetch label table from format folder
  "E:/Formater/SAS formater i Danmarks Statistik/SAS_datasaet/Times_personstatistik/n_socio13_kt.sas7bdat"
)
# Columns: START (socio13 code), N_SOCIO13_KT (label)
# _kt: code and text together, for looking at the data; use _k for analysis
# (see "Which variant to pick")

akm_with_labels <- akm %>%
  filter(year == 2020) %>% # only the rows you need (your cohort, your years)
  select(pnr, year, socio13) %>% # only the columns you use
  collect() %>% # into R before joining with the SAS file
  left_join(socio13_table, by = c("socio13" = "START")) # attach label per code

# Character or numeric: how to tell -------------------------------------------

udda %>% head(0) %>% collect() %>% str()
# hfaudd: chr        -> use a c_ file
# hfaudd: num or int -> use an n_ file

# The five levels -------------------------------------------------------------

# Needs DST's machines (paths on E:)
library(haven) # read_sas()
library(dplyr)
library(stringr) # str_pad()

# Look first - the version and the exact names vary, so do not copy a filename
# from this page. Check both folders (see the note under "Where are the format
# tables?"). SEPLINE's corrigendum points to the desktop shortcut
# "DST – Formater", under "Uddannelser (DISCED - Hovedområder med historik)".
fmt_root <- "E:/Formater/SAS formater i Danmarks Statistik/SAS_datasaet/"
list.files(paste0(fmt_root, "Disced/"), pattern = "audd", ignore.case = TRUE)
list.files(paste0(fmt_root, "Uddannelser/"), pattern = "audd", ignore.case = TRUE)

# Then read the newest completed-education, main-area, level 1 -> 5 file in
# the type that matches hfaudd (c_ for character, n_ for numeric), code only.
# The filename below is the pattern to look for, not a confirmed name.
udda_level <- read_sas(paste0(fmt_root, "Disced/c_audd2023_hoved_l1l5_k.sas7bdat")) # (example) EDIT to the newest file
names(udda_level) # find the START column and the label column
head(udda_level)

udda_level <- udda_level %>%
  mutate(START = str_pad(trimws(as.character(START)), width = 4, pad = "0")) # same form as hfaudd below; trimws() drops SAS padding

# Join it on, then check how many found no match
udda_with_level <- udda %>%
  select(pnr, year, hfaudd) %>% # only the columns you use; filter to your cohort and years too
  collect() %>% # into R before joining with the SAS file
  mutate(hfaudd = str_pad(as.character(hfaudd), width = 4, pad = "0")) %>% # four-character text with leading zeros, as in the c_ file (NA stays NA)
  left_join(udda_level, by = c("hfaudd" = "START"))

label_col <- setdiff(names(udda_level), "START")[1] # the column the join adds; check it against names() above
udda_with_level %>% summarise(unmatched = sum(is.na(.data[[label_col]])), total = n())

# Tips for finding the right table --------------------------------------------

# Needs DST's machines (paths on E:)
names(mun_table) # see what the columns are called - find START and the label column
head(mun_table) # see the first rows and understand the structure

