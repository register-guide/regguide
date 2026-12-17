# Descriptive tables (Table 1)
# From https://registerguide.org/descriptive-tables.html, guide version 2026-12-17 (a8ab37f2)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Starting point --------------------------------------------------------------

library(dplyr) # %>% (pipe)
library(gtsummary) # tbl_summary() + export functions

df <- readRDS("path/to/analysis.rds") # analysis-ready dataset, one row per person (per person and index date if matched with replacement)

# Build the table with `tbl_summary()` ----------------------------------------

table1 <- df %>%
  mutate(exposure = factor(exposure, levels = c(1, 0),
                           labels = c("Exposed", "Unexposed"))) %>% # column headings instead of 1/0
  tbl_summary(
    by = exposure, # one column per group (omit for an overall table)
    include = c(age, sex, nmi), # variables to include
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = all_continuous() ~ 1, # number of decimals for continuous numbers
    label = list(age ~ "Age (years)", sex ~ "Sex", nmi ~ "NMI score"), # labels shown in the table instead of the column names
    missing = "ifany", # add a row counting missing values, only if there are any
    missing_text = "Missing" # the text for that row
  ) %>%
  add_overall() %>% # add an "Overall" column: ALL participants combined (both groups)
  bold_labels() %>% # bold the variable names
  modify_header(label ~ "**Variable**") # text in the header of the variable column (your choice)

table1 # look at it before you export

table1 %>%           # take the already-built table ...
  add_p()            # ... and add a column of p-values

# Export the table (for output control) ---------------------------------------

library(dplyr) # %>%, count(), summarise()

# Every n must be at least 5
df %>% count(exposure, sex) # one row per cell of the sex rows (NA = the Missing row)
df %>%
  group_by(exposure) %>%
  summarise(across(c(age, sex, nmi), ~ sum(is.na(.x)))) # the Missing row of each variable, per group

library(gtsummary) # export functions

dir.create("output", showWarnings = FALSE) # the folder for files you send to output control; nothing happens if it exists

# To Excel: as_hux_xlsx() needs huxtable and openxlsx installed
# (no library() call needed for them: gtsummary loads them itself).
table1 %>% as_hux_xlsx(file = "output/table1.xlsx") # write the table to a .xlsx file in output/

# To Word: requires the flextable package installed
table1 %>%
  as_flex_table() %>% # convert to a flextable object ...
  flextable::save_as_docx(path = "output/table1.docx") # ... and write it to a .docx file

# Without Excel or Word packages: turn the table into a data frame and save as CSV.
# The CSV cannot show bold text, so the markdown that bold_labels() and the headers
# use (** and __) and the line break before "N =" would land in the file as text.
table1 %>%
  modify_header(label ~ "Variable", all_stat_cols() ~ "{level} (N = {n})") %>% # plain headers: no ** and no line break
  as_tibble(include = -tab_style_bold) %>% # the table as a data frame, without the bold step (no __ around labels)
  write.csv("output/table1.csv", row.names = FALSE, na = "") # empty cells stay empty, not "NA"

