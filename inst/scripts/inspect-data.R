# Inspect your data
# From https://registerguide.org/inspect-data.html, guide version 2026-12-16 (5566d6a4)
# Separate examples from the page: not meant to run top to bottom.
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# The example data ------------------------------------------------------------

library(fastreg) # read_register()
library(dplyr) # %>%, filter(), collect()

# column names in lower case (parquet-and-fastreg.qmd#lower-case-names)
bef <- read_register("bef") # lazy connection: nothing is read yet
bef_data <- bef %>% filter(year == 2015) %>% collect() # one year, fetched into R
# One year of BEF can hold up to four rows per person: from 2008 it is
# delivered quarterly. The shape check below shows whether yours does.

# The shape: size, columns and types ------------------------------------------

dim(bef_data) # number of rows and columns - e.g. "1200 rows, 8 columns"
nrow(bef_data) # number of rows only
ncol(bef_data) # number of columns only
names(bef_data) # column names as a vector

df <- data.frame(
  pnr        = c("001", "002", "003"),
  sex        = c("M", "F", "M"),
  index_date = as.Date(c("2015-03-01", "2016-07-14", "2014-11-30"))
)

names(df)
# [1] "pnr"        "sex"        "index_date"

nrow(bef_data) # rows
n_distinct(bef_data$pnr) # different people: fewer than the rows = several rows per person
bef_data %>% count(referencetid) # BEF: one count per snapshot in the year

names(collect(head(bef, 0))) # column names of a lazy object, nothing read

bef %>% filter(year == 2015) %>% count() %>% collect() # rows in 2015; only the count comes back

glimpse(bef_data) # column name, type and first values - compact and readable (requires dplyr)
str(bef_data) # same information, but more verbose output
class(bef_data) # object type - is data actually in R, or is it still a connection?
class(bef_data$alder) # type for one column: "numeric", "character", "Date" etc.

head(bef_data) # the first 6 rows - do the columns and types look right?
head(bef_data, 10) # the first 10 rows
tail(bef_data) # the last 6 rows

# The values: what is actually in each column ---------------------------------

# reduce first, then fetch (never collect() a whole register):
bef_2015 <- bef %>% filter(year == 2015) %>% select(pnr, koen, alder) %>% collect()

# now bef_2015$koen, table(bef_2015$koen), summary(bef_2015) etc. all work

unique(bef_data$koen) # which unique values exist in the koen column?
table(bef_data$koen) # frequency table: how many rows have each value?
table(bef_data$koen, bef_data$civst) # cross-table: distribution of sex across marital status
table(bef_data$koen, useNA = "ifany") # count NAs too - otherwise they are hidden (see warning below)

# A small example with five patients and two variables:
df <- data.frame(
  sex          = c("M", "F", "M", "F", "M"),
  age_group    = c("18-40", "18-40", "41-60", "41-60", "41-60")
)

table(df$sex)
#  F  M
#  2  3       # 2 women, 3 men

table(df$sex, df$age_group)
#    18-40  41-60
# F      1      1    # 1 woman in 18-40, 1 woman in 41-60
# M      1      2    # 1 man in 18-40, 2 men in 41-60

# Summarise data --------------------------------------------------------------

summary(bef_data) # numbers and dates: min, quartiles, mean, max; text columns only show their length - use table() for those
summary(bef_data$foed_dag) # summary of one column

min(bef_data$alder, na.rm = TRUE) # smallest value (na.rm removes NAs - rm = remove)
max(bef_data$alder, na.rm = TRUE) # largest value
mean(bef_data$alder, na.rm = TRUE) # mean
median(bef_data$alder, na.rm = TRUE) # median
sd(bef_data$alder, na.rm = TRUE) # standard deviation
IQR(bef_data$alder, na.rm = TRUE) # interquartile range (Q3 - Q1)

# Check missing values --------------------------------------------------------

sum(is.na(bef_data$koen)) # number of NAs in the koen column - replace with your own column name
colSums(is.na(bef_data)) # number of NAs per column - gives an overview of the entire dataset

# Check dates -----------------------------------------------------------------

min(bef_data$foed_dag, na.rm = TRUE) # is the earliest birth date plausible?
max(bef_data$foed_dag, na.rm = TRUE) # is the latest birth date plausible?

# Check for dates BEFORE an expected interval:
sum(bef_data$foed_dag < as.Date("1900-01-01"), na.rm = TRUE) # replace the date with your lower bound

# Check for dates AFTER an expected interval:
sum(bef_data$foed_dag > as.Date("2015-12-31"), na.rm = TRUE) # replace the date with your upper bound

# More exploration ------------------------------------------------------------

bef_data %>% count(koen)               # number of rows per category
bef_data %>% count(koen, civst)        # per combination of two variables
bef_data %>% arrange(foed_dag)         # sort ascending by birth date
bef_data %>% arrange(desc(foed_dag))   # sort descending

# Continuous variables:
hist(bef_data$alder)                            # histogram
boxplot(bef_data$alder)                         # box plot
boxplot(alder ~ koen, data = bef_data)          # box plot split by sex

# Categorical variables:
barplot(table(bef_data$koen))                   # bar chart

