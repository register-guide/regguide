# Analysing costs
# From https://registerguide.org/analysing-costs.html, guide version 2026-12-16 (6d70fd86)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/cost_analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Discounting -----------------------------------------------------------------

library(dplyr) # mutate

# costs_by_year: one row per person and year of follow-up, with cost_real
# year_since_start: whole years from the index date to the cost,
#   floor(as.numeric(cost_date - index_date) / 365.25): 0 in the first year, 1 in the next, ...
costs_by_year <- costs_by_year %>%
  mutate(cost_discounted = cost_real / 1.035^year_since_start) # cost_real: cost in one price year
# then sum cost_discounted per person to get the cost over the horizon

# Describe the costs first ----------------------------------------------------

library(dplyr) # group_by, summarise

# df: one row per person in the cohort (a pnr can repeat), with cost (DKK over
# the horizon), cost_years, exposure (0/1) and covariates. Read it once;
# the later code uses it too
df <- readRDS("path/to/cost_analysis.rds")

df %>%
  group_by(exposure) %>%
  summarise(
    n = n(),
    person_years = sum(cost_years),   # person-years in the cost window
    share_zero = mean(cost == 0),     # share of people with no cost at all
    mean_cost = mean(cost),
    sd_cost = sd(cost),
    median_cost = median(cost),
    q1 = quantile(cost, 0.25),
    q3 = quantile(cost, 0.75),
    total_cost = sum(cost)
  )

# Two-part model for costs with many zeros ------------------------------------

library(dplyr) # filter, mutate

# df from "Describe the costs first" above

excess_cost <- function(d, start = NULL) {             # start: optional start values for part 2
  part1 <- glm(I(cost > 0) ~ exposure + age + sex,     # part 1: Pr(any cost)
               data = d, family = binomial)
  part2 <- glm(cost ~ exposure + age + sex,             # part 2: mean cost among those with any cost
               data = filter(d, cost > 0), family = Gamma(link = "log"),
               start = start)

  mean_cost_if <- function(e) {
    d_e <- mutate(d, exposure = e)                      # everyone exposed (1) or everyone unexposed (0)
    predict(part1, d_e, type = "response") *            # Pr(cost > 0) ...
      predict(part2, d_e, type = "response")            # ... times E(cost | cost > 0)
  }

  mean(mean_cost_if(1)) - mean(mean_cost_if(0))         # excess mean cost per person, DKK
}

excess_cost(df)

library(dplyr) # filter

pos <- filter(df, cost > 0)                          # people with any cost
fit <- glm(cost ~ exposure + age + sex, data = pos,
           family = Gamma(link = "log"))             # a first GLM with log link

res <- residuals(fit, type = "response")             # raw-scale residual: cost minus predicted mean
park <- lm(log(res^2) ~ log(fitted(fit)))            # log squared residual on log predicted mean
coef(park)[2]                                        # the slope: an estimate of lambda

# Uncertainty: bootstrap ------------------------------------------------------

library(dplyr) # inner_join, filter

# Start values for part 2 from the whole cohort, so the gamma model converges
# in more of the bootstrap samples
start_part2 <- coef(glm(cost ~ exposure + age + sex,
                        data = filter(df, cost > 0), family = Gamma(link = "log")))

unit <- "pnr"                                            # matched cohort: "match_id"

set.seed(2026)
# sort first: set.seed() fixes which positions are drawn, so the same order
# gives the same draws on every run
ids <- sort(unique(df[[unit]]))

boot <- replicate(1000, {
  draw <- setNames(data.frame(sample(ids, replace = TRUE)), unit) # draw persons (or sets), not rows
  d_b <- inner_join(draw, df, by = unit,
                    relationship = "many-to-many")       # all rows of each drawn unit, once per draw
  tryCatch(excess_cost(d_b, start = start_part2),        # the function from the two-part model above
           error = function(e) NA)                       # a model that fails gives NA, not a stopped run
})

sum(is.na(boot))                                         # how many replicates failed
quantile(boot, c(0.025, 0.975), na.rm = TRUE)            # percentile 95% interval

