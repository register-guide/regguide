# Figures for publication
# From https://registerguide.org/figures.html, guide version 2026-12-18 (af5428a9)
# Written to run top to bottom, once the paths point at your own files.
# Starts from files that earlier steps save:
#   path/to/analysis.rds
# Read the page first: why each step is there, and the warnings, are on the
# page, not in this script.
# Code: MIT license, (c) Register Guide authors.

# Bar chart of counts ---------------------------------------------------------

library(ggplot2)                       # ggplot(), geom_*, ggsave()
library(dplyr)                         # %>% and count()

df <- readRDS("path/to/analysis.rds")  # analysis-ready dataset

# Aggregate FIRST - the figure must show numbers, not individuals
counts <- df %>%
  count(exposure = factor(exposure, levels = c(1, 0), labels = c("Exposed", "Unexposed")),  # 1/0 -> named groups on the x-axis
        outcome  = factor(outcome,  levels = c(1, 0), labels = c("Outcome", "No outcome"))) # 1/0 -> named colours in the legend

p <- ggplot(counts, aes(x = exposure, y = n, fill = outcome)) +  # map columns to axes/colour
  geom_col(position = "dodge") +       # bars from the counted numbers, side by side per group
  labs(                                # all text on the figure:
    title = "Number of outcomes by exposure",                 # title
    x = "Exposure", y = "Number of people", fill = "Outcome"  # x-axis, y-axis, legend
  ) +
  theme_minimal()                      # clean, light look

p                                      # print the figure (show it in the Plots pane)

# Customise the look ----------------------------------------------------------

p <- p +                                                  # the figure from before, saved back into p
  labs(                                                   # new text (overrides what p already has):
    title = "Number of people per group",                 #   new title
    x = "Group", y = "Count", fill = "Outcome") +         #   x-axis, y-axis, legend
  scale_fill_manual(values = c("#4C72B0", "#DD8452")) +   # pick the bar colours yourself
  theme_minimal(base_size = 14) +                         # clean theme, slightly larger text
  theme(legend.position = "bottom")                       # move the legend to the bottom

p                                                         # print the customised figure

# Figure with error bars (proportion and 95% CI) ------------------------------

library(ggplot2)                       # ggplot(), geom_col(), geom_errorbar()
library(dplyr)                         # %>%, group_by(), summarise()

df <- readRDS("path/to/analysis.rds")  # analysis-ready dataset; outcome is 0/1

# Aggregate to one row per group: count, proportion with outcome and a 95% CI
props <- df %>%
  mutate(exposure = factor(exposure, levels = c(1, 0),
                           labels = c("Exposed", "Unexposed"))) %>% # 1/0 -> named groups on the x-axis
  group_by(exposure) %>%                           # one group per exposure level
  summarise(
    n    = n(),                                    # number of people in the group
    x    = sum(outcome),                           # number with outcome (outcome coded 0/1)
    prop = x / n,                                  # proportion with outcome
    se   = sqrt(prop * (1 - prop) / n),            # standard error of the proportion
    .groups = "drop"
  ) %>%
  mutate(
    lower = prop - 1.96 * se,                      # lower bound of the 95% CI
    upper = prop + 1.96 * se                       # upper bound of the 95% CI
  )

p2 <- ggplot(props, aes(x = exposure, y = prop)) +        # proportion on the y-axis
  geom_col(fill = "steelblue") +                          # bar for the proportion
  geom_errorbar(aes(ymin = lower, ymax = upper),          # error bars = 95% CI
                width = 0.2) +                            # width of the "cap" on the bar
  scale_y_continuous(labels = scales::percent) +          # show the y-axis as percentages
  labs(
    title = "Proportion with outcome by exposure",
    x = "Exposure", y = "Proportion with outcome (95% CI)"
  ) +
  theme_minimal()

p2                                     # print the figure

# Forest plot (estimates with 95% CI) -----------------------------------------

library(broom)                         # tidy() - model results as a tidy table
library(ggplot2)                       # the figure
library(dplyr)                         # %>%, bind_rows(), filter(), mutate()
library(survival)                      # coxph(), Surv()

df <- readRDS("path/to/analysis.rds")  # analysis-ready dataset

# One model per row of the figure; name each the way it should read on the plot.
# cluster = pnr: with a comparison cohort matched with replacement (the default on
# Comparison cohort) the same person can be in the data several times, so the CIs
# must be robust, as on Time-to-event. Leave it out only if each person appears once.
models <- list(
  "Crude"                    = coxph(Surv(time_days, outcome) ~ exposure, data = df, cluster = pnr),
  "Adjusted for age and sex" = coxph(Surv(time_days, outcome) ~ exposure + age + sex, data = df, cluster = pnr)
)

est <- bind_rows(lapply(models, tidy, conf.int = TRUE, exponentiate = TRUE), # exponentiate: log scale -> HR
                 .id = "model") %>%                          # .id: which model each row came from
  filter(term == "exposure") %>%                             # only the exposure: not the confounders (Table 2 fallacy)
  mutate(model = factor(model, levels = rev(names(models)))) # keep the list order, first on top

ggplot(est, aes(x = estimate, y = model)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +    # 1 = no effect
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), orientation = "y", width = 0.15) +  # 95% CI (geom_errorbarh() is deprecated since ggplot2 4.0)
  geom_point(size = 2.6, colour = "steelblue") +                          # the estimate itself
  scale_x_log10() +                                                       # HR read on a log scale
  labs(x = "Hazard ratio, exposed vs unexposed (95% CI)", y = NULL) +
  theme_minimal()

# Save the figure -------------------------------------------------------------

library(ggplot2)                        # ggsave()

dir.create("output", showWarnings = FALSE) # ggsave() does not make the folder by default; nothing happens if it exists
ggsave("output/figure1.png", plot = p, # save the figure p to a file in output/
       width = 16, height = 10, units = "cm",  # physical size
       dpi = 300)                       # resolution (300 = print quality)

# Check the figure before export ----------------------------------------------

library(dplyr)                        # %>%, filter()

# Every bar or point needs at least 5 people behind it. For a proportion, both
# those with and those without the outcome are cells: the bar and the group size
# together give the count back.
counts %>% filter(n < 5)              # bar chart: bars to merge or drop
props  %>% filter(x < 5 | n - x < 5)  # proportion figure: groups to merge or drop

