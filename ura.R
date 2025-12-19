library(dplyr)
library(tidyr)
library(readxl)
library(broom)
library(writexl)

excel_path <- "data_lpi.xlsx"


outage_raw <- read_excel(excel_path, sheet = "raw")
colnames(outage_raw)[1:3] <- c("plant", "source", "date")

# 1. OUTAGE SHEET: WIDE-TO-LONG TRANSFORMATION (Narrow table conversion)
# In the raw data, each row is "plant × day" and columns contain hourly values (0–23).
# The required format for the analysis is "plant × date × hour".
# This allows each hour to be matched with lpi and enables creation of outage_dummy etc.

outage_long <- outage_raw %>%
  pivot_longer(
    cols = 4:ncol(.),
    names_to  = "hour_raw",
    values_to = "outage_mw"
  ) %>%
  mutate(
    hour     = suppressWarnings(as.numeric(gsub("[^0-9]", "", hour_raw))),
    date    = as.Date(date),
    outage_mw = as.numeric(outage_mw)
  ) %>%
  select(plant, source, date, hour, outage_mw)

# Fixed plant-fuel mapping (plant's fuel type)
plant_source <- outage_long %>%
  group_by(plant) %>%
  summarise(source = first(source), .groups = "drop")


# The data format has been converted to: plant | fuel | date | hour | outage_mw

# 1.2. INSTRUCTION SHEET: CLEANING lpi INSTRUCTIONS
# The instruction sheet contains lpi instruction volumes (MWh).
# This dataset is prepared at date + hour level and matched with the outage dataset.
# Here, lpi is interpreted as "issued lpi instruction", i.e., the variable assumed to trigger behavior.

lpi_raw <- read_excel(excel_path, sheet = "Instruction")
colnames(lpi_raw)[1:3] <- c("date", "hour", "lpi_mwh")

lpi_clean <- lpi_raw %>%
  mutate(
    date   = as.Date(date),
    hour    = as.numeric(hour),
    lpi_mwh = as.numeric(ifelse(is.na(lpi_mwh), 0, lpi_mwh))
  ) %>%
  select(date, hour, lpi_mwh)



# The data format has been converted to: date | hour | lpi_mwh (lpi instruction in MWh)



# 2. DEFINE THE MASTER UNIVERSE BY THE INSTRUCTION DATA:
# Take ALL days in "Instruction" and expand each day to hours 0:23

Instruction_days <- lpi_clean %>%
  select(date) %>%
  distinct()

Instruction_calendar <- Instruction_days %>%
  expand_grid(hour = 0:23)


# 2.1 ALL PLANTS × (INSTRUCTION CALENDAR) PANEL

plant_list <- plant_source %>% select(plant, source)

panel <- plant_list %>%
  crossing(Instruction_calendar)  # plant × date × hour


# 2.2 MERGE OUTAGES INTO THE PANEL (0 if missing)

panel_full <- panel %>%
  left_join(outage_long, by = c("plant", "source", "date", "hour")) %>%
  mutate(outage_mw = ifelse(is.na(outage_mw), 0, outage_mw))


# 2.3 MERGE lpi INTO THE PANEL + CREATE DUMMIES

data_all <- panel_full %>%
  left_join(lpi_clean, by = c("date", "hour")) %>%
  mutate(
    lpi_mwh     = ifelse(is.na(lpi_mwh), 0, lpi_mwh),
    outage_dummy = ifelse(outage_mw > 0, 1, 0),
    lpi_dummy   = ifelse(lpi_mwh > 0, 1, 0),
    puant       = ifelse(hour %in% 18:22, 1, 0)
  )




# 3. UNIVERSE A: COMPARISON OF lpi vs. NO-lpi (GENERAL BEHAVIOR)

# "Is this plant more likely to report an outage during hours when lpi is issued?"
# In other words, does outage behavior change under lpi vs. no-lpi conditions?
# This answers: "Does this behavior emerge only during instructed hours?"
# "Does this plant generally report more outages when lpi is issued?"

# p_outage|lpi   = P(outage = 1 | lpi = 1)
# p_outage|nolpi = P(outage = 1 | lpi = 0)
# Example: if p_lpi = 0.6 and p_nolpi = 0.02 → "Outage in 6 out of 10 hours with instruction,
# but less than 1 in 50 hours without instruction."



## Exposure threshold (lpi-hours):
## Minimum number of lpi hours a plant must be exposed to in order to be analyzed
min_lpi_hours <- 1000  


outage_prob_full <- data_all %>%
  group_by(plant) %>%
  summarise(
    p_outage_lpi    = mean(outage_dummy[lpi_dummy == 1], na.rm = TRUE),
    p_outage_nolpi  = mean(outage_dummy[lpi_dummy == 0], na.rm = TRUE),
    fark           = p_outage_lpi - p_outage_nolpi,
    n_lpi          = sum(lpi_dummy == 1, na.rm = TRUE),
    n_nolpi        = sum(lpi_dummy == 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(fark))


# For each plant:
# p_outage_lpi: "Outage probability when lpi is present" — share of instructed hours with outage
# p_outage_nolpi: "Outage probability when lpi is absent"
# fark: behavioral jump — how much the probability increases under lpi
# n_lpi, n_nolpi: statistical reliability (if small, interpret cautiously)
# For some plants, the probability of reporting an outage during lpi hours is substantially higher
# than during non-lpi hours. (Exposure / number of observations matters for reliability.)


# 3.1 Fisher test: Is there a statistical association between lpi (yes/no) and outages?
## Why?
## - We observe probability differences, but could these be random?
## - We test the association between "lpi yes/no" and "Outage yes/no" using a 2×2 table.
# For each plant, build the table:
#         lpi=0   lpi=1
# outage=0   a      b
# outage=1   c      d

# Fisher test:
# H0: outage and lpi are independent
# H1: outage and lpi are dependent

# If p_fisher < 0.05: "For this plant, there is a statistically significant association
# between lpi presence and outage occurrence."

fisher_test_plant <- function(df) {
  tab <- table(df$outage_dummy, df$lpi_dummy)
  if (!all(dim(tab) == c(2, 2))) return(NA_real_)
  if (any(tab < 1)) return(NA_real_)
  fisher.test(tab)$p.value
}

outage_fisher_full <- data_all %>%
  group_by(plant) %>%
  summarise(
    p_fisher = fisher_test_plant(cur_data()),
    .groups = "drop"
  )

## Interpretation:
## - For plants with p_fisher < 0.05,
##   there is a statistical relationship between "lpi yes/no" and "Outage yes/no".
# NA means the data structure is not suitable for the test (e.g., extreme cases like
# always outage when lpi, never otherwise), but even that may be a behavioral signal.


# 4. UNIVERSE B: ONLY HOURS WITH lpi (DECISION ENVIRONMENT)
# Why do we need this universe?
# "When an instruction is issued, does the plant declare an outage to avoid compliance?"
# Non-lpi hours add noise. The decision problem emerges at the moment of lpi.
# Therefore, we restrict the analysis to:
# "lpi_dummy == 1" i.e., hours when an instruction exists.

# We only look at hours with lpi. Plants with very few lpi hours (e.g., 200) are dropped
# to avoid unstable inference.

data_lpi <- data_all %>% filter(lpi_dummy == 1)


## In this universe:
## - Each row is an hour when lpi was issued.
## - outage_dummy indicates whether the plant entered outage in that lpi hour.


# lpi exposure (number of lpi hours per plant)
## - Results are noisy if a plant has very few lpi hours.
##   Thus plants below "min_lpi_hours" are excluded.


lpi_exposure <- data_lpi %>%
  group_by(plant) %>%
  summarise(n_lpi_hours = n(), .groups = "drop")

plant_keep <- lpi_exposure %>%
  filter(n_lpi_hours >= min_lpi_hours) %>%
  pull(plant)

data_lpi_filt <- data_lpi %>%
  filter(plant %in% plant_keep)


## Now data_lpi_filt:
# lpi is present AND the plant has sufficient exposure (observations) in the lpi-hour universe

# 3.1. Outage probability during lpi hours
# Conditional probability: P(outage | lpi-hour)
# Answers: "During instructed hours, how often does this plant enter outage?"

outage_prob_lpi <- data_lpi_filt %>%
  group_by(plant) %>%
  summarise(
    p_outage_lpi = mean(outage_dummy, na.rm = TRUE),
    n_lpi       = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(p_outage_lpi))


# This is: p_outage|lpi-hour = (# of lpi hours with outage=1) / (total lpi hours)
# Example: p_outage_lpi = 0.40 → "The plant enters outage in 4 out of 10 instructed hours."
# When combined with p_outage_nolpi from outage_prob_full:
# "Almost no outages without lpi, but 40% with lpi" is a very strong behavioral signal.


# 4.1. Logit model – “Does outage probability increase as lpi volume increases?”


## - Dependent variable: outage_dummy (0/1)
## - Independent variables: lpi_mwh (instruction volume), peak indicator, hour effects
## - "Does a larger lpi instruction significantly increase the probability of outage reporting?"

# This goes beyond lpi yes/no: “As the magnitude of lpi increases, does the plant become
# more likely to report an outage?”

safe_logit_by_plant <- function(df) {
  fit <- try(
    glm(outage_dummy ~ lpi_mwh + puant + factor(hour),
        family = binomial, data = df),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) {
    return(tibble(term = "lpi_mwh", estimate = NA_real_, p.value = NA_real_))
  }
  tidy(fit) %>%
    filter(term == "lpi_mwh") %>%
    select(term, estimate, p.value)
}

logit_results <- data_lpi_filt %>%
  group_by(plant) %>%
  group_modify(~ safe_logit_by_plant(.x)) %>%
  ungroup()


# For each plant:
# beta_lpi (estimate): If positive, higher lpi volume increases outage probability.
#                     If negative, higher lpi reduces outage probability (usually unexpected).
# p_logit (p.value): < 0.05 → “The effect is statistically significant.”
# Interpretation: “As the issued lpi volume increases, the plant significantly increases the
# probability of reporting an outage.”




# 5. PLACEBO: lpi_LEAD1
# Placebo test to weaken reverse causality concerns.
# Potential objection: "Is lpi issued because of outages?"
# We shift lpi one hour forward and test:
# "Does next hour’s lpi explain today’s outage?"
# This should be illogical; the coefficient should be insignificant.
# If future lpi does NOT explain current outage, the direction of the story is strengthened.

data_lpi_placebo <- data_lpi_filt %>%
  group_by(plant) %>%
  arrange(date, hour, .by_group = TRUE) %>%
  mutate(lpi_lead1 = lead(lpi_mwh, 1)) %>%
  ungroup()

safe_logit_placebo <- function(df) {
  fit <- try(
    glm(outage_dummy ~ lpi_lead1 + puant + factor(hour),
        family = binomial, data = df),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) {
    return(tibble(term = "lpi_lead1", estimate = NA_real_, p.value = NA_real_))
  }
  tidy(fit) %>%
    filter(term == "lpi_lead1") %>%
    select(term, estimate, p.value)
}

placebo_results <- data_lpi_placebo %>%
  group_by(plant) %>%
  group_modify(~ safe_logit_placebo(.x)) %>%
  ungroup()


# If p_placebo is generally insignificant (p>0.1): the reverse-causality explanation
# (outage → lpi) becomes less convincing.
# If the main model has significant beta_lpi (lpi_mwh), but placebo is insignificant:
# the argument “lpi explains outage behavior” is strengthened.



## 6. RISK TABLE – BEHAVIORAL SUMMARY

## For each plant:
## - Outage probability when lpi is present
## - lpi vs. no-lpi difference
## - Logit results (beta_lpi and p-value)
## - Placebo test outputs
## are combined into a single table.
## A composite “suspiciousness / behavioral risk” score is also constructed.

lpi_expo_used <- lpi_exposure %>%
  filter(plant %in% plant_keep)

final_table <- outage_prob_full %>%
  left_join(lpi_expo_used,       by = "plant") %>%
  left_join(outage_fisher_full,   by = "plant") %>%
  left_join(logit_results,       by = "plant") %>%
  left_join(
    placebo_results %>% rename(estimate_placebo = estimate, p_placebo = p.value),
    by = "plant"
  ) %>%
  rename(beta_lpi = estimate, p_logit = p.value) %>%
  mutate(
    # Main signal: outage probability difference (lpi vs no-lpi)
    p_fark        = p_outage_lpi - p_outage_nolpi,
    # Exposure-weighted difference
    weighted_fark = p_fark * log1p(n_lpi),
    # Exposure-weighted outage probability during lpi hours
    # What is weighted_p_outage_lpi?
    # weighted_p_outage_lpi = p_outage|lpi × log(1 + n_lpi)
    # p_outage|lpi: outage rate during lpi hours
    # n_lpi: number of lpi hours (exposure)
    # Purpose:
    # Consider two plants with the same outage rate:
    # - 40% outages over 300 lpi hours
    # - 40% outages over 20 lpi hours
    # The 300-hour evidence is more convincing; log(1+n_lpi) captures this.
    # So: weighted_p_outage_lpi = “outage behavior during lpi” × “how often it is observed”
    z_p_fark        = as.numeric(scale(p_fark)),
    z_weighted_fark = as.numeric(scale(weighted_fark)),
    z_beta_lpi      = as.numeric(scale(beta_lpi)),
    flag_logit_sig   = ifelse(p_logit   < 0.05, 1, 0),
    flag_placebo_sig = ifelse(p_placebo < 0.05, 1, 0),
    risk_score =
      z_p_fark +
      0.5 * z_weighted_fark +
      z_beta_lpi +
      flag_logit_sig -
      flag_placebo_sig
  ) %>%
  arrange(desc(risk_score))


# 12) EXPORT

export_list <- list(
  "01_outage_prob_full"   = outage_prob_full,
  "02_outage_fisher"      = outage_fisher_full,
  "03_lpi_exposure"      = lpi_exposure,
  "04_outage_prob_lpi"    = outage_prob_lpi,
  "05_logit_results"     = logit_results,
  "06_placebo_results"   = placebo_results,
  "07_final_table"       = final_table
)

write_xlsx(export_list, path = "lpi_outage.xlsx")


library(ggplot2)

ggplot(final_table, aes(x = risk_score)) +
  geom_histogram(bins = 40, fill = "grey70", color = "white") +
  geom_vline(xintercept = quantile(final_table$risk_score, 0.90, na.rm = TRUE),
             linetype = "dashed", color = "red") +
  labs(
    title = "Distribution of Plant Risk Scores Based on Outage Behavior During lpi Hours",
    x = "Risk Score",
    y = "Number of Plants"
  ) +
  theme_minimal()




library(dplyr)
library(ggplot2)

# Use the average outage probability as baseline (during lpi hours)
final_table_f <- final_table %>%
  mutate(
    P_bar = p_outage_lpi,  # observed rate in your table
    # Marginal effect per 1 MW
    me_1mw = beta_lpi * P_bar * (1 - P_bar),
    # Percentage-point effect for 100 MW
    me_100mw_pp = 100 * me_1mw
  )

final_table_f <- final_table_f %>%
  mutate(
    flag_separation = abs(beta_lpi) > 1
  )

table(final_table_f$flag_separation)


ggplot(final_table_f %>% filter(!flag_separation),
       aes(beta_lpi, me_100mw_pp)) +
  geom_point(alpha = 0.6) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "lpi Coefficient (beta_lpi)",
    y = "Increase in Outage Probability per 100 MW of lpi (percentage points)",
    title = "Marginal Effect of lpi Intensity on Outage Probability"
  ) +
  theme_minimal()




write_xlsx(final_table_f, path = "graph.xlsx")

