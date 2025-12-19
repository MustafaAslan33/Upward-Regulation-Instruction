library(dplyr)
library(tidyr)
library(readxl)
library(broom)
library(writexl)

excel_path <- "veri_yal.xlsx"


ariza_raw <- read_excel(excel_path, sheet = "Ham")
colnames(ariza_raw)[1:3] <- c("santral", "kaynak", "tarih")

# 1. OUTAGE SHEET: WIDE-TO-LONG TRANSFORMATION (Narrow table conversion)
# In the raw data, each row is "plant × day" and columns contain hourly values (0–23).
# The required format for the analysis is "plant × date × hour".
# This allows each hour to be matched with YAL and enables creation of outage_dummy etc.

ariza_long <- ariza_raw %>%
  pivot_longer(
    cols = 4:ncol(.),
    names_to  = "saat_raw",
    values_to = "ariza_mw"
  ) %>%
  mutate(
    saat     = suppressWarnings(as.numeric(gsub("[^0-9]", "", saat_raw))),
    tarih    = as.Date(tarih),
    ariza_mw = as.numeric(ariza_mw)
  ) %>%
  select(santral, kaynak, tarih, saat, ariza_mw)

# Fixed plant-fuel mapping (plant's fuel type)
santral_kaynak <- ariza_long %>%
  group_by(santral) %>%
  summarise(kaynak = first(kaynak), .groups = "drop")


# The data format has been converted to: plant | fuel | date | hour | outage_mw

# 1.2. INSTRUCTION SHEET: CLEANING YAL INSTRUCTIONS
# The instruction sheet contains YAL instruction volumes (MWh).
# This dataset is prepared at date + hour level and matched with the outage dataset.
# Here, YAL is interpreted as "issued YAL instruction", i.e., the variable assumed to trigger behavior.

yal_raw <- read_excel(excel_path, sheet = "Talimat")
colnames(yal_raw)[1:3] <- c("tarih", "saat", "yal_mwh")

yal_clean <- yal_raw %>%
  mutate(
    tarih   = as.Date(tarih),
    saat    = as.numeric(saat),
    yal_mwh = as.numeric(ifelse(is.na(yal_mwh), 0, yal_mwh))
  ) %>%
  select(tarih, saat, yal_mwh)



# The data format has been converted to: date | hour | yal_mwh (YAL instruction in MWh)



# 2. DEFINE THE MASTER UNIVERSE BY THE INSTRUCTION DATA:
# Take ALL days in "Talimat" and expand each day to hours 0:23

talimat_days <- yal_clean %>%
  select(tarih) %>%
  distinct()

talimat_calendar <- talimat_days %>%
  expand_grid(saat = 0:23)


# 2.1 ALL PLANTS × (INSTRUCTION CALENDAR) PANEL

santral_list <- santral_kaynak %>% select(santral, kaynak)

panel <- santral_list %>%
  crossing(talimat_calendar)  # plant × date × hour


# 2.2 MERGE OUTAGES INTO THE PANEL (0 if missing)

panel_full <- panel %>%
  left_join(ariza_long, by = c("santral", "kaynak", "tarih", "saat")) %>%
  mutate(ariza_mw = ifelse(is.na(ariza_mw), 0, ariza_mw))


# 2.3 MERGE YAL INTO THE PANEL + CREATE DUMMIES

data_all <- panel_full %>%
  left_join(yal_clean, by = c("tarih", "saat")) %>%
  mutate(
    yal_mwh     = ifelse(is.na(yal_mwh), 0, yal_mwh),
    ariza_dummy = ifelse(ariza_mw > 0, 1, 0),
    yal_dummy   = ifelse(yal_mwh > 0, 1, 0),
    puant       = ifelse(saat %in% 18:22, 1, 0)
  )




# 3. UNIVERSE A: COMPARISON OF YAL vs. NO-YAL (GENERAL BEHAVIOR)

# "Is this plant more likely to report an outage during hours when YAL is issued?"
# In other words, does outage behavior change under YAL vs. no-YAL conditions?
# This answers: "Does this behavior emerge only during instructed hours?"
# "Does this plant generally report more outages when YAL is issued?"

# p_outage|YAL   = P(outage = 1 | YAL = 1)
# p_outage|noYAL = P(outage = 1 | YAL = 0)
# Example: if p_yal = 0.6 and p_noyal = 0.02 → "Outage in 6 out of 10 hours with instruction,
# but less than 1 in 50 hours without instruction."



## Exposure threshold (YAL-hours):
## Minimum number of YAL hours a plant must be exposed to in order to be analyzed
min_yal_hours <- 1000  


ariza_prob_full <- data_all %>%
  group_by(santral) %>%
  summarise(
    p_ariza_yal    = mean(ariza_dummy[yal_dummy == 1], na.rm = TRUE),
    p_ariza_noyal  = mean(ariza_dummy[yal_dummy == 0], na.rm = TRUE),
    fark           = p_ariza_yal - p_ariza_noyal,
    n_yal          = sum(yal_dummy == 1, na.rm = TRUE),
    n_noyal        = sum(yal_dummy == 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(fark))


# For each plant:
# p_ariza_yal: "Outage probability when YAL is present" — share of instructed hours with outage
# p_ariza_noyal: "Outage probability when YAL is absent"
# fark: behavioral jump — how much the probability increases under YAL
# n_yal, n_noyal: statistical reliability (if small, interpret cautiously)
# For some plants, the probability of reporting an outage during YAL hours is substantially higher
# than during non-YAL hours. (Exposure / number of observations matters for reliability.)


# 3.1 Fisher test: Is there a statistical association between YAL (yes/no) and outages?
## Why?
## - We observe probability differences, but could these be random?
## - We test the association between "YAL yes/no" and "Outage yes/no" using a 2×2 table.
# For each plant, build the table:
#         YAL=0   YAL=1
# outage=0   a      b
# outage=1   c      d

# Fisher test:
# H0: outage and YAL are independent
# H1: outage and YAL are dependent

# If p_fisher < 0.05: "For this plant, there is a statistically significant association
# between YAL presence and outage occurrence."

fisher_test_santral <- function(df) {
  tab <- table(df$ariza_dummy, df$yal_dummy)
  if (!all(dim(tab) == c(2, 2))) return(NA_real_)
  if (any(tab < 1)) return(NA_real_)
  fisher.test(tab)$p.value
}

ariza_fisher_full <- data_all %>%
  group_by(santral) %>%
  summarise(
    p_fisher = fisher_test_santral(cur_data()),
    .groups = "drop"
  )

## Interpretation:
## - For plants with p_fisher < 0.05,
##   there is a statistical relationship between "YAL yes/no" and "Outage yes/no".
# NA means the data structure is not suitable for the test (e.g., extreme cases like
# always outage when YAL, never otherwise), but even that may be a behavioral signal.


# 4. UNIVERSE B: ONLY HOURS WITH YAL (DECISION ENVIRONMENT)
# Why do we need this universe?
# "When an instruction is issued, does the plant declare an outage to avoid compliance?"
# Non-YAL hours add noise. The decision problem emerges at the moment of YAL.
# Therefore, we restrict the analysis to:
# "yal_dummy == 1" i.e., hours when an instruction exists.

# We only look at hours with YAL. Plants with very few YAL hours (e.g., 200) are dropped
# to avoid unstable inference.

data_yal <- data_all %>% filter(yal_dummy == 1)


## In this universe:
## - Each row is an hour when YAL was issued.
## - ariza_dummy indicates whether the plant entered outage in that YAL hour.


# YAL exposure (number of YAL hours per plant)
## - Results are noisy if a plant has very few YAL hours.
##   Thus plants below "min_yal_hours" are excluded.


yal_exposure <- data_yal %>%
  group_by(santral) %>%
  summarise(n_yal_hours = n(), .groups = "drop")

santral_keep <- yal_exposure %>%
  filter(n_yal_hours >= min_yal_hours) %>%
  pull(santral)

data_yal_filt <- data_yal %>%
  filter(santral %in% santral_keep)


## Now data_yal_filt:
# YAL is present AND the plant has sufficient exposure (observations) in the YAL-hour universe

# 3.1. Outage probability during YAL hours
# Conditional probability: P(outage | YAL-hour)
# Answers: "During instructed hours, how often does this plant enter outage?"

ariza_prob_yal <- data_yal_filt %>%
  group_by(santral) %>%
  summarise(
    p_ariza_yal = mean(ariza_dummy, na.rm = TRUE),
    n_yal       = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(p_ariza_yal))


# This is: p_outage|YAL-hour = (# of YAL hours with outage=1) / (total YAL hours)
# Example: p_ariza_yal = 0.40 → "The plant enters outage in 4 out of 10 instructed hours."
# When combined with p_ariza_noyal from ariza_prob_full:
# "Almost no outages without YAL, but 40% with YAL" is a very strong behavioral signal.


# 4.1. Logit model – “Does outage probability increase as YAL volume increases?”


## - Dependent variable: ariza_dummy (0/1)
## - Independent variables: yal_mwh (instruction volume), peak indicator, hour effects
## - "Does a larger YAL instruction significantly increase the probability of outage reporting?"

# This goes beyond YAL yes/no: “As the magnitude of YAL increases, does the plant become
# more likely to report an outage?”

safe_logit_by_santral <- function(df) {
  fit <- try(
    glm(ariza_dummy ~ yal_mwh + puant + factor(saat),
        family = binomial, data = df),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) {
    return(tibble(term = "yal_mwh", estimate = NA_real_, p.value = NA_real_))
  }
  tidy(fit) %>%
    filter(term == "yal_mwh") %>%
    select(term, estimate, p.value)
}

logit_results <- data_yal_filt %>%
  group_by(santral) %>%
  group_modify(~ safe_logit_by_santral(.x)) %>%
  ungroup()


# For each plant:
# beta_yal (estimate): If positive, higher YAL volume increases outage probability.
#                     If negative, higher YAL reduces outage probability (usually unexpected).
# p_logit (p.value): < 0.05 → “The effect is statistically significant.”
# Interpretation: “As the issued YAL volume increases, the plant significantly increases the
# probability of reporting an outage.”




# 5. PLACEBO: YAL_LEAD1
# Placebo test to weaken reverse causality concerns.
# Potential objection: "Is YAL issued because of outages?"
# We shift YAL one hour forward and test:
# "Does next hour’s YAL explain today’s outage?"
# This should be illogical; the coefficient should be insignificant.
# If future YAL does NOT explain current outage, the direction of the story is strengthened.

data_yal_placebo <- data_yal_filt %>%
  group_by(santral) %>%
  arrange(tarih, saat, .by_group = TRUE) %>%
  mutate(yal_lead1 = lead(yal_mwh, 1)) %>%
  ungroup()

safe_logit_placebo <- function(df) {
  fit <- try(
    glm(ariza_dummy ~ yal_lead1 + puant + factor(saat),
        family = binomial, data = df),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) {
    return(tibble(term = "yal_lead1", estimate = NA_real_, p.value = NA_real_))
  }
  tidy(fit) %>%
    filter(term == "yal_lead1") %>%
    select(term, estimate, p.value)
}

placebo_results <- data_yal_placebo %>%
  group_by(santral) %>%
  group_modify(~ safe_logit_placebo(.x)) %>%
  ungroup()


# If p_placebo is generally insignificant (p>0.1): the reverse-causality explanation
# (outage → YAL) becomes less convincing.
# If the main model has significant beta_yal (yal_mwh), but placebo is insignificant:
# the argument “YAL explains outage behavior” is strengthened.



## 6. RISK TABLE – BEHAVIORAL SUMMARY

## For each plant:
## - Outage probability when YAL is present
## - YAL vs. no-YAL difference
## - Logit results (beta_yal and p-value)
## - Placebo test outputs
## are combined into a single table.
## A composite “suspiciousness / behavioral risk” score is also constructed.

yal_expo_used <- yal_exposure %>%
  filter(santral %in% santral_keep)

final_table <- ariza_prob_full %>%
  left_join(yal_expo_used,       by = "santral") %>%
  left_join(ariza_fisher_full,   by = "santral") %>%
  left_join(logit_results,       by = "santral") %>%
  left_join(
    placebo_results %>% rename(estimate_placebo = estimate, p_placebo = p.value),
    by = "santral"
  ) %>%
  rename(beta_yal = estimate, p_logit = p.value) %>%
  mutate(
    # Main signal: outage probability difference (YAL vs no-YAL)
    p_fark        = p_ariza_yal - p_ariza_noyal,
    # Exposure-weighted difference
    weighted_fark = p_fark * log1p(n_yal),
    # Exposure-weighted outage probability during YAL hours
    # What is weighted_p_ariza_yal?
    # weighted_p_outage_YAL = p_outage|YAL × log(1 + n_YAL)
    # p_outage|YAL: outage rate during YAL hours
    # n_YAL: number of YAL hours (exposure)
    # Purpose:
    # Consider two plants with the same outage rate:
    # - 40% outages over 300 YAL hours
    # - 40% outages over 20 YAL hours
    # The 300-hour evidence is more convincing; log(1+n_yal) captures this.
    # So: weighted_p_ariza_yal = “outage behavior during YAL” × “how often it is observed”
    z_p_fark        = as.numeric(scale(p_fark)),
    z_weighted_fark = as.numeric(scale(weighted_fark)),
    z_beta_yal      = as.numeric(scale(beta_yal)),
    flag_logit_sig   = ifelse(p_logit   < 0.05, 1, 0),
    flag_placebo_sig = ifelse(p_placebo < 0.05, 1, 0),
    risk_score =
      z_p_fark +
      0.5 * z_weighted_fark +
      z_beta_yal +
      flag_logit_sig -
      flag_placebo_sig
  ) %>%
  arrange(desc(risk_score))


# 12) EXPORT

export_list <- list(
  "01_ariza_prob_full"   = ariza_prob_full,
  "02_ariza_fisher"      = ariza_fisher_full,
  "03_yal_exposure"      = yal_exposure,
  "04_ariza_prob_yal"    = ariza_prob_yal,
  "05_logit_results"     = logit_results,
  "06_placebo_results"   = placebo_results,
  "07_final_table"       = final_table
)

write_xlsx(export_list, path = "YAL_Varken_Ariza_Analiz_GenelEvren12.xlsx")


library(ggplot2)

ggplot(final_table, aes(x = risk_score)) +
  geom_histogram(bins = 40, fill = "grey70", color = "white") +
  geom_vline(xintercept = quantile(final_table$risk_score, 0.90, na.rm = TRUE),
             linetype = "dashed", color = "red") +
  labs(
    title = "Distribution of Plant Risk Scores Based on Outage Behavior During YAL Hours",
    x = "Risk Score",
    y = "Number of Plants"
  ) +
  theme_minimal()




library(dplyr)
library(ggplot2)

# Use the average outage probability as baseline (during YAL hours)
final_table_f <- final_table %>%
  mutate(
    P_bar = p_ariza_yal,  # observed rate in your table
    # Marginal effect per 1 MW
    me_1mw = beta_yal * P_bar * (1 - P_bar),
    # Percentage-point effect for 100 MW
    me_100mw_pp = 100 * me_1mw
  )

final_table_f <- final_table_f %>%
  mutate(
    flag_separation = abs(beta_yal) > 1
  )

table(final_table_f$flag_separation)


ggplot(final_table_f %>% filter(!flag_separation),
       aes(beta_yal, me_100mw_pp)) +
  geom_point(alpha = 0.6) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "YAL Coefficient (beta_yal)",
    y = "Increase in Outage Probability per 100 MW of YAL (percentage points)",
    title = "Marginal Effect of YAL Intensity on Outage Probability"
  ) +
  theme_minimal()




write_xlsx(final_table_f, path = "grafik.xlsx")
