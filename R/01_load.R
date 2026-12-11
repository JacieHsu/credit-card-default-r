library(tidyverse)
library(readxl)
library(janitor)

# =========================================================
# 1. Load data
# =========================================================
# Skip the first row (X1, X2, ... codes); real headers are in row 2
cc <- read_excel("data/default_of_credit_card_clients.xls", skip = 1) |>
  clean_names()

# =========================================================
# 2. Explore raw data
# =========================================================
# Dataset dimensions (rows, columns)
dim(cc)

# Column names and types
glimpse(cc)

# Overall default rate
cc |>
  summarise(
    n = n(),
    n_default = sum(default_payment_next_month),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# Default rate by raw education codes
# Found: codes 0, 5, 6 are undocumented; 0, 4, 5, 6 are all small groups
cc |>
  group_by(education) |>
  summarise(
    n = n(),
    n_default = sum(default_payment_next_month),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# Default rate by raw marriage codes
# Found: code 0 is undocumented; 0 and 3 are both small groups
cc |>
  group_by(marriage) |>
  summarise(
    n = n(),
    n_default = sum(default_payment_next_month),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# =========================================================
# 3. Clean categorical variables
# =========================================================
cc_clean <- cc |>
  mutate(
    # Education: codes 0, 5, 6 are undocumented; 4 = "others".
    # All four groups are small, so combine them into "Other/Unknown".
    education = case_when(
      education == 1               ~ "Graduate school",
      education == 2               ~ "University",
      education == 3               ~ "High school",
      education %in% c(0, 4, 5, 6) ~ "Other/Unknown"
    ),
    # Set the display order (otherwise R sorts alphabetically)
    education = factor(education,
                       levels = c("Graduate school", "University",
                                  "High school", "Other/Unknown")),
    
    # Marriage: code 0 is undocumented; 3 = "others".
    # Both groups are small, so combine them into "Other/Unknown".
    marriage = case_when(
      marriage == 1         ~ "Married",
      marriage == 2         ~ "Single",
      marriage %in% c(0, 3) ~ "Other/Unknown"
    ),
    marriage = factor(marriage,
                      levels = c("Married", "Single", "Other/Unknown"))
  )

# =========================================================
# 4. Check cleaned data
# =========================================================
cc_clean |>
  group_by(education) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )
# Finding: Default rate decreases with education level
# (Graduate 19.2% < University 23.7% < High school 25.2%).
# Other/Unknown (n = 468) is much lower, but the group is small.

cc_clean |>
  group_by(marriage) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )
# Finding: Married clients default more often than single clients (23.5% vs 20.9%).
# Other/Unknown (n = 377) is similar to Married at 23.6%, but the group is small.