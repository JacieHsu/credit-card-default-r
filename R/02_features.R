# =========================================================
# Setup: load and clean data from the previous script
# =========================================================
source("R/01_load.R")

# =========================================================
# 1. Explore payment status in the most recent month (pay_0 = September)
# =========================================================
cc_clean |>
  group_by(pay_0) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# =========================================================
# 2. Verify meaning of undocumented codes (-2, 0)
#    using the September bill amount (bill_amt1)
# =========================================================
cc_clean |>
  filter(pay_0 %in% c(-2, -1, 0)) |>
  group_by(pay_0) |>
  summarise(
    n = n(),
    median_bill = median(bill_amt1),
    pct_bill_zero = round(mean(bill_amt1 == 0) * 100, 1),
    pct_bill_negative = round(mean(bill_amt1 < 0) * 100, 1)
  )

# =========================================================
# 3. Create payment status categories for September (pay_0)
# =========================================================
# -2 and 0 are undocumented. Interpretation is based on bill_amt1:
#   -2: bills are mostly zero, negative, or small -> no balance / low activity
#    0: all bills positive with high median -> revolving credit
# Delays of 2+ months are combined: default rates are all high and
# individual groups (3-8) are too small to be stable.
cc_feat <- cc_clean |>
  mutate(
    pay_status_sep = case_when(
      pay_0 == -2 ~ "No balance / low activity",
      pay_0 == -1 ~ "Paid in full",
      pay_0 == 0  ~ "Revolving",
      pay_0 == 1  ~ "1 month late",
      pay_0 >= 2  ~ "2+ months late"
    ),
    pay_status_sep = factor(pay_status_sep,
                            levels = c("No balance / low activity",
                                       "Paid in full", "Revolving",
                                       "1 month late", "2+ months late")),
    # Number of months (out of the last 6) with a payment delay of 1+ months
    # Note: use pay_0:pay_6, not starts_with("pay_"), which would also
    # select the payment amount columns (pay_amt1-6)
    months_late_6m = rowSums(across(pay_0:pay_6, ~ .x >= 1)),
    # Age groups (10-year bands); right = FALSE means [21, 30), [30, 40), ...
    age_group = cut(age,
                    breaks = c(21, 30, 40, 50, 60, Inf),
                    labels = c("21-29", "30-39", "40-49", "50-59", "60+"),
                    right = FALSE),
    # Readable label for the target variable, used in charts
    default_status = if_else(default_payment_next_month == 1,
                             "Defaulted", "Did not default"),
    default_status = factor(default_status,
                            levels = c("Did not default", "Defaulted"))
  )

# Check the result
cc_feat |>
  group_by(pay_status_sep) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# Finding: Default risk rises sharply once a client falls behind.
# Clients 1 month late default at 33.9%, about twice the rate of those
# who paid in full (16.8%); clients 2+ months late default at 69.6%.
# Clients with no balance (13.2%) or revolving balances (12.8%)
# have the lowest default rates.

# Open question: why do revolving clients default less than
# those who paid in full? Explore in Stage 2.

# =========================================================
# 4. Default rate by number of late months (last 6 months)
# =========================================================
cc_feat |>
  group_by(months_late_6m) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# Fair comparison: no delay in September only (pay_0 <= 0)
cc_feat |>
  filter(pay_0 <= 0) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 2)
  )

# Finding: Default risk rises sharply with the first late payment.
# Clients who were late once in the last 6 months default at 29.8%,
# about 2.5x the rate of clients with no late payments (11.7%).
# Clients who were late in all 6 months default at 70.3%.
# A longer history identifies low-risk clients better: clients with
# no late payments in 6 months default at 11.7%, vs 13.8% for clients
# with no late payment in September alone (2.1 percentage points lower).
