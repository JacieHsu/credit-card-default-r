library(broom)

# =========================================================
# Setup: load cleaned data and features (no charts needed)
# =========================================================
source("R/02_features.R")

# =========================================================
# 1. Chi-square test: education vs default
# =========================================================
edu_table <- table(cc_feat$education, cc_feat$default_status)
edu_table                          # observed counts

edu_test <- chisq.test(edu_table)
edu_test

# Expected counts if education and default were unrelated
round(edu_test$expected)

# =========================================================
# 2. Helper function: chi-square test + Cramer's V
# =========================================================
# Input: a data frame and the name of a categorical variable
# Output: one row with test statistic, p-value, and effect size
chisq_summary <- function(data, var) {
  tab <- table(data[[var]], data$default_status)
  test <- chisq.test(tab)
  chi_sq <- unname(test$statistic)
  
  tibble(
    variable  = var,
    chi_sq    = round(chi_sq, 1),
    df        = unname(test$parameter),
    p_value   = test$p.value,
    # Cramer's V = sqrt(chi-square / (n * (min(rows, cols) - 1)))
    cramers_v = round(sqrt(chi_sq / (sum(tab) * (min(dim(tab)) - 1))), 3)
  )
}

chi_results <- bind_rows(
  chisq_summary(cc_feat, "education"),
  chisq_summary(cc_feat, "marriage"),
  chisq_summary(cc_feat, "age_group"),
  chisq_summary(cc_feat, "pay_status_sep"),
  chisq_summary(cc_feat, "months_late_6m")
) |>
  arrange(desc(cramers_v)) |>
  mutate(
    # Show tiny p-values as "< 0.001" instead of 0 or scientific notation
    p_value = if_else(p_value < 0.001, "< 0.001",
                      as.character(round(p_value, 3))),
    strength = case_when(
      cramers_v < 0.1 ~ "Negligible",
      cramers_v < 0.3 ~ "Weak",
      cramers_v < 0.5 ~ "Moderate",
      TRUE            ~ "Strong"
    )
  )

chi_results

# Finding: All five variables are statistically significant (p < 0.001),
# but this mainly reflects the large sample (n = 30,000).
# Effect sizes tell a different story: repayment behavior has a moderate
# association with default (September status V = 0.42; 6-month late
# count V = 0.41), while education, age, and marriage are all
# negligible (V < 0.1).
# The two repayment variables are similarly strong and overlap
# (September is one of the six months).

# =========================================================
# 3. Helper function: Wilcoxon rank-sum test + effect sizes
# =========================================================
# Compares a numeric variable between non-defaulters and defaulters.
# Uses ranks instead of raw values, so it is robust to skew and outliers.
wilcox_summary <- function(data, var) {
  x <- data[[var]][data$default_status == "Did not default"]
  y <- data[[var]][data$default_status == "Defaulted"]
  
  test <- wilcox.test(x, y)
  w <- unname(test$statistic)
  
  # Probability that a random non-defaulter has a higher value
  # than a random defaulter (0.5 = no difference)
  p_sup <- w / (length(x) * length(y))
  
  tibble(
    variable          = var,
    median_no_default = median(x),
    median_default    = median(y),
    p_value           = test$p.value,
    prob_superiority  = round(p_sup, 3),
    rank_biserial     = round(2 * p_sup - 1, 3)   # ranges from -1 to 1
  )
}

wilcox_results <- bind_rows(
  wilcox_summary(cc_feat, "limit_bal"),
  wilcox_summary(cc_feat, "age")
) |>
  mutate(p_value = if_else(p_value < 0.001, "< 0.001",
                           as.character(round(p_value, 3))))

wilcox_results

# For comparison only: t-test compares means, which are pulled up by
# the long right tail of high credit limits
t.test(limit_bal ~ default_status, data = cc_feat)
# Result: means also differ (NT$178,100 vs NT$130,110; p < 0.001), but
# the Wilcoxon test is reported because it reflects typical clients
# rather than the long right tail.

# Finding: Clients who did not default tend to have higher credit limits
# (median NT$150,000 vs NT$90,000; p < 0.001). If we pick one
# non-defaulter and one defaulter at random, the non-defaulter has the
# higher limit about 62% of the time (rank-biserial r = 0.24, weak).
# Age shows no meaningful difference (probability close to 0.50),
# consistent with the chi-square result for age groups.