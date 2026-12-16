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
  chisq_summary(cc_feat, "pay_status_sep")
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

# Finding: All four variables are statistically significant (p < 0.001),
# but this mainly reflects the large sample (n = 30,000).
# Effect sizes tell a different story: September repayment status has a
# moderate association with default (Cramer's V = 0.42), while education,
# marriage, and age are all negligible (V < 0.1).
# Repayment behavior matters far more than demographics.