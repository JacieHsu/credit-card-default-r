library(pROC)
library(broom)

# =========================================================
# Setup
# =========================================================
source("R/02_features.R")

# =========================================================
# 1. Train/test split (70/30)
# =========================================================
set.seed(42)    # makes the random split reproducible
train_idx <- sample(nrow(cc_feat), size = round(0.7 * nrow(cc_feat)))
train <- cc_feat[train_idx, ]
test  <- cc_feat[-train_idx, ]

# Check: default rates should be similar in both sets
tibble(
  set = c("train", "test"),
  n = c(nrow(train), nrow(test)),
  default_rate_pct = round(c(mean(train$default_payment_next_month),
                             mean(test$default_payment_next_month)) * 100, 2)
)

# =========================================================
# 2. Logistic regression models
# =========================================================
# Sex is excluded on purpose: US fair lending law (ECOA) prohibits
# using sex in credit decisions.

# M1: demographics only
m1 <- glm(default_payment_next_month ~ education + marriage + age_group,
          data = train, family = binomial)

# M2: demographics + September repayment status
m2 <- glm(default_payment_next_month ~ education + marriage + age_group +
            pay_status_sep,
          data = train, family = binomial)

# M3: demographics + September repayment status + 6-month late count
m3 <- glm(default_payment_next_month ~ education + marriage + age_group +
            pay_status_sep + months_late_6m,
          data = train, family = binomial)

# M4: demographics + September repayment status + 6-month late count + Credit limit
m4 <- glm(default_payment_next_month ~ education + marriage + age_group +
            pay_status_sep + months_late_6m + I(limit_bal / 10000),
          data = train, family = binomial)

# =========================================================
# 3. Evaluate on the test set with AUC
# =========================================================
# Helper: predict default probability on the test set and return AUC
get_auc <- function(model) {
  pred <- predict(model, newdata = test, type = "response")
  as.numeric(auc(roc(test$default_payment_next_month, pred, quiet = TRUE)))
}

auc_results <- tibble(
  model = c("M1: Demographics",
            "M2: + September status",
            "M3: + 6-month late count",
            "M4: + Credit limit"),
  auc = round(c(get_auc(m1), get_auc(m2), get_auc(m3), get_auc(m4)), 3)
)

auc_results

# =========================================================
# 4. Are the AUC gains real? DeLong's test
# =========================================================
# Both models are evaluated on the same test set, so the test is paired.
get_roc <- function(model) {
  pred <- predict(model, newdata = test, type = "response")
  roc(test$default_payment_next_month, pred, quiet = TRUE)
}

roc_m1 <- get_roc(m1)
roc_m2 <- get_roc(m2)
roc_m3 <- get_roc(m3)
roc_m4 <- get_roc(m4)

delong_results <- tibble(
  comparison = c("M1 -> M2", "M2 -> M3", "M3 -> M4"),
  auc_gain = round(c(auc(roc_m2) - auc(roc_m1),
                     auc(roc_m3) - auc(roc_m2),
                     auc(roc_m4) - auc(roc_m3)), 3),
  p_value = c(roc.test(roc_m1, roc_m2)$p.value,
              roc.test(roc_m2, roc_m3)$p.value,
              roc.test(roc_m3, roc_m4)$p.value)
) |>
  mutate(p_value = if_else(p_value < 0.001, "< 0.001",
                           as.character(round(p_value, 3))))

delong_results

# Finding: Demographics alone barely beat chance (AUC = 0.551).
# Adding September repayment status raises AUC by 0.177 to 0.729,
# more than three times the predictive power demographics add over chance.
# The 6-month late count (+0.024) and credit limit (+0.011) add smaller
# but statistically significant gains (DeLong p < 0.001; large test set).
# M3 is preferred for new applicants or cross-bank use because it relies
# only on repayment history visible in credit bureau records.
# M4 (AUC = 0.764) suits monitoring existing cardholders, but note that
# credit limit partly reflects the bank's own earlier risk assessment.