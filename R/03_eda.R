library(scales)

# =========================================================
# Setup: load cleaned data and features
# =========================================================
source("R/02_features.R")

# Overall default rate, used as a reference line in charts
overall_rate <- mean(cc_feat$default_payment_next_month)

# Shared chart style, applied to every chart in this report
theme_report <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.x = element_blank(),   # remove vertical grid
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

# =========================================================
# Chart 1: Default rate by September repayment status
# =========================================================
rate_by_status <- cc_feat |>
  group_by(pay_status_sep) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month)  
  )

p1 <- ggplot(rate_by_status, aes(x = pay_status_sep, y = default_rate)) +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
  geom_col(fill = "#2E6DB4", width = 0.6) +
  geom_label(aes(label = percent(default_rate, accuracy = 0.1)),
             vjust = -0.3, size = 3.5,
             fill = "white", label.size = 0) +
  scale_x_discrete(labels = label_wrap(12)) +          
  scale_y_continuous(labels = percent,           
                     limits = c(0, 0.8),
                     expand = c(0, 0)) +                
  labs(
    title = "Default risk jumps once a client falls behind on payments",
    subtitle = "Default rate by September repayment status (n = 30,000)",
    x = NULL,
    y = "Default rate",
    caption = "Dashed line: overall default rate (22.1%)\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report

p1

ggsave("images/01_default_by_pay_status.png", p1,
       width = 8, height = 5, dpi = 300)

# =========================================================
# Chart 2: Default rate by number of late months
# =========================================================
rate_by_late <- cc_feat |>
  group_by(months_late_6m) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month)
  )

p2 <- ggplot(rate_by_late, aes(x = factor(months_late_6m), y = default_rate)) +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
  geom_col(fill = "#2E6DB4", width = 0.6) +
  geom_label(aes(label = percent(default_rate, accuracy = 0.1)),
             vjust = -0.3, size = 3.5,
             fill = "white", label.size = 0) +
  scale_y_continuous(labels = percent,                  
                     limits = c(0, 0.8),
                     expand = c(0, 0)) +                
  labs(
    title = "Default risk rises sharply with the first late payment",
    subtitle = "Default rate by number of late months in the last 6 months (n = 30,000)",
    x = "Number of late months (last 6 months)",
    y = "Default rate",
    caption = "Dashed line: overall default rate (22.1%)\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report

p2

ggsave("images/02_default_by_late_months.png", p2,
       width = 8, height = 5, dpi = 300)

# =========================================================
# Chart 3: Default rate by education group
# =========================================================
rate_by_edu <- cc_feat |>
  group_by(education) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month)
  ) |>
  mutate(label = paste0(education, "\n(n = ", comma(n), ")"),
         label = fct_inorder(label))   

p3 <- ggplot(rate_by_edu, aes(x = label, y = default_rate)) +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
  geom_col(fill = "#2E6DB4", width = 0.6) +
  geom_label(aes(label = percent(default_rate, accuracy = 0.1)),
             vjust = -0.3, size = 3.5,
             fill = "white", label.size = 0) +
  scale_y_continuous(labels = percent,
                     limits = c(0, 0.8),
                     expand = c(0, 0)) +
  labs(
    title = "Clients with less education default slightly more often",
    subtitle = "Default rate by education level (n = 30,000)",
    x = "Education group",
    y = "Default rate",
    caption = "Dashed line: overall default rate (22.1%)\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report

p3

ggsave("images/03_default_by_education.png", p3,
       width = 8, height = 5, dpi = 300)

# =========================================================
# Chart 4: Default rate by age group
# =========================================================
rate_by_age <- cc_feat |>
  group_by(age_group) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month)
  ) |>
  mutate(label = paste0(age_group, "\n(n = ", comma(n), ")"),
         label = fct_inorder(label))

p4 <- ggplot(rate_by_age, aes(x = label, y = default_rate)) +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
  geom_col(fill = "#2E6DB4", width = 0.6) +
  geom_label(aes(label = percent(default_rate, accuracy = 0.1)),
             vjust = -0.3, size = 3.5,
             fill = "white", label.size = 0) +
  scale_y_continuous(labels = percent,
                     limits = c(0, 0.8),
                     expand = c(0, 0)) +
  labs(
    title = "Default rates vary only modestly across age groups",
    subtitle = "Default rate by age group; 60+ is highest (28.3%) but has only 339 clients",
    x = "Age group",
    y = "Default rate",
    caption = "Dashed line: overall default rate (22.1%)\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report

p4

ggsave("images/04_default_by_age.png", p4,
       width = 8, height = 5, dpi = 300)

# =========================================================
# Chart 5: Credit limit distribution by default status
# =========================================================
limit_summary <- cc_feat |>
  group_by(default_status) |>
  summarise(
    n = n(),
    median_limit = median(limit_bal),
    mean_limit = round(mean(limit_bal)),
    q1 = quantile(limit_bal, 0.25), 
    q3 = quantile(limit_bal, 0.75)   
  )

limit_summary

p5 <- ggplot(cc_feat, aes(x = default_status, y = limit_bal)) +
  geom_boxplot(width = 0.5, fill = "#2E6DB4", alpha = 0.3,
               outlier.alpha = 0.2) +           # fade outliers
  # Label the median next to each box
  geom_label(data = limit_summary,
             aes(y = median_limit,
                 label = paste0("Median: NT$", comma(median_limit))),
             nudge_x = 0.27, hjust = 0, size = 3.5,
             fill = "white", label.size = 0) +
  scale_x_discrete(expand = expansion(add = c(0.6, 1.1))) +
  scale_y_continuous(labels = label_comma(prefix = "NT$"),
                     limits = c(0, NA),  
                     expand = expansion(mult = c(0, 0.05))) +
  labs(
    title = "Clients who defaulted had credit limits about 40% lower",
    subtitle = "Credit limit distribution by default status (n = 30,000)",
    x = NULL,
    y = "Credit limit",
    caption = "Box: middle 50% of clients; line: median; dots: unusually high limits\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report

p5

ggsave("images/05_limit_by_default.png", p5,
       width = 8, height = 5, dpi = 300)

# Finding: Clients who defaulted had lower credit limits
# (median NT$90,000 vs NT$150,000, about 40% lower).
# This does not mean low limits cause default. The bank sets limits
# based on its own risk assessment, so a low limit likely reflects
# higher credit risk that the bank had already identified.
# Implication: raising limits would not be expected to reduce defaults.

# =========================================================
# Chart 6: Why do revolving clients default less than
#          those who paid in full?
# =========================================================
hypothesis_check <- cc_feat |>
  filter(pay_0 <= 0) |>
  group_by(pay_status_sep) |>
  summarise(
    n = n(),
    default_rate_pct = round(mean(default_payment_next_month) * 100, 1),
    median_limit = median(limit_bal),            # Hypothesis 1: credit limit
    median_age = median(age),                    # Hypothesis 2: age
    # Hypothesis 3: share with any late payment in Apr-Aug (pay_2 to pay_6)
    pct_past_late = round(mean(if_any(pay_2:pay_6, ~ .x >= 1)) * 100, 1)
  )

hypothesis_check

rate_by_history <- cc_feat |>
  filter(pay_0 <= 0) |>
  mutate(
    pay_status_sep = fct_drop(pay_status_sep),   # drop the two "late" levels
    past_late = if_else(if_any(pay_2:pay_6, ~ .x >= 1),
                        "Late at least once in Apr-Aug",
                        "Never late in Apr-Aug"),
    past_late = factor(past_late,
                       levels = c("Never late in Apr-Aug",
                                  "Late at least once in Apr-Aug"))
  ) |>
  group_by(pay_status_sep, past_late) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month),
    .groups = "drop"
  )

rate_by_history

p6 <- ggplot(rate_by_history,
             aes(x = pay_status_sep, y = default_rate, fill = past_late)) +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  geom_label(aes(label = percent(default_rate, accuracy = 0.1),
                 group = past_late),               # needed so labels dodge too
             position = position_dodge(width = 0.7),
             vjust = -0.3, size = 3.2,
             fill = "white", label.size = 0) +
  scale_fill_manual(values = c("Never late in Apr-Aug" = "#257de0",
                               "Late at least once in Apr-Aug" = "#f47230")) +
  scale_x_discrete(labels = label_wrap(12)) +
  scale_y_continuous(labels = percent,
                     limits = c(0, 0.8),
                     expand = c(0, 0)) +
  labs(
    title = "Past late payments about double default risk",
    subtitle = "Default rate by September status and earlier payment history\n(clients not late in September, n = 23,182)",
    x = NULL,
    y = "Default rate",
    fill = NULL,
    caption = "Dashed line: overall default rate (22.1%)\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report +
  theme(legend.position = "top")

p6

ggsave("images/06_default_by_history.png", p6,
       width = 8, height = 5, dpi = 300)

# Finding: Among clients not late in September, those who were late at
# least once in Apr-Aug default about twice as often (e.g. Revolving
# 24.8% vs 10.7%). Past history matters even when the latest month is clean.
#
# Open question (not resolved): Paid in full clients still default more
# than Revolving clients, even with the same payment history
# (13.8% vs 10.7% if never late; 32.0% vs 24.8% if late before).
# Credit limit and age do not explain it either: Paid in full clients
# have higher limits (median NT$200,000 vs NT$120,000) and similar age.
# Possible reasons the data cannot test: -1 clients have very small bills
# (median NT$2,740), and the payment codes are not fully documented.
# -> Report as a limitation.