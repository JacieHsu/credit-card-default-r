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