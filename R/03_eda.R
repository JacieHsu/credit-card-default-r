library(scales)

# =========================================================
# Setup: load cleaned data and features
# =========================================================
source("R/02_pay_status.R")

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
# Step 1: summarise the data first
rate_by_status <- cc_feat |>
  group_by(pay_status_sep) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month)  # keep as proportion (0-1)
  )

# Step 2: build the chart layer by layer
p1 <- ggplot(rate_by_status, aes(x = pay_status_sep, y = default_rate)) +
  geom_col(fill = "#2E6DB4", width = 0.6) +
  # Value labels above each bar
  geom_text(aes(label = percent(default_rate, accuracy = 0.1)),
            vjust = -0.5, size = 3.5) +
  # Reference line: overall default rate
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
  scale_x_discrete(labels = label_wrap(12)) +           # wrap long labels
  scale_y_continuous(labels = percent,                  # 0.3 -> 30%
                     limits = c(0, 0.8),
                     expand = c(0, 0)) +                # bars start at the axis
  labs(
    title = "Default risk jumps once a client falls behind on payments",
    subtitle = "Default rate by September repayment status (n = 30,000)",
    x = NULL,
    y = "Default rate",
    caption = "Dashed line: overall default rate (22.1%)\nSource: UCI Default of Credit Card Clients"
  ) +
  theme_report

p1

# Step 3: save the chart
ggsave("images/01_default_by_pay_status.png", p1,
       width = 8, height = 5, dpi = 300)

# =========================================================
# Chart 2: Default rate by number of late months
# =========================================================
# Step 1: summarise the data first
rate_by_late <- cc_feat |>
  group_by(months_late_6m) |>
  summarise(
    n = n(),
    default_rate = mean(default_payment_next_month)
  )

# Step 2: build the chart layer by layer
p2 <- ggplot(rate_by_late, aes(x = factor(months_late_6m), y = default_rate)) +
  geom_col(fill = "#2E6DB4", width = 0.6) +
  # Value labels above each bar
  geom_text(aes(label = percent(default_rate, accuracy = 0.1)),
            vjust = -0.5, size = 3.5) +
  # Reference line: overall default rate
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "grey50") +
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

# Step 3: save the chart
ggsave("images/02_default_by_late_months.png", p2,
       width = 8, height = 5, dpi = 300)