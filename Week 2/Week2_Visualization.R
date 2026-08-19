# ============================================================
# WEEK 2 - DATA VISUALIZATION AND INSIGHT COMMUNICATION
# Bank Loan Data (cleaned_dataset.csv)
# Intern: Tanishq Saini | Role: R Data Analyst Intern
# ============================================================

# ---- Package installation (run once) ----
# install.packages(c("tidyverse", "scales", "lubridate", "corrplot"))

# ---- Load packages ----
library(tidyverse)
library(scales)
library(lubridate)
library(corrplot)

# ---- Load data ----
loan_data <- read_csv("cleaned_dataset.csv") %>%
  mutate(
    issue_date = as_date(issue_date),
    grade = factor(grade, levels = c("A","B","C","D","E","F","G"), ordered = TRUE),
    loan_status = factor(loan_status, levels = c("Fully Paid","Current","Charged Off")),
    term = factor(trimws(term))
  )

theme_report <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(color = "gray30"),
        legend.position = "right")

grade_colors <- c("A"="#2E5395","B"="#4C72B0","C"="#55A868",
                   "D"="#DD8452","E"="#C44E52","F"="#8172B2","G"="#937860")
status_colors <- c("Fully Paid"="#55A868","Current"="#4C72B0","Charged Off"="#C44E52")

# ============================================================
# Visualization 1: Annual Income Distribution (Raw vs. Log)
# ============================================================
v1a <- ggplot(loan_data, aes(x = annual_income)) +
  geom_histogram(bins = 60, fill = "#4C72B0") +
  scale_x_continuous(labels = label_dollar(scale = 1e-3, suffix = "K")) +
  labs(title = "Annual Income Distribution (Raw)",
       x = "Annual Income", y = "Count", caption = "Source: Bank Loan Dataset") +
  theme_report

v1b <- ggplot(loan_data, aes(x = annual_income_log)) +
  geom_histogram(bins = 60, fill = "#55A868") +
  labs(title = "Annual Income Distribution (Log-Transformed)",
       x = "log(Annual Income)", y = "Count", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v1a); print(v1b)
ggsave("visualization_01a_income_raw.png", v1a, width = 8, height = 5, dpi = 300)
ggsave("visualization_01b_income_log.png", v1b, width = 8, height = 5, dpi = 300)

# ============================================================
# Visualization 2: Loan Amount by Grade
# ============================================================
v2 <- ggplot(loan_data, aes(x = grade, y = loan_amount, fill = grade)) +
  geom_boxplot(show.legend = FALSE) +
  scale_fill_manual(values = grade_colors) +
  scale_y_continuous(labels = label_dollar()) +
  labs(title = "Loan Amount by Credit Grade",
       subtitle = "Higher-risk grades tend to carry larger loans",
       x = "Grade", y = "Loan Amount", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v2)
ggsave("visualization_02_loanamount_by_grade.png", v2, width = 8, height = 5, dpi = 300)

# ============================================================
# Visualization 3: Loan Applications by Purpose
# ============================================================
v3 <- loan_data %>%
  count(purpose) %>%
  ggplot(aes(x = reorder(purpose, n), y = n)) +
  geom_col(fill = "#4C72B0") +
  coord_flip() +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Loan Applications by Purpose",
       subtitle = "Debt consolidation accounts for nearly half of all applications",
       x = NULL, y = "Number of Loans", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v3)
ggsave("visualization_03_purpose.png", v3, width = 9, height = 5.5, dpi = 300)

# ============================================================
# Visualization 4: Loan Status Composition by Grade
# ============================================================
v4 <- loan_data %>%
  count(grade, loan_status) %>%
  group_by(grade) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = grade, y = pct, fill = loan_status)) +
  geom_col() +
  scale_fill_manual(values = status_colors) +
  labs(title = "Loan Status Composition by Grade",
       subtitle = "Charge-off share rises sharply from Grade A to Grade G",
       x = "Grade", y = "% of Loans", fill = "Loan Status",
       caption = "Source: Bank Loan Dataset") +
  theme_report

print(v4)
ggsave("visualization_04_status_by_grade.png", v4, width = 8, height = 5.5, dpi = 300)

# ============================================================
# Visualization 5: Charge-Off Rate by Loan Term
# ============================================================
v5_data <- loan_data %>%
  group_by(term) %>%
  summarise(charge_off_rate = mean(loan_status == "Charged Off") * 100)

v5 <- ggplot(v5_data, aes(x = term, y = charge_off_rate, fill = term)) +
  geom_col(show.legend = FALSE, width = 0.5) +
  geom_text(aes(label = paste0(round(charge_off_rate,1), "%")), vjust = -0.5) +
  scale_fill_manual(values = c("36 months"="#4C72B0", "60 months"="#C44E52")) +
  labs(title = "Charge-Off Rate by Loan Term",
       subtitle = "60-month loans default at roughly twice the rate of 36-month loans",
       x = "Loan Term", y = "Charge-Off Rate (%)", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v5)
ggsave("visualization_05_chargeoff_by_term.png", v5, width = 7, height = 5, dpi = 300)

# ============================================================
# Visualization 6: Monthly Loan Issuance Trend (2021)
# ============================================================
v6_data <- loan_data %>%
  mutate(month = floor_date(issue_date, "month")) %>%
  count(month)

v6 <- ggplot(v6_data, aes(x = month, y = n)) +
  geom_line(color = "#2E5395", linewidth = 1) +
  geom_point(color = "#2E5395", size = 2.5) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Monthly Loan Issuance Volume (2021)",
       subtitle = "Loan volume increased by approximately 85% from January to December",
       x = "Month", y = "Number of Loans Issued", caption = "Source: Bank Loan Dataset") +
  theme_report +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(v6)
ggsave("visualization_06_monthly_trend.png", v6, width = 9, height = 5, dpi = 300)

# ============================================================
# Visualization 7: Interest Rate vs. Loan Amount by Grade
# ============================================================
set.seed(1)
v7_sample <- loan_data %>% slice_sample(n = 3000)

v7 <- ggplot(v7_sample, aes(x = loan_amount, y = int_rate * 100, color = grade)) +
  geom_point(alpha = 0.5, size = 1.3) +
  scale_color_manual(values = grade_colors) +
  scale_x_continuous(labels = label_dollar()) +
  labs(title = "Interest Rate vs. Loan Amount by Credit Grade",
       subtitle = "Grade drives both loan pricing and loan size simultaneously (sample of 3,000 loans)",
       x = "Loan Amount", y = "Interest Rate (%)", color = "Grade",
       caption = "Source: Bank Loan Dataset") +
  theme_report

print(v7)
ggsave("visualization_07_rate_vs_amount.png", v7, width = 9, height = 6, dpi = 300)

# ============================================================
# Visualization 8: Correlation Heatmap
# ============================================================
corr_vars <- loan_data %>%
  select(annual_income_log, dti, installment, int_rate, loan_amount, total_acc, total_payment)

corr_matrix <- cor(corr_vars, use = "complete.obs")

png("visualization_08_correlation_heatmap.png", width = 7, height = 6.5, units = "in", res = 300)
corrplot(corr_matrix, method = "color", addCoef.col = "black",
         tl.col = "black", number.cex = 0.75, col = colorRampPalette(c("#C44E52","white","#2E5395"))(200))
dev.off()

# ============================================================
# Visualization 9: Charge-Off Rate by Verification Status
# ============================================================
v9_data <- loan_data %>%
  group_by(verification_status) %>%
  summarise(charge_off_rate = mean(loan_status == "Charged Off") * 100) %>%
  arrange(charge_off_rate)

v9 <- ggplot(v9_data, aes(x = reorder(verification_status, charge_off_rate), y = charge_off_rate)) +
  geom_col(fill = "#4C72B0", width = 0.5) +
  geom_text(aes(label = paste0(round(charge_off_rate,1), "%")), vjust = -0.5) +
  labs(title = "Charge-Off Rate by Income Verification Status",
       subtitle = "Verified loans show a higher, not lower, charge-off rate",
       x = "Verification Status", y = "Charge-Off Rate (%)", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v9)
ggsave("visualization_09_chargeoff_by_verification.png", v9, width = 7.5, height = 5, dpi = 300)

# ============================================================
# Visualization 10: Top 10 States by Loan Volume
# ============================================================
v10_data <- loan_data %>%
  count(address_state, sort = TRUE) %>%
  slice_head(n = 10)

v10 <- ggplot(v10_data, aes(x = reorder(address_state, n), y = n)) +
  geom_col(fill = "#2E5395") +
  coord_flip() +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Top 10 States by Loan Volume",
       subtitle = "California, New York, and Florida together account for roughly a third of all loans",
       x = "State", y = "Number of Loans", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v10)
ggsave("visualization_10_top_states.png", v10, width = 8, height = 5.5, dpi = 300)

# ============================================================
# Visualization 11: Interest Rate Distribution by Grade
# ============================================================
v11 <- ggplot(loan_data, aes(x = grade, y = int_rate * 100, fill = grade)) +
  geom_violin(show.legend = FALSE, alpha = 0.8) +
  geom_boxplot(width = 0.12, show.legend = FALSE, fill = "white", outlier.shape = NA) +
  scale_fill_manual(values = grade_colors) +
  labs(title = "Interest Rate Distribution by Credit Grade",
       subtitle = "Both the level and spread of interest rates increase with risk grade",
       x = "Grade", y = "Interest Rate (%)", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v11)
ggsave("visualization_11_intrate_distribution.png", v11, width = 8, height = 5.5, dpi = 300)

# ============================================================
# Visualization 12: Log Annual Income by Loan Status
# ============================================================
v12 <- ggplot(loan_data, aes(x = loan_status, y = annual_income_log, fill = loan_status)) +
  geom_boxplot(show.legend = FALSE) +
  scale_fill_manual(values = status_colors) +
  labs(title = "Log Annual Income by Loan Status",
       subtitle = "Income differences across loan outcomes are present but modest",
       x = "Loan Status", y = "log(Annual Income)", caption = "Source: Bank Loan Dataset") +
  theme_report

print(v12)
ggsave("visualization_12_income_by_status.png", v12, width = 7.5, height = 5, dpi = 300)

# ============================================================
# Supporting statistical summaries (used in report narrative)
# ============================================================
loan_data %>% group_by(grade) %>%
  summarise(charge_off_rate = round(mean(loan_status=="Charged Off")*100,2),
            avg_int_rate = round(mean(int_rate)*100,2))

loan_data %>% group_by(term) %>%
  summarise(charge_off_rate = round(mean(loan_status=="Charged Off")*100,2))

loan_data %>% group_by(verification_status) %>%
  summarise(charge_off_rate = round(mean(loan_status=="Charged Off")*100,2))

loan_data %>% group_by(loan_status) %>%
  summarise(median_log_income = round(median(annual_income_log),3))

cor(loan_data$int_rate, loan_data$loan_amount)
