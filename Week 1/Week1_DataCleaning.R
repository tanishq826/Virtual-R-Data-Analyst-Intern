# ============================================================
# WEEK 1 - DATA CLEANING AND PRELIMINARY ANALYSIS
# Bank Loan Data (financial_loan.csv)
# Intern: Tanishq Saini | Role: R Data Analyst Intern
# ============================================================

# ============================================================
# 1. LOAD PACKAGES
# ============================================================
library(tidyverse)   # dplyr, ggplot2, tidyr, readr, purrr, stringr
library(janitor)      # cleaning helpers
library(skimr)        # rich summary statistics
library(naniar)        # missing data visualization
library(lubridate)    # date parsing
library(scales)        # number formatting in plots
library(corrplot)      # correlation heatmaps
library(recipes)        # categorical encoding
library(e1071)          # skewness calculation

# ============================================================
# 2. IMPORT DATASET
# ============================================================
loan_data <- read_csv("financial_loan.csv")

# ============================================================
# 3. INITIAL DATA INSPECTION
# ============================================================
dim(loan_data)
nrow(loan_data)
ncol(loan_data)
head(loan_data, 5)
tail(loan_data, 5)
names(loan_data)
str(loan_data)
glimpse(loan_data)
summary(loan_data)
skim(loan_data)

# ============================================================
# 4. DATA QUALITY ASSESSMENT
# ============================================================
colSums(is.na(loan_data))
sort(colMeans(is.na(loan_data))[colMeans(is.na(loan_data)) > 0] * 100, decreasing = TRUE)
gg_miss_var(loan_data)

sum(duplicated(loan_data))
sum(duplicated(loan_data$id))
sum(duplicated(loan_data$member_id))

check_whitespace <- function(x) sum(x != trimws(x), na.rm = TRUE)
loan_data %>%
  select(where(is.character)) %>%
  summarise(across(everything(), check_whitespace)) %>%
  pivot_longer(everything(), names_to = "column", values_to = "whitespace_count") %>%
  filter(whitespace_count > 0)

loan_data %>% count(term)
loan_data %>% count(purpose)
loan_data %>% count(emp_length)
loan_data %>% count(home_ownership)
loan_data %>% count(loan_status)

loan_data %>% filter(annual_income < 0) %>% nrow()
loan_data %>% filter(loan_amount <= 0) %>% nrow()
loan_data %>% filter(dti < 0 | dti > 1) %>% nrow()
loan_data %>% filter(int_rate < 0 | int_rate > 1) %>% nrow()

loan_data %>% summarise(across(c(id, member_id, emp_title), n_distinct))

# ============================================================
# 5. MISSING VALUE TREATMENT
# ============================================================
sum(is.na(loan_data$emp_title))
mean(is.na(loan_data$emp_title)) * 100

loan_data <- loan_data %>%
  mutate(emp_title = trimws(emp_title),
         emp_title = if_else(is.na(emp_title), "Unknown", emp_title))

sum(is.na(loan_data$emp_title))          # expect 0
sum(loan_data$emp_title == "Unknown")    # expect 1438

# ============================================================
# 6. DUPLICATE DETECTION
# ============================================================
nrow(loan_data)
sum(duplicated(loan_data))
sum(duplicated(loan_data$id))
sum(duplicated(loan_data$member_id))
# No duplicates found -> no rows removed

# ============================================================
# 7. DATA TYPE CORRECTION
# ============================================================
loan_data <- loan_data %>%
  mutate(
    issue_date             = dmy(issue_date),
    last_payment_date      = dmy(last_payment_date),
    next_payment_date      = dmy(next_payment_date),
    last_credit_pull_date  = dmy(last_credit_pull_date)
  )

sum(is.na(loan_data$issue_date))
sum(is.na(loan_data$last_payment_date))
sum(is.na(loan_data$next_payment_date))
sum(is.na(loan_data$last_credit_pull_date))

loan_data <- loan_data %>%
  mutate(
    grade                = factor(grade, levels = c("A","B","C","D","E","F","G"), ordered = TRUE),
    sub_grade             = factor(sub_grade),
    home_ownership         = factor(home_ownership),
    verification_status   = factor(verification_status),
    loan_status            = factor(loan_status),
    application_type       = factor(application_type),
    address_state          = factor(address_state),
    emp_length              = factor(emp_length, levels = c("< 1 year","1 year","2 years","3 years",
                                                            "4 years","5 years","6 years","7 years",
                                                            "8 years","9 years","10+ years"), ordered = TRUE)
  )

str(loan_data)

# ============================================================
# 8. CATEGORICAL DATA CLEANING
# ============================================================
loan_data <- loan_data %>%
  mutate(term = trimws(term))
count(loan_data, term)   # expect 36 months: 28237 ; 60 months: 10339

loan_data <- loan_data %>%
  mutate(purpose = str_to_lower(purpose))
count(loan_data, purpose)

loan_data <- loan_data %>%
  mutate(term = factor(term),
         purpose = factor(purpose))

# ============================================================
# 9. OUTLIER DETECTION
# ============================================================
numeric_vars <- c("annual_income", "dti", "installment", "int_rate",
                   "loan_amount", "total_acc", "total_payment")

outlier_summary <- loan_data %>%
  summarise(across(all_of(numeric_vars), list(
    Q1  = ~quantile(.x, 0.25, na.rm = TRUE),
    Q3  = ~quantile(.x, 0.75, na.rm = TRUE)
  ))) %>%
  pivot_longer(everything(), names_to = c("Variable", ".value"), names_sep = "_(?=[^_]+$)") %>%
  mutate(
    IQR   = Q3 - Q1,
    Lower = Q1 - 1.5 * IQR,
    Upper = Q3 + 1.5 * IQR
  )
print(outlier_summary)

loan_data %>%
  select(all_of(numeric_vars)) %>%
  pivot_longer(everything()) %>%
  ggplot(aes(x = name, y = value)) +
  geom_boxplot(outlier.color = "red") +
  facet_wrap(~name, scales = "free") +
  theme_minimal()

loan_data %>%
  mutate(z_income = (annual_income - mean(annual_income)) / sd(annual_income)) %>%
  filter(abs(z_income) > 3) %>%
  nrow()

loan_data %>% arrange(desc(annual_income)) %>%
  select(id, annual_income, loan_amount, loan_status, emp_length) %>%
  head(15)

# ============================================================
# 10. OUTLIER TREATMENT / DATA TRANSFORMATION
# ============================================================
loan_data <- loan_data %>%
  mutate(annual_income_log = log(annual_income))

skewness(loan_data$annual_income)       # ~31.07
skewness(loan_data$annual_income_log)   # ~0.18

p1 <- ggplot(loan_data, aes(x = annual_income)) + geom_histogram(bins = 50) +
  labs(title = "Annual Income (raw)") + theme_minimal()
p2 <- ggplot(loan_data, aes(x = annual_income_log)) + geom_histogram(bins = 50) +
  labs(title = "Annual Income (log-transformed)") + theme_minimal()
print(p1); print(p2)

# ============================================================
# 11. NORMALIZATION / SCALING
# ============================================================
loan_data <- loan_data %>%
  mutate(loan_amount_norm = (loan_amount - min(loan_amount)) / (max(loan_amount) - min(loan_amount)))

loan_data <- loan_data %>%
  mutate(int_rate_std = (int_rate - mean(int_rate)) / sd(int_rate))

summary(loan_data$loan_amount_norm)
mean(loan_data$int_rate_std); sd(loan_data$int_rate_std)

# ============================================================
# 12. CATEGORICAL ENCODING (minimal demonstration)
# ============================================================
encoding_recipe <- recipe(~ grade, data = loan_data) %>%
  step_dummy(grade, one_hot = TRUE) %>%
  prep()

grade_encoded <- bake(encoding_recipe, new_data = loan_data)
head(grade_encoded)

# ============================================================
# 13. EXPLORATORY DATA ANALYSIS
# ============================================================
skim(loan_data)

loan_data %>% count(loan_status) %>% mutate(pct = round(n/sum(n)*100, 2))
loan_data %>% count(grade) %>% mutate(pct = round(n/sum(n)*100, 2))
loan_data %>% count(purpose) %>% mutate(pct = round(n/sum(n)*100, 2))
loan_data %>% count(term) %>% mutate(pct = round(n/sum(n)*100, 2))
loan_data %>% count(home_ownership) %>% mutate(pct = round(n/sum(n)*100, 2))
loan_data %>% count(verification_status) %>% mutate(pct = round(n/sum(n)*100, 2))

# ============================================================
# 14. VISUALIZATION
# ============================================================
ggplot(loan_data, aes(x = grade, y = loan_amount)) +
  geom_boxplot() +
  labs(title = "Loan Amount by Grade", x = "Grade", y = "Loan Amount")

loan_data %>%
  count(purpose) %>%
  ggplot(aes(x = reorder(purpose, n), y = n)) +
  geom_col(fill = "#4C72B0") +
  coord_flip() +
  labs(title = "Loan Applications by Purpose", x = NULL, y = "Count")

ggplot(loan_data, aes(x = loan_status, fill = loan_status)) +
  geom_bar() +
  labs(title = "Loan Status Distribution")

# ============================================================
# 15. CORRELATION ANALYSIS
# ============================================================
corr_vars <- loan_data %>%
  select(annual_income_log, dti, installment, int_rate, loan_amount, total_acc, total_payment)

corr_matrix <- cor(corr_vars, use = "complete.obs")
corrplot(corr_matrix, method = "color", addCoef.col = "black", tl.col = "black", number.cex = 0.7)

# ============================================================
# 16. PRELIMINARY INSIGHTS (see accompanying report, Section 19)
# ============================================================
loan_data %>%
  group_by(grade) %>%
  summarise(charge_off_rate = mean(loan_status == "Charged Off") * 100,
            avg_int_rate = mean(int_rate) * 100)

loan_data %>%
  group_by(term) %>%
  summarise(charge_off_rate = mean(loan_status == "Charged Off") * 100)

loan_data %>%
  group_by(verification_status) %>%
  summarise(charge_off_rate = mean(loan_status == "Charged Off") * 100)

# ============================================================
# 17. EXPORT CLEAN DATASET
# ============================================================
clean_data <- loan_data

write.csv(clean_data, "cleaned_dataset.csv", row.names = FALSE)
