# ============================================================
# WEEK 3 - STATISTICAL ANALYSIS AND PREDICTIVE MODELING
# Bank Loan Data (cleaned_dataset.csv)
# Intern: Tanishq Saini | Role: R Data Analyst Intern
# ============================================================

# ============================================================
# 1. LOAD LIBRARIES
# ============================================================
library(tidyverse)
library(caret)
library(car)
library(corrplot)
library(broom)
library(pROC)
library(glmnet)
library(randomForest)
library(e1071)

set.seed(123)

# ============================================================
# 2. IMPORT DATASET
# ============================================================
loan_data <- read_csv("cleaned_dataset.csv")

# ============================================================
# 3. DATA UNDERSTANDING
# ============================================================
str(loan_data)
summary(loan_data)
dim(loan_data)
colnames(loan_data)
head(loan_data)
tail(loan_data)

# ============================================================
# 4. DATA VALIDATION
# ============================================================
colSums(is.na(loan_data))
sum(duplicated(loan_data))
sum(duplicated(loan_data$id))
loan_data %>% summarise(across(where(is.character), n_distinct))
loan_data %>% count(loan_status) %>% mutate(pct = round(n/sum(n)*100, 2))

loan_data %>% filter(annual_income <= 0) %>% nrow()
loan_data %>% filter(loan_amount <= 0) %>% nrow()
loan_data %>% filter(int_rate <= 0 | int_rate > 1) %>% nrow()
loan_data %>% filter(dti < 0) %>% nrow()

# Modeling subset: exclude "Current" loans (outcome not yet known - avoids label noise)
model_data <- loan_data %>%
  filter(loan_status %in% c("Fully Paid", "Charged Off")) %>%
  mutate(
    default = factor(if_else(loan_status == "Charged Off", "Yes", "No"), levels = c("No", "Yes")),
    grade = factor(grade, levels = c("A","B","C","D","E","F","G"), ordered = TRUE),
    grade_num = as.numeric(grade),
    term = factor(trimws(term)),
    home_ownership = fct_lump_min(factor(home_ownership), min = 100, other_level = "OTHER_RARE"),
    verification_status = factor(verification_status),
    purpose = factor(purpose),
    emp_length = factor(emp_length, levels = c("< 1 year","1 year","2 years","3 years","4 years",
                                                "5 years","6 years","7 years","8 years","9 years",
                                                "10+ years"), ordered = TRUE),
    emp_length_num = as.numeric(emp_length) - 1
  )

dim(model_data)
model_data %>% count(default) %>% mutate(pct = round(n/sum(n)*100, 2))

# ============================================================
# 5. EXPLORATORY DATA ANALYSIS
# ============================================================
ggplot(model_data, aes(x = annual_income_log)) +
  geom_histogram(bins = 50, fill = "#4C72B0") +
  labs(title = "Distribution of log(Annual Income)")

ggplot(model_data, aes(x = grade)) +
  geom_bar(fill = "#4C72B0") +
  labs(title = "Loan Count by Grade")

ggplot(model_data, aes(x = default, y = dti, fill = default)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "DTI by Loan Status")

ggplot(model_data, aes(x = default, y = int_rate * 100, fill = default)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Interest Rate by Loan Status")

ggplot(model_data, aes(x = loan_amount, y = installment)) +
  geom_point(alpha = 0.3, color = "#4C72B0") +
  labs(title = "Loan Amount vs. Installment")

numeric_vars <- c("annual_income_log", "dti", "installment", "int_rate", "loan_amount", "total_acc")
corr_matrix <- cor(model_data[, numeric_vars])
corrplot(corr_matrix, method = "color", addCoef.col = "black", tl.col = "black")

cor(model_data$int_rate, model_data$grade_num)
cor(model_data$loan_amount, model_data$installment)

# ============================================================
# 6. DESCRIPTIVE STATISTICS
# ============================================================
desc_vars <- c("annual_income", "annual_income_log", "dti", "installment",
               "int_rate", "loan_amount", "total_acc", "total_payment")

descriptive_stats <- model_data %>%
  summarise(across(all_of(desc_vars), list(
    Mean = ~mean(.x), Median = ~median(.x), SD = ~sd(.x), Variance = ~var(.x),
    Min = ~min(.x), Max = ~max(.x), Q1 = ~quantile(.x, 0.25), Q3 = ~quantile(.x, 0.75),
    IQR = ~IQR(.x), CV_pct = ~(sd(.x)/mean(.x))*100
  )))
print(descriptive_stats)

get_mode <- function(x) { ux <- unique(x); ux[which.max(tabulate(match(x, ux)))] }
sapply(model_data[desc_vars], get_mode)

# ============================================================
# 7. HYPOTHESIS TESTING
# ============================================================
paid <- model_data %>% filter(default == "No")
charged <- model_data %>% filter(default == "Yes")

# Test 1 & 2: Welch t-tests
t.test(charged$dti, paid$dti)
t.test(charged$int_rate, paid$int_rate)

# Test 3 & 4: Mann-Whitney U (nonparametric robustness check)
wilcox.test(charged$dti, paid$dti)
wilcox.test(charged$int_rate, paid$int_rate)

# Test 5: Pearson correlation
cor.test(model_data$annual_income_log, model_data$loan_amount, method = "pearson")

# Tests 6-8: Chi-square tests of independence
chisq.test(table(model_data$grade, model_data$default))
chisq.test(table(model_data$term, model_data$default))
chisq.test(table(model_data$verification_status, model_data$default))

# ============================================================
# 8. ASSUMPTION TESTING
# ============================================================
set.seed(123)
shapiro.test(sample(model_data$dti, 5000))
shapiro.test(sample(model_data$int_rate, 5000))
shapiro.test(sample(model_data$annual_income_log, 5000))

leveneTest(dti ~ default, data = model_data)
leveneTest(int_rate ~ default, data = model_data)

# VIF - full predictor set (checking collinearity flagged in EDA)
vif_full <- glm(default ~ annual_income_log + dti + installment + int_rate +
                   loan_amount + total_acc + grade_num,
                 data = model_data, family = binomial)
vif(vif_full)

# VIF - reduced set after removing installment & int_rate
vif_reduced <- glm(default ~ annual_income_log + dti + loan_amount + total_acc + grade_num,
                    data = model_data, family = binomial)
vif(vif_reduced)

# Linearity of the logit
model_data <- model_data %>%
  mutate(default_num = if_else(default == "Yes", 1, 0),
         rate_decile = ntile(int_rate, 10),
         dti_decile = ntile(dti, 10))

model_data %>% group_by(rate_decile) %>%
  summarise(default_rate = mean(default_num), log_odds = log(default_rate/(1-default_rate)))

model_data %>% group_by(dti_decile) %>%
  summarise(default_rate = mean(default_num), log_odds = log(default_rate/(1-default_rate)))

# ============================================================
# 9. DATA PREPARATION / FEATURE SELECTION
# ============================================================
# Final predictor set: excludes installment/int_rate (multicollinearity),
# total_payment/date fields (data leakage), id/member_id/emp_title/application_type/sub_grade
# (identifiers, high-cardinality, redundant, or zero-variance)
model_data_final <- model_data %>%
  select(default, grade, grade_num, term, annual_income_log, dti, loan_amount,
         total_acc, home_ownership, verification_status, purpose, emp_length, emp_length_num)

colSums(is.na(model_data_final))
dim(model_data_final)

# ============================================================
# 10. TRAIN-TEST SPLIT
# ============================================================
set.seed(123)
train_index <- createDataPartition(model_data_final$default, p = 0.8, list = FALSE)
train_data <- model_data_final[train_index, ]
test_data  <- model_data_final[-train_index, ]

dim(train_data); dim(test_data)
prop.table(table(train_data$default)) * 100
prop.table(table(test_data$default)) * 100

# ============================================================
# 11. CROSS-VALIDATION SETUP
# ============================================================
cv_control <- trainControl(
  method = "cv", number = 10,
  classProbs = TRUE, summaryFunction = twoClassSummary,
  sampling = "up", savePredictions = "final"
)

# ============================================================
# 12. MODEL BUILDING
# ============================================================
# --- Model 1: Logistic Regression (full feature set) ---
set.seed(123)
logreg_model <- train(
  default ~ grade + term + annual_income_log + dti + loan_amount +
             total_acc + emp_length + home_ownership + verification_status + purpose,
  data = train_data, method = "glm", family = "binomial",
  trControl = cv_control, metric = "ROC"
)
print(logreg_model)
summary(logreg_model$finalModel)

# --- Model 2: Random Forest ---
set.seed(123)
rf_model <- train(
  default ~ grade + term + annual_income_log + dti + loan_amount +
             total_acc + emp_length + home_ownership + verification_status + purpose,
  data = train_data, method = "rf",
  trControl = cv_control, metric = "ROC", ntree = 300, tuneLength = 3
)
print(rf_model)

# ============================================================
# 13. MODEL EVALUATION (CV vs. Training)
# ============================================================
logreg_train_pred <- predict(logreg_model, train_data)
logreg_train_prob <- predict(logreg_model, train_data, type = "prob")[, "Yes"]
confusionMatrix(logreg_train_pred, train_data$default, positive = "Yes")
auc(roc(train_data$default, logreg_train_prob, levels = c("No","Yes")))

rf_train_pred <- predict(rf_model, train_data)
rf_train_prob <- predict(rf_model, train_data, type = "prob")[, "Yes"]
confusionMatrix(rf_train_pred, train_data$default, positive = "Yes")
auc(roc(train_data$default, rf_train_prob, levels = c("No","Yes")))

resamps <- resamples(list(LogisticRegression = logreg_model, RandomForest = rf_model))
summary(resamps)

# ============================================================
# 14. MODEL DIAGNOSTICS (selected model: Logistic Regression)
# ============================================================
logreg_test_pred <- predict(logreg_model, test_data)
logreg_test_prob <- predict(logreg_model, test_data, type = "prob")[, "Yes"]

confusionMatrix(logreg_test_pred, test_data$default, positive = "Yes")
roc_obj <- roc(test_data$default, logreg_test_prob, levels = c("No","Yes"))
plot(roc_obj, main = "ROC Curve - Logistic Regression (Test Set)")
auc(roc_obj)

# ============================================================
# 15. FEATURE IMPORTANCE / INTERPRETATION
# ============================================================
# Refit WITHOUT up-sampling for valid coefficient inference (p-values)
interpretation_model <- glm(
  default ~ annual_income_log + dti + loan_amount + total_acc + grade_num +
             emp_length + term + home_ownership + verification_status + purpose,
  data = train_data, family = binomial
)
summary(interpretation_model)
exp(cbind(OddsRatio = coef(interpretation_model), confint(interpretation_model)))

varImp(rf_model)

# ============================================================
# 16. MODEL OPTIMIZATION
# ============================================================
# Improvement 1: Reduced feature set (remove non-significant predictors)
set.seed(123)
logreg_reduced <- train(
  default ~ grade + term + annual_income_log + dti + loan_amount + emp_length + purpose,
  data = train_data, method = "glm", family = "binomial",
  trControl = cv_control, metric = "ROC"
)
print(logreg_reduced)

# Improvement 2: Regularization tuning (Lasso via glmnet)
glmnet_grid <- expand.grid(alpha = 1, lambda = c(0.001, 0.01, 0.1, 1))
set.seed(123)
logreg_glmnet <- train(
  default ~ grade + term + annual_income_log + dti + loan_amount + emp_length + purpose,
  data = train_data, method = "glmnet", family = "binomial",
  trControl = cv_control, metric = "ROC", tuneGrid = glmnet_grid
)
print(logreg_glmnet)

# Improvement 3: Threshold tuning using out-of-fold CV predictions
cv_probs <- logreg_reduced$pred
thresholds <- seq(0.30, 0.60, by = 0.05)
threshold_results <- sapply(thresholds, function(t) {
  pred <- factor(ifelse(cv_probs$Yes >= t, "Yes", "No"), levels = c("No", "Yes"))
  cm <- confusionMatrix(pred, cv_probs$obs, positive = "Yes")
  c(Precision = cm$byClass["Precision"], Recall = cm$byClass["Recall"], F1 = cm$byClass["F1"])
})
print(t(threshold_results))

# ============================================================
# 17. FINAL MODEL EVALUATION (held-out test set, single use)
# ============================================================
final_model <- logreg_reduced
final_test_pred <- predict(final_model, test_data)
final_test_prob <- predict(final_model, test_data, type = "prob")[, "Yes"]

confusionMatrix(final_test_pred, test_data$default, positive = "Yes")
final_roc <- roc(test_data$default, final_test_prob, levels = c("No","Yes"))
auc(final_roc)
plot(final_roc, main = "Final Model ROC Curve (Test Set)")

# Alternative threshold (0.55) evaluation on test set
final_test_pred_055 <- factor(ifelse(final_test_prob >= 0.55, "Yes", "No"), levels = c("No","Yes"))
confusionMatrix(final_test_pred_055, test_data$default, positive = "Yes")

# ============================================================
# END OF SCRIPT
# ============================================================
