library(tidyverse)
library(caret)
library(randomForest)
library(pROC)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

hotel_features <- readRDS("data/clean/hotel_2015_features.rds")
cls <- readRDS("outputs/models/stage5_classification.rds")
reg <- readRDS("outputs/models/stage6_regression.rds")

train_data <- cls$train_data
test_data  <- cls$test_data

# --- A. Prove Top-Feature Overlap (PRT, Non Refund, Groups, previous_cancellations) ---
overlap_table <- train_data %>%
  mutate(has_prev_cancel = previous_cancellations > 0) %>%
  count(has_prev_cancel, is_prt = (country_grouped == "PRT"), deposit_type, market_segment, sort = TRUE) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  head(8)
print(overlap_table)
write_csv(overlap_table, "outputs/tables/top_features_overlap.csv")

# --- B. Mean ADR by Month and Hotel (Proves Seasonal Drop in Nov-Dec) ---
adr_month_hotel <- hotel_features %>%
  group_by(arrival_date_month, hotel) %>%
  summarise(
    Bookings   = n(),
    Mean_ADR   = round(mean(adr), 2),
    Median_ADR = round(median(adr), 2),
    SD_ADR     = round(sd(adr), 2),
    .groups    = "drop"
  ) %>%
  arrange(hotel, arrival_date_month)
print(adr_month_hotel)
write_csv(adr_month_hotel, "outputs/tables/adr_by_month_hotel.csv")

# Helper function for test-set classification metrics
eval_cls <- function(actual, probs, threshold = 0.5, model_name = "", cost_fn = 100, cost_fp = 15) {
  preds <- factor(ifelse(probs >= threshold, "Yes", "No"), levels = c("No", "Yes"))
  cm <- confusionMatrix(preds, actual, positive = "Yes")
  fn <- cm$table["No", "Yes"]
  fp <- cm$table["Yes", "No"]
  auc_val <- as.numeric(auc(roc(actual, probs, quiet = TRUE)))
  tibble(
    Model          = model_name,
    Threshold      = threshold,
    Accuracy       = round(cm$overall["Accuracy"], 4),
    Precision      = round(cm$byClass["Precision"], 4),
    Recall         = round(cm$byClass["Recall"], 4),
    F1             = round(cm$byClass["F1"], 4),
    AUC            = round(auc_val, 4),
    FN             = fn,
    FP             = fp,
    Total_Cost_EUR = (fn * cost_fn) + (fp * cost_fp)
  )
}

# --- C. 3-Fold CV for Both GLM and Random Forest ---
ctrl <- trainControl(
  method = "cv", number = 3, classProbs = TRUE,
  summaryFunction = twoClassSummary, savePredictions = "final"
)

# 1. CV Logistic Regression
set.seed(123)
glm_cv <- suppressWarnings(
  train(is_canceled ~ ., data = train_data, method = "glm", family = binomial,
        metric = "ROC", trControl = ctrl)
)
glm_test_probs <- predict(glm_cv, newdata = test_data, type = "prob")[, "Yes"]

# 2. CV Tuned Random Forest
tune_grid <- expand.grid(mtry = c(3, 6, 9, 12))
set.seed(123)
rf_tuned <- train(is_canceled ~ ., data = train_data, method = "rf",
                  metric = "ROC", trControl = ctrl, tuneGrid = tune_grid, ntree = 150)
tuned_probs <- predict(rf_tuned, newdata = test_data, type = "prob")[, "Yes"]

# 3. Leakage Ablation (RF without post-booking variables)
leak_vars <- c("booking_changes", "room_changed", "required_car_parking_spaces")
set.seed(123)
rf_no_leak <- train(is_canceled ~ ., data = select(train_data, -all_of(leak_vars)),
                    method = "rf", metric = "ROC", trControl = ctrl, tuneGrid = tune_grid, ntree = 150)
no_leak_probs <- predict(rf_no_leak, newdata = select(test_data, -all_of(leak_vars)), type = "prob")[, "Yes"]

# Default 0.50 comparison table
cls_table <- bind_rows(
  eval_cls(test_data$is_canceled, glm_test_probs,     0.50, "GLM (With Deposit)"),
  eval_cls(test_data$is_canceled, cls$glm_probs_no,   0.50, "GLM (No Deposit)"),
  eval_cls(test_data$is_canceled, cls$rf_probs_with,  0.50, "RF Untuned (With Deposit)"),
  eval_cls(test_data$is_canceled, cls$rf_probs_no,    0.50, "RF Untuned (No Deposit)"),
  eval_cls(test_data$is_canceled, tuned_probs,        0.50, "RF Tuned (All Features)"),
  eval_cls(test_data$is_canceled, no_leak_probs,      0.50, "RF Tuned (No Post-Booking Vars)")
)
print(cls_table)

# --- D. Fair CV Cost-Based Threshold Selection for BOTH GLM and RF ---
thresholds <- c(0.50, 0.40, 0.35, 0.30, 0.25, 0.20, 0.15, 0.10)

find_cv_thresholds <- function(cv_pred_df, model_label) {
  bind_rows(lapply(thresholds, function(t) {
    pred_class <- factor(ifelse(cv_pred_df$Yes >= t, "Yes", "No"), levels = c("No", "Yes"))
    cm <- confusionMatrix(pred_class, cv_pred_df$obs, positive = "Yes")
    fn <- cm$table["No", "Yes"]
    fp <- cm$table["Yes", "No"]
    tibble(
      Model           = model_label,
      CV_Threshold    = t,
      CV_Precision    = round(cm$byClass["Precision"], 4),
      CV_Recall       = round(cm$byClass["Recall"], 4),
      CV_F1           = round(cm$byClass["F1"], 4),
      CV_FN           = fn,
      CV_FP           = fp,
      Cost_FN50_FP15  = (fn * 50)  + (fp * 15),
      Cost_FN100_FP15 = (fn * 100) + (fp * 15),
      Cost_FN200_FP15 = (fn * 200) + (fp * 15)
    )
  }))
}

cv_thresh_glm <- find_cv_thresholds(glm_cv$pred, "Logistic Regression (GLM)")
cv_thresh_rf  <- find_cv_thresholds(rf_tuned$pred, "Tuned Random Forest (RF)")
cv_threshold_all <- bind_rows(cv_thresh_glm, cv_thresh_rf)
print(cv_threshold_all)

# Pick each model's CV-optimal threshold under baseline cost (EUR 100 FN / EUR 15 FP)
best_t_glm <- cv_thresh_glm %>% slice_min(Cost_FN100_FP15, n = 1) %>% pull(CV_Threshold)
best_t_rf  <- cv_thresh_rf  %>% slice_min(Cost_FN100_FP15, n = 1) %>% pull(CV_Threshold)

cat("\nCV-Optimal Thresholds -> GLM:", best_t_glm, "| RF:", best_t_rf, "\n")

# Fair head-to-head test comparison at default (0.50) vs. CV-optimal thresholds
fair_test_comparison <- bind_rows(
  eval_cls(test_data$is_canceled, glm_test_probs, 0.50,       "GLM (Default t = 0.50)", 100, 15),
  eval_cls(test_data$is_canceled, glm_test_probs, best_t_glm, paste0("GLM (CV-Optimal t = ", best_t_glm, ")"), 100, 15),
  eval_cls(test_data$is_canceled, tuned_probs,    0.50,       "RF Tuned (Default t = 0.50)", 100, 15),
  eval_cls(test_data$is_canceled, tuned_probs,    best_t_rf,  paste0("RF Tuned (CV-Optimal t = ", best_t_rf, ")"), 100, 15)
)
print(fair_test_comparison)

# --- E. Conventional ROC Curve (0 to 1 False Positive Rate) & Importance Plot ---
roc_glm    <- roc(test_data$is_canceled, glm_test_probs, quiet = TRUE)
roc_rf     <- roc(test_data$is_canceled, tuned_probs, quiet = TRUE)
roc_noleak <- roc(test_data$is_canceled, no_leak_probs, quiet = TRUE)

png("outputs/figures/09_roc_curves.png", width = 800, height = 650, res = 120)
plot(1 - roc_glm$specificities, roc_glm$sensitivities, type = "l",
     col = "steelblue", lwd = 2, xlim = c(0, 1), ylim = c(0, 1),
     xlab = "False Positive Rate (1 - Specificity)",
     ylab = "True Positive Rate (Sensitivity)",
     main = "ROC Curves on Nov-Dec Test Set (Tuned RF vs. GLM)")
lines(1 - roc_rf$specificities, roc_rf$sensitivities, col = "darkred", lwd = 2)
lines(1 - roc_noleak$specificities, roc_noleak$sensitivities, col = "darkgreen", lwd = 2, lty = 2)
abline(a = 0, b = 1, col = "gray70", lty = 3)
legend("bottomright",
       legend = c(paste("GLM (AUC =", round(auc(roc_glm), 3), ")"),
                  paste("Tuned RF (AUC =", round(auc(roc_rf), 3), ")"),
                  paste("RF No Post-Booking (AUC =", round(auc(roc_noleak), 3), ")")),
       col = c("steelblue", "darkred", "darkgreen"), lwd = 2, lty = c(1, 1, 2))
dev.off()

p_imp <- ggplot(varImp(rf_tuned), top = 12) +
  labs(title = "Top 12 Most Important Predictors (Tuned Random Forest)") +
  theme_minimal()
ggsave("outputs/figures/10_variable_importance.png", p_imp, width = 8, height = 5, dpi = 300)

# --- F. Regression Evaluation (Traditional R2, Bias & In-Season CV) ---
smearing_factor <- mean(exp(residuals(reg$lm_log_adr)))
lm_preds        <- predict(reg$lm_adr, newdata = reg$test_reg)
log_lm_preds    <- exp(predict(reg$lm_log_adr, newdata = reg$test_reg)) * smearing_factor
rf_adr_preds    <- predict(reg$rf_adr, newdata = reg$test_reg)
actual_adr      <- reg$test_reg$adr

valid <- !is.na(lm_preds) & !is.na(log_lm_preds) & !is.na(rf_adr_preds)

reg_table <- tibble(
  Model = c("Linear Regression (lm)", "Log-Linear (Duan Smearing)", "Random Forest Regressor"),
  RMSE  = round(c(RMSE(lm_preds[valid], actual_adr[valid]),
                  RMSE(log_lm_preds[valid], actual_adr[valid]),
                  RMSE(rf_adr_preds[valid], actual_adr[valid])), 2),
  MAE   = round(c(MAE(lm_preds[valid], actual_adr[valid]),
                  MAE(log_lm_preds[valid], actual_adr[valid]),
                  MAE(rf_adr_preds[valid], actual_adr[valid])), 2),
  Bias  = round(c(mean(lm_preds[valid] - actual_adr[valid]),
                  mean(log_lm_preds[valid] - actual_adr[valid]),
                  mean(rf_adr_preds[valid] - actual_adr[valid])), 2),
  R2    = round(c(R2(lm_preds[valid], actual_adr[valid], form = "traditional"),
                  R2(log_lm_preds[valid], actual_adr[valid], form = "traditional"),
                  R2(rf_adr_preds[valid], actual_adr[valid], form = "traditional")), 4)
)
print(reg_table)

# Save all final tables
write_csv(cls_table, "outputs/tables/classification_comparison.csv")
write_csv(cv_threshold_all, "outputs/tables/threshold_cost_analysis.csv")
write_csv(fair_test_comparison, "outputs/tables/fair_threshold_comparison.csv")
write_csv(reg_table, "outputs/tables/regression_comparison.csv")