# ==============================================================================
# Stage 5: Classification - predicting booking cancellation (is_canceled)
# Input : data/clean/hotel_2015_features.rds   (created by 03_features.R)
# Output: outputs/models/stage5_classification.rds (used by 07_evaluation_tuning.R)
# ==============================================================================

#install.packages(c("iterators", "caret", "randomForest", "pROC", "car"), dependencies = TRUE)
library(tidyverse)
library(caret)
library(randomForest)
library(pROC)

# Create output folder upfront
dir.create("outputs/models", recursive = TRUE, showWarnings = FALSE)

# Load engineered 2015 dataset
hotel_features <- readRDS("data/clean/hotel_2015_features.rds")

# Select clean predictors for modeling
model_df <- hotel_features %>%
  select(
    is_canceled, arrival_date_month, hotel, lead_time, total_nights, total_guests,
    market_segment, distribution_channel, is_repeated_guest, previous_cancellations,
    previous_bookings_not_canceled, room_changed, booking_changes, deposit_type,
    agent_grouped, country_grouped, customer_type, adr,
    required_car_parking_spaces, total_of_special_requests, is_family
  )

# Time-based split: Train on Jul-Oct, Test on Nov-Dec (prevents duplicate leakage)
train_data <- model_df %>%
  filter(arrival_date_month %in% c("July", "August", "September", "October")) %>%
  select(-arrival_date_month) %>%
  droplevels()

test_data <- model_df %>%
  filter(arrival_date_month %in% c("November", "December")) %>%
  select(-arrival_date_month) %>%
  droplevels()

cat("Train rows (Jul-Oct):", nrow(train_data), "\n")
cat("Test rows (Nov-Dec):", nrow(test_data), "\n")

# Align factor levels in test_data to match train_data
for (col in names(train_data)) {
  if (is.factor(train_data[[col]])) {
    test_data[[col]] <- factor(test_data[[col]], levels = levels(train_data[[col]]))
  }
}

# 1. Baseline Logistic Regression (WITH deposit_type)
glm_with_dep   <- glm(is_canceled ~ ., data = train_data, family = binomial)
glm_probs_with <- predict(glm_with_dep, newdata = test_data, type = "response")

# 2. Logistic Regression (WITHOUT deposit_type - checks "Non Refund" dominance)
glm_no_dep   <- glm(is_canceled ~ . - deposit_type, data = train_data, family = binomial)
glm_probs_no <- predict(glm_no_dep, newdata = test_data, type = "response")

# 3. Random Forest (WITH deposit_type)
set.seed(123)
rf_with_dep   <- randomForest(is_canceled ~ ., data = train_data, ntree = 150, importance = TRUE)
rf_probs_with <- predict(rf_with_dep, newdata = test_data, type = "prob")[, "Yes"]

# 4. Random Forest (WITHOUT deposit_type)
set.seed(123)
rf_no_dep   <- randomForest(is_canceled ~ . - deposit_type, data = train_data, ntree = 150, importance = TRUE)
rf_probs_no <- predict(rf_no_dep, newdata = test_data, type = "prob")[, "Yes"]

# Quick AUC comparison: With vs. Without deposit_type
cat("GLM AUC (With deposit_type):   ", round(auc(roc(test_data$is_canceled, glm_probs_with, quiet = TRUE)), 4), "\n")
cat("GLM AUC (Without deposit_type):", round(auc(roc(test_data$is_canceled, glm_probs_no,   quiet = TRUE)), 4), "\n")
cat("RF  AUC (With deposit_type):   ", round(auc(roc(test_data$is_canceled, rf_probs_with,  quiet = TRUE)), 4), "\n")
cat("RF  AUC (Without deposit_type):", round(auc(roc(test_data$is_canceled, rf_probs_no,    quiet = TRUE)), 4), "\n")

# Save models and test predictions for Stage 7
saveRDS(
  list(
    train_data = train_data, test_data = test_data,
    glm_with_dep = glm_with_dep, glm_no_dep = glm_no_dep,
    rf_with_dep = rf_with_dep, rf_no_dep = rf_no_dep,
    glm_probs_with = glm_probs_with, glm_probs_no = glm_probs_no,
    rf_probs_with = rf_probs_with, rf_probs_no = rf_probs_no
  ),
  "outputs/models/stage5_classification.rds"
)
