# ==============================================================================
# Stage 6: Regression - predicting Average Daily Rate (adr)
# Input : data/clean/hotel_2015_features.rds   (created by 03_features.R)
# Output: outputs/models/stage6_regression.rds (used by 07_evaluation_tuning.R)
#         outputs/figures/08_adr_lm_residuals.png, 08b_adr_log_residuals.png
# ==============================================================================

library(tidyverse)
library(car)
library(randomForest)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/models", recursive = TRUE, showWarnings = FALSE)

# Load engineered 2015 data
hotel_features <- readRDS("data/clean/hotel_2015_features.rds")

# Select predictors for ADR (exclude assigned_room_type to prevent collinearity)
reg_df <- hotel_features %>%
  select(
    adr, arrival_date_month, hotel, lead_time, total_nights, total_guests,
    meal, market_segment, reserved_room_type, customer_type,
    country_grouped, required_car_parking_spaces, total_of_special_requests, is_family
  )

# Time-based split: Jul-Oct train, Nov-Dec test
train_reg <- reg_df %>%
  filter(arrival_date_month %in% c("July", "August", "September", "October")) %>%
  select(-arrival_date_month) %>%
  droplevels()

test_reg <- reg_df %>%
  filter(arrival_date_month %in% c("November", "December")) %>%
  select(-arrival_date_month) %>%
  droplevels()

# Document seasonal ADR shift between Jul-Oct (train) and Nov-Dec (test)
cat("Train ADR (Jul-Oct) Mean:", round(mean(train_reg$adr), 2),
    "| Median:", round(median(train_reg$adr), 2), "\n")
cat("Test  ADR (Nov-Dec) Mean:", round(mean(test_reg$adr), 2),
    "| Median:", round(median(test_reg$adr), 2), "\n")

# Align test factor levels with train
for (col in names(train_reg)) {
  if (is.factor(train_reg[[col]])) {
    test_reg[[col]] <- factor(test_reg[[col]], levels = levels(train_reg[[col]]))
  }
}

# 1. Standard Linear Regression
lm_adr <- lm(adr ~ ., data = train_reg)
summary(lm_adr)

# 2. Log-Linear Regression (addresses right-skewed ADR and funnel residuals)
lm_log_adr <- lm(log(adr) ~ ., data = train_reg)
summary(lm_log_adr)

# 3. Multicollinearity check (interpret GVIF^(1/(2*Df)) when factors are present)
cat("\n--- GVIF Multicollinearity Check ---\n")
print(vif(lm_adr))

# 4. Save residual diagnostic plots (Linear vs. Log-Linear)
png("outputs/figures/08_adr_lm_residuals.png", width = 900, height = 800, res = 120)
par(mfrow = c(2, 2))
plot(lm_adr)
par(mfrow = c(1, 1))
dev.off()

png("outputs/figures/08b_adr_log_residuals.png", width = 900, height = 800, res = 120)
par(mfrow = c(2, 2))
plot(lm_log_adr)
par(mfrow = c(1, 1))
dev.off()

# 5. Random Forest Regressor
set.seed(123)
rf_adr <- randomForest(adr ~ ., data = train_reg, ntree = 150)

# Save for Stage 7
saveRDS(
  list(train_reg = train_reg, test_reg = test_reg,
       lm_adr = lm_adr, lm_log_adr = lm_log_adr, rf_adr = rf_adr),
  "outputs/models/stage6_regression.rds"
)
