# Hotel Booking Cancellation & ADR Prediction (2015)

End-to-end R machine learning and econometric pipeline predicting pre-arrival hotel booking cancellations (`is_canceled`) and Average Daily Rate (`adr`) on the 2015 subset ($n = 21,408$ cleaned bookings) of the Portuguese *Hotel Booking Demand* dataset (City Hotel & Resort Hotel).

---

## Repository Structure

```text
Hotel_Booking_Cancelation/
├── main.R                      # Master pipeline script (executes Stages 1–7 sequentially)
├── 01_load_inspect.R           # Stage 1: Raw 2015 subset loading, schema & missingness inspection
├── 02_clean.R                  # Stage 2: Leakage removal, NULL/NA handling & outlier filtering
├── 03_features.R               # Stage 3: Feature engineering & chronological train/test split
├── 04_visualisation.R          # Stage 4: Exploratory data analysis plots & summary tables
├── 05_classification.R         # Stage 5: Logistic Regression (GLM) & Random Forest classifiers
├── 06_regression.R             # Stage 6: OLS, Log-Linear (Duan smearing) & RF ADR regressors
├── 07_evaluation_tuning.R      # Stage 7: 3-fold CV threshold tuning, cost analysis & ROC/VIP plots
├── data/
│   ├── raw/
│   │   └── hotel_bookings.csv  # Raw Kaggle Hotel Booking Demand dataset
│   └── clean/                  # Auto-generated cleaned & engineered .rds datasets
├── outputs/
│   ├── figures/                # All 11 generated PNG visualizations
│   ├── tables/                 # Exported CSV metric, VIF & CV threshold tables
│   └── models/                 # Auto-generated intermediate model objects (.rds)
└── README.md
```

---

## Key Findings Summary

* **Leakage-Free Chronological Evaluation:** Trained strictly on **July–October 2015 ($n = 16,340$)** and tested out-of-time on **November–December 2015 ($n = 5,068$)** after dropping post-outcome fields (`reservation_status`, `reservation_status_date`).
* **Cost-Sensitive Cancellation Prediction:** Under an asymmetric cost structure (€100 per missed cancellation vs. €15 per false alarm), 3-fold cross-validation selected an optimal decision cutoff of **$t = 0.15$**. Tuned Random Forest (`AUC = 0.958`) captured **95.2%** of winter cancellations (`FN = 70`) and reduced total test cost to **€16,915**—a **50.7%** reduction over default RF (€34,330) and **29.2%** lower than tuned GLM (€23,890).
* **Out-of-Season ADR Drift:** Regressors trained on summer/autumn rates (mean **€95.41**) overpredicted winter room rates (mean **€70.65**) by **+€24.60 to +€28.80** ($R^2 = -0.712$ to $-0.842$), driven by Resort Hotel mean ADR dropping from **€158.00 in August** to **€47.50 in November**.

---

## How to Reproduce

### 1. Required R Packages
Install all dependencies once in R / RStudio:
```r
install.packages(c(
  "tidyverse", "lubridate", "janitor", "skimr",
  "caret", "randomForest", "pROC", "car",
  "scales", "ggcorrplot", "patchwork"
))
```

### 2. Run the Full Pipeline
1. Clone the repository and open the folder in RStudio (set working directory to the repository root).
2. Confirm `data/raw/hotel_bookings.csv` is present.
3. Run:
   ```r
   source("main.R")
   ```
All cleaned datasets, models, 11 PNG figures (`outputs/figures/`), and 7 CSV summary tables (`outputs/tables/`) will be generated automatically.
