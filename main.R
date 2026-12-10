# ==============================================================================
# Master Pipeline Script: Hotel Booking Cancellation & ADR Analysis (2015)
# Run from project root via: source("main.R")
# ==============================================================================

start_all <- Sys.time()
cat("==============================================================\n")
cat(" Starting Hotel Booking Demand Analysis Pipeline (2015 Subset)\n")
cat("==============================================================\n\n")

# 1. Verify working directory is the project root
if (!dir.exists("R")) {
  stop(
    "Working directory is not the project root (folder 'R/' not found).\n",
    "Open 'Hotel Booking cancelation.Rproj' or run setwd() to your main project folder first."
  )
}

if (!file.exists("data/raw/hotel_bookings.csv")) {
  stop(
    "Raw dataset not found at 'data/raw/hotel_bookings.csv'.\n",
    "Please place 'hotel_bookings.csv' inside 'data/raw/' before running main.R."
  )
}

# 2. Ensure all required output directories exist
dirs <- c("data/clean", "outputs/figures", "outputs/tables", "outputs/models")
for (d in dirs) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# 3. Define ordered pipeline scripts
pipeline_scripts <- c(
  "R/01_load_inspect.R",
  "R/02_clean.R",
  "R/03_features.R",
  "R/04_visualisation.R",
  "R/05_classification.R",
  "R/06_regression.R",
  "R/07_evaluation_tuning.R"
)

# 4. Execute each stage sequentially with timing and error checks
for (i in seq_along(pipeline_scripts)) {
  script <- pipeline_scripts[i]
  
  if (!file.exists(script)) {
    stop(sprintf("Missing pipeline script: %s", script))
  }
  
  cat(sprintf("\n--- [Stage %d/%d] Running %s ---\n", i, length(pipeline_scripts), script))
  stage_start <- Sys.time()
  
  source(script, local = FALSE)
  
  elapsed <- round(as.numeric(difftime(Sys.time(), stage_start, units = "secs")), 1)
  cat(sprintf("--- [Stage %d/%d] Completed in %s sec ---\n", i, length(pipeline_scripts), elapsed))
}

# 5. Final verification summary
total_elapsed <- round(as.numeric(difftime(Sys.time(), start_all, units = "secs")), 1)
cat("\n==============================================================\n")
cat(sprintf(" All %d pipeline stages completed successfully in %s sec!\n",
            length(pipeline_scripts), total_elapsed))
cat("==============================================================\n")
cat("Generated Figures (", length(list.files("outputs/figures", pattern = "\\.png$")), "):\n", sep = "")
cat("  -", paste(list.files("outputs/figures", pattern = "\\.png$"), collapse = "\n  - "), "\n\n")
cat("Generated Tables (", length(list.files("outputs/tables", pattern = "\\.csv$")), "):\n", sep = "")
cat("  -", paste(list.files("outputs/tables", pattern = "\\.csv$"), collapse = "\n  - "), "\n")