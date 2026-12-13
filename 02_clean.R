library(tidyverse)

# Create output folders
dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# Load raw CSV and filter to 2015
hotel_raw <- read_csv("data/raw/hotel_bookings.csv")
hotel_2015 <- filter(hotel_raw, arrival_date_year == 2015)
cat("Step 0 - Start (2015 raw):", nrow(hotel_2015), "\n")

#1.Drop leakage columns and sparse company column
hotel_clean <- hotel_2015 %>%
  select(-reservation_status, -reservation_status_date, -company)
cat("Step 1 - After dropping leakage & company:", nrow(hotel_clean), "\n")

#2.Handle missing values
hotel_clean <- hotel_clean %>%
  mutate(
    children = replace_na(children, 0),
    country  = ifelse(country == "NULL", "Unknown", country),
    agent    = ifelse(agent == "NULL", "None", agent)
  )
cat("Step 2 - After missing values:", nrow(hotel_clean), "\n")


#3.Remove impossible rows (0 guests, 0 nights, ADR <= 0)
hotel_clean <- hotel_clean %>%
  filter(
    (adults + children + babies) > 0,
    (stays_in_weekend_nights + stays_in_week_nights) > 0,
    adr > 0
  )
cat("Step 3 - After removing impossible rows:", nrow(hotel_clean), "\n")

#4.Remove extreme ADR outlier (max 508.00)
hotel_clean <- hotel_clean %>%
  filter(adr < 500)
cat("Step 4 - After outlier filter (adr < 500):", nrow(hotel_clean), "\n")

#5.Convert categorical variables to factors and build arrival_date
hotel_clean <- hotel_clean %>%
  mutate(
    arrival_date = as.Date(
      paste(arrival_date_year, arrival_date_month, arrival_date_day_of_month, sep = "-"),
      format = "%Y-%B-%d"
    ),
    hotel                = factor(hotel),
    arrival_date_month   = factor(arrival_date_month, levels = month.name),
    meal                 = factor(meal),
    country              = factor(country),
    agent                = factor(agent),
    market_segment       = factor(market_segment),
    distribution_channel = factor(distribution_channel),
    reserved_room_type   = factor(reserved_room_type),
    assigned_room_type   = factor(assigned_room_type),
    deposit_type         = factor(deposit_type),
    customer_type        = factor(customer_type)
  )

#6.Count exact duplicate rows (reported only, not removed)
is_copy <- duplicated(hotel_clean)   # TRUE for every extra copy after the first
duplicate_summary <- tibble(
  total_rows                = nrow(hotel_clean),
  extra_copies              = sum(is_copy),
  extra_copies_pct          = round(mean(is_copy) * 100, 1),
  cancel_rate_copies_pct    = round(mean(hotel_clean$is_canceled[is_copy] == 1) * 100, 1),
  cancel_rate_remaining_pct = round(mean(hotel_clean$is_canceled[!is_copy] == 1) * 100, 1)
)
cat("Step 6 - Extra duplicate copies:", sum(is_copy), "\n")
print(as.data.frame(duplicate_summary))
write_csv(duplicate_summary, "outputs/tables/duplicate_summary.csv")

saveRDS(hotel_clean, "data/clean/hotel_2015_clean.rds")
cat("Saved clean data. Final rows:", nrow(hotel_clean), "\n")