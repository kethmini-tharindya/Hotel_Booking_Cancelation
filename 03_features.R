library(tidyverse)

# Create output folder
dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)

# Load cleaned 2015 data
hotel_clean <- readRDS("data/clean/hotel_2015_clean.rds")

hotel_features <- hotel_clean %>%
  mutate(
    # Total stay length (captures booking commitment)
    total_nights = stays_in_weekend_nights + stays_in_week_nights,
    
    # Total party size (captures group vs. solo travel)
    total_guests = adults + children + babies,
    
    # Lead-time bands (captures non-linear advance booking risk)
    lead_time_band = cut(
      lead_time,
      breaks = c(-1, 7, 30, 90, 180, Inf),
      labels = c("0-7 days", "8-30 days", "31-90 days", "91-180 days", "180+ days")
    ),
    
    # Drop unused month levels
    arrival_date_month = droplevels(arrival_date_month),
    
    # Room changed flag (reassigned guests rarely cancel)
    room_changed = factor(
      ifelse(as.character(reserved_room_type) != as.character(assigned_room_type),
             "Yes", "No")
    ),
    
    # Family flag 
    is_family = factor(
      ifelse((children + babies) > 0, "Yes", "No")
    ),
    
    # Group rare countries into top 10 + "Other"
    country_grouped = fct_lump_n(country, n = 10, other_level = "Other"),
    
    # Group rare agents into top 10 + "Other"
    agent_grouped = fct_lump_n(agent, n = 10, other_level = "Other"),
    
    # Target variable as factor for classification
    is_canceled = factor(is_canceled, levels = c(0, 1), labels = c("No", "Yes"))
  )

saveRDS(hotel_features, "data/clean/hotel_2015_features.rds")
cat("Saved features dataset. Final rows:", nrow(hotel_features), "\n")
