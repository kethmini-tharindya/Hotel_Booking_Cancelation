library(tidyverse)
library(naniar)
library(corrplot)

# Create output folder upfront
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# Load raw (for missingness plot) and engineered 2015 datasets
hotel_raw <- read_csv("data/raw/hotel_bookings.csv")
hotel_2015_raw <- filter(hotel_raw, arrival_date_year == 2015)
hotel_features <- readRDS("data/clean/hotel_2015_features.rds")

# 1. Missing data plot before cleaning (including literal "NULL" strings)
p_missing <- hotel_2015_raw %>%
  mutate(across(where(is.character), ~ na_if(., "NULL"))) %>%
  gg_miss_var(show_pct = TRUE) +
  labs(title = "Missing Values Before Cleaning (2015 Subset)", x = "Variable", y = "Missing (%)") +
  theme_minimal()
ggsave("outputs/figures/01_missing_before_cleaning.png", p_missing, width = 8, height = 6, dpi = 300)

# 2. Cancellation rate by lead-time band
p_lead <- ggplot(hotel_features, aes(x = lead_time_band, fill = is_canceled)) +
  geom_bar(position = "fill") +
  labs(title = "Cancellation Rate Rises From ~11% to ~75% With Lead Time",
       x = "Lead Time", y = "Proportion", fill = "Canceled") +
  theme_minimal()
ggsave("outputs/figures/02_cancel_by_lead_time.png", p_lead, width = 7, height = 5, dpi = 300)

# 3a. Cancellation rate by deposit type & hotel (with sample counts n)
p_deposit <- hotel_features %>%
  count(hotel, deposit_type, is_canceled) %>%
  group_by(hotel, deposit_type) %>%
  mutate(prop = n / sum(n), total_n = sum(n)) %>%
  ggplot(aes(x = deposit_type, y = prop, fill = is_canceled)) +
  geom_col() +
  geom_text(data = ~ distinct(.x, hotel, deposit_type, total_n),
            aes(x = deposit_type, y = 1.04, label = paste0("n=", total_n)),
            inherit.aes = FALSE, size = 3) +
  facet_wrap(~ hotel) +
  scale_y_continuous(limits = c(0, 1.12)) +
  labs(title = "Non-Refundable Deposits Have ~99% Cancellation (Refundable n = 4)",
       x = "Deposit Type", y = "Proportion", fill = "Canceled") +
  theme_minimal()
ggsave("outputs/figures/03_cancel_by_deposit_hotel.png", p_deposit, width = 8, height = 5, dpi = 300)

# 3b. Cancellation rate by market segment (with sample counts n)
p_segment <- hotel_features %>%
  count(market_segment, is_canceled) %>%
  group_by(market_segment) %>%
  mutate(prop = n / sum(n), total_n = sum(n)) %>%
  ggplot(aes(x = reorder(market_segment, prop * (is_canceled == "Yes")), y = prop, fill = is_canceled)) +
  geom_col() +
  geom_text(data = ~ distinct(.x, market_segment, total_n),
            aes(x = market_segment, y = 1.06, label = paste0("n=", total_n)),
            inherit.aes = FALSE, size = 3) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 1.15)) +
  labs(title = "Groups Lead Cancellations (~64%); Undefined & Complementary Have Tiny n",
       x = "Market Segment", y = "Proportion", fill = "Canceled") +
  theme_minimal()
ggsave("outputs/figures/04_cancel_by_segment.png", p_segment, width = 8, height = 5, dpi = 300)

# 4. Monthly cancellation rate (Jul-Dec 2015)
p_monthly <- hotel_features %>%
  count(arrival_date_month, is_canceled) %>%
  group_by(arrival_date_month) %>%
  mutate(prop = n / sum(n), cancel_pct = paste0(round(prop * 100, 1), "%")) %>%
  ggplot(aes(x = arrival_date_month, y = prop, fill = is_canceled)) +
  geom_col() +
  geom_text(data = ~ filter(.x, is_canceled == "Yes"),
            aes(label = cancel_pct, y = prop / 2),
            color = "white", fontface = "bold", size = 3.5) +
  labs(title = "Monthly Cancellation Rate Falls From Summer to Winter (Jul-Dec 2015)",
       x = "Month", y = "Proportion of Bookings", fill = "Canceled") +
  theme_minimal()
ggsave("outputs/figures/05_monthly_bookings_cancels.png", p_monthly, width = 7, height = 5, dpi = 300)

# 5. ADR by room type (boxplot)
p_adr <- ggplot(hotel_features, aes(x = reserved_room_type, y = adr, fill = reserved_room_type)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Average Daily Rate (ADR) Increases Across Higher Room Tiers",
       x = "Room Type", y = "ADR (EUR)") +
  theme_minimal()
ggsave("outputs/figures/06_adr_by_room_type.png", p_adr, width = 7, height = 5, dpi = 300)

# 6. Correlation heatmap of numeric predictors
num_cols <- hotel_features %>%
  mutate(is_canceled_num = ifelse(is_canceled == "Yes", 1, 0)) %>%
  select(is_canceled_num, lead_time, total_nights, total_guests, adr,
         previous_cancellations, booking_changes, days_in_waiting_list, total_of_special_requests)

png("outputs/figures/07_correlation_heatmap.png", width = 800, height = 700, res = 120)
corrplot(cor(num_cols), method = "color", type = "upper", tl.cex = 0.8, addCoef.col = "black", number.cex = 0.7)
dev.off()