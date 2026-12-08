library(tidyverse)
library(naniar)
#Assigning the data as variable
hotel_raw <- read_csv("data/raw/hotel_bookings.csv")
class(hotel_raw$arrival_date_year)

#Filtering data only to 2015
hotel_2015 <- filter(hotel_raw, arrival_date_year == 2015)
nrow(hotel_raw)
nrow(hotel_2015)
cat("Rows before filter:", nrow(hotel_raw), "\n")
glimpse(hotel_2015)
summary(hotel_2015)
sum(duplicated(hotel_2015))

#Missing values check
colSums(is.na(hotel_2015))
miss_var_summary(hotel_2015)

hotel_2015 %>%
  summarise(
    agent_null   = sum(agent == "NULL"),
    company_null = sum(company == "NULL"),
    country_null = sum(country == "NULL")
  )

#Frequency tables
hotel_2015 %>% count(is_canceled)
hotel_2015 %>% count(hotel, sort = TRUE)
hotel_2015 %>% count(deposit_type, sort = TRUE)
hotel_2015 %>% count(market_segment, sort = TRUE)
hotel_2015 %>% count(customer_type, sort = TRUE)
hotel_2015 %>% count(meal, sort = TRUE)
