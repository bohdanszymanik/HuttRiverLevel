library(tidyverse)
library(readxl)

prec_pakuratahi <- read_csv("open-meteo-41.09S175.24E465m-pakuratahi.csv", 
                        col_types = cols(time = col_datetime(format = "%Y-%m-%dT%H:%M")), 
                        skip = 3)
prec_hutt <- read_csv("open-meteo-41.02S175.25E418m-hutt.csv", 
                            col_types = cols(time = col_datetime(format = "%Y-%m-%dT%H:%M")), 
                            skip = 3)
prec_akatarawa <- read_csv("open-meteo-41.02S175.12E356m-akatarawa.csv", 
                            col_types = cols(time = col_datetime(format = "%Y-%m-%dT%H:%M")), 
                            skip = 3)

flow <- read_csv("Hutt River at Birchville-Flow.csv", 
          col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

# start by simply summing together the individual catchment precipitation data - it all flows to Birchville after all




############### Gemini sample code for a random forest implementation #####################

library(lubridate)
library(zoo)
library(ranger)

# Example: Create synthetic hourly data for demonstration
set.seed(42)
n <- 5000
hist_data <- tibble(
  timestamp = seq(ymd_hms("2025-01-01 00:00:00"), by = "hour", length.out = n),
  rainfall_mm = rpois(n, lambda = 0.5) * rgamma(n, shape = 2, scale = 1.5),
  # Simulated river level reacting to past rainfall + baseflow
  river_level_m = 1.2 + stats::filter(rainfall_mm, filter = c(0.05, 0.15, 0.25, 0.20, 0.10), sides = 1) + rnorm(n, 0, 0.05)
) %>%
  replace_na(list(river_level_m = 1.2))

# Feature Engineering Function (reusable for both training and new forecast data)
create_hydro_features <- function(df) {
  df %>%
    arrange(timestamp) %>%
    mutate(
      # 1. Short-term rainfall lags (adjust based on catchment response time)
      rain_lag1 = lag(rainfall_mm, 1),
      rain_lag2 = lag(rainfall_mm, 2),
      rain_lag3 = lag(rainfall_mm, 3),
      rain_lag6 = lag(rainfall_mm, 6),
      rain_lag12 = lag(rainfall_mm, 12),
      
      # 2. Rolling cumulative rainfall (captures soil saturation / antecedent wetness)
      rain_sum_6h  = rollapplyr(rainfall_mm, width = 6, FUN = sum, fill = NA),
      rain_sum_24h = rollapplyr(rainfall_mm, width = 24, FUN = sum, fill = NA),
      rain_sum_72h = rollapplyr(rainfall_mm, width = 72, FUN = sum, fill = NA),
      
      # 3. Seasonality (evapotranspiration varies by month/time of day)
      month = month(timestamp),
      hour = hour(timestamp)
    )
}

model_df <- create_hydro_features(hist_data) %>%
  drop_na() # Remove initial rows with NA from lagging/rolling


# 80/20 Chronological Split
split_idx <- floor(0.8 * nrow(model_df))
train_data <- model_df[1:split_idx, ]
test_data  <- model_df[(split_idx + 1):nrow(model_df), ]

# Train Random Forest model
rf_model <- ranger(
  formula = river_level_m ~ rainfall_mm + rain_lag1 + rain_lag2 + rain_lag3 + 
    rain_lag6 + rain_lag12 + rain_sum_6h + rain_sum_24h + rain_sum_72h + 
    month + hour,
  data = train_data,
  num.trees = 500,
  importance = "impurity",
  seed = 42
)

# Evaluate on test set
test_data$predicted_level <- predict(rf_model, data = test_data)$predictions

# Calculate RMSE and Nash-Sutcliffe Efficiency (NSE - standard in hydrology)
rmse <- sqrt(mean((test_data$river_level_m - test_data$predicted_level)^2))
nse  <- 1 - (sum((test_data$river_level_m - test_data$predicted_level)^2) / 
               sum((test_data$river_level_m - mean(test_data$river_level_m))^2))

cat(sprintf("Test RMSE: %.3f m | Nash-Sutcliffe Efficiency (NSE): %.3f\n", rmse, nse))




# predict future river level

# Suppose you receive 24 hours of forecasted rainfall
new_rainfall <- tibble(
  timestamp = seq(max(hist_data$timestamp) + hours(1), by = "hour", length.out = 24),
  rainfall_mm = c(0, 2, 5, 12, 18, 10, 4, 1, rep(0, 16)) # Heavy storm event
)

# Combine the last 72 hours of historical rainfall with the new forecast rainfall
recent_history <- hist_data %>%
  select(timestamp, rainfall_mm) %>%
  slice_tail(n = 72)

combined_rain <- bind_rows(recent_history, new_rainfall)

# Generate features across the boundary, then filter to only the future timestamps
future_features <- create_hydro_features(combined_rain) %>%
  filter(timestamp %in% new_rainfall$timestamp)

# Generate river level predictions
future_features$predicted_river_level_m <- predict(rf_model, data = future_features)$predictions

# View forecast output
future_features %>%
  select(timestamp, rainfall_mm, rain_sum_24h, predicted_river_level_m) %>%
  print(n = 24)
