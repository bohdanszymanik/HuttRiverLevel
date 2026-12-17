# Predict Hutt river level based on previous hours/days rainfall

# Use lagging rainfall data obtained from Greater Wellington monitoring + OpenMeteo forecasts
# to predict future river level

# Rainfall levels early in the day, and over previous days will affect expected river level

# For modelling let's try random forest then gradient boost

library(tidyverse)
library(zoo)
library(ranger)

# source predicted rainfall from openmeteo - we can see what this looks like with
# locally downloaded csvs from openmeteo
# om_prec_pakuratahi <- read_csv("open-meteo-41.09S175.24E465m-pakuratahi.csv", 
#                         col_types = cols(time = col_datetime(format = "%Y-%m-%dT%H:%M")), 
#                         skip = 3)
# om_prec_hutt <- read_csv("open-meteo-41.02S175.25E418m-hutt.csv", 
#                             col_types = cols(time = col_datetime(format = "%Y-%m-%dT%H:%M")), 
#                             skip = 3)
# om_prec_akatarawa <- read_csv("open-meteo-41.02S175.12E356m-akatarawa.csv", 
#                             col_types = cols(time = col_datetime(format = "%Y-%m-%dT%H:%M")), 
#                             skip = 3)

# Source downloaded csv versions of the historical rainfall data - manual downloads from
# the GW monitoring site - much faster this way than downloading on demand
Hutt_River_at_Kaitoke_Headworks_Rainfall <- read_csv("Hutt River at Kaitoke Headworks-Rainfall.csv",
                                                     col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

Hutt_River_at_Te_Marua_Rainfall <- read_csv("Hutt River at Te Marua-Rainfall.csv",
                                                     col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

Mangaroa_River_at_Maymorn_Pump_Station_Rainfall <- read_csv("Mangaroa River at Maymorn Pump Station-Rainfall.csv",
                                            col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

Akatarawa_River_at_Cemetery_Rainfall <- read_csv("Akatarawa River at Cemetery-Rainfall.csv",
                                                            col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

Pakuratahi_River_at_Centre_Ridge_Rainfall <- read_csv("Pakuratahi River at Centre Ridge-Rainfall.csv",
                                                 col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

Tauherenikau_at_Bull_Mound_Rainfall <- read_csv("Tauherenikau at Bull Mound-Rainfall.csv",
                                                      col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

# we can also retrieve these programmatically but it's really slow
# Greater Wellington data downloads are done with a GET
# Looking in the GW environmental dashboard with browser devtools shows the request activity
# https://hilltop.gw.govt.nz/Data.hts/?Service=Hilltop&Request=GetData&Site=Akatarawa%20River%20at%20Cemetery&Measurement=Rainfall&From=10/12/2026%2000:00:00&To=17/12/2026%2023:59:59&Interval=1%20Hour&Alignment=1%20Hour&ShowQuality=Yes


read_url <- function(url){
  resp <- httr2::request(url) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  
  xml2::read_xml(resp)
}

# # test retrieving rainfall data
# ar <- read_url("https://hilltop.gw.govt.nz/Data.hts/?Service=Hilltop&Request=GetData&Site=Akatarawa%20River%20at%20Cemetery&Measurement=Rainfall&From=10/12/2026%2000:00:00&To=17/12/2026%2023:59:59&Interval=1%20Hour&Alignment=1%20Hour&ShowQuality=Yes")
# entries_ar <- xml2::xml_find_all(ar, ".//Data/E")
# ar_rainfall <- tibble(
#   date_hr = entries |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./T"))),
#   rainfall = entries |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./I1"))),
#   quality = entries |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./Q1")))
# ) |>
#   mutate(
#     date_hr = ymd_hms(date_hr, tz = "Pacific/Auckland"),
#     rainfall = as.numeric(rainfall),
#     quality = as.integer(quality)
#   )
# 
# # test retrieving river flow data
# bv <- read_url("https://hilltop.gw.govt.nz/Data.hts/?Service=Hilltop&Request=GetData&Site=Hutt%20River%20at%20Birchville&Measurement=Flow%20[Flow]&From=03/12/2026%2000:00:00&To=17/12/2026%2023:59:59&Interval=undefined&ShowQuality=Yes")
# entries_bv <- xml2::xml_find_all(bv, ".//Data/E")
# bv_flow <- tibble(
#   date_hr = entries_bv |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./T"))),
#   flow = entries_bv |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./I1"))),
#   quality = entries_bv |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./Q1")))
# ) |>
#   mutate(
#     date_hr = ymd_hms(date_hr, tz = "Pacific/Auckland"),
#     flow = as.numeric(flow),
#     quality = as.integer(quality)
#   )

# Create a function to download the measurements
gw_monitoring <- function(measure_type = c("rainfall", "flow"), site, start_dt, end_dt) {
  
  measure_type <- match.arg(measure_type)
  site_url <- utils::URLencode(site)
  start_dt_url <- utils::URLencode(start_dt)
  end_dt_url <- utils::URLencode(end_dt)
  
  get_measures <- 
    switch(
      measure_type,
      rainfall = read_url(str_glue("https://hilltop.gw.govt.nz/Data.hts/?Service=Hilltop&Request=GetData&Site={site_url}&Measurement=Rainfall&From={start_dt_url}&To={end_dt_url}&Interval=1%20Hour&Alignment=1%20Hour&ShowQuality=Yes")),
      flow = read_url(str_glue("https://hilltop.gw.govt.nz/Data.hts/?Service=Hilltop&Request=GetData&Site={site_url}&Measurement=Flow%20[Flow]&From={start_dt_url}&To={end_dt_url}&Interval=1%20Hour&Alignment=1%20Hour&ShowQuality=Yes"))
    )
  get_measures
  
  measures_xml <- xml2::xml_find_all(get_measures, ".//Data/E")
  measures <- tibble(
    date_hr = measures_xml |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./T"))),
    m = measures_xml |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./I1"))),
    quality = measures_xml |> map_chr(\(x) xml2::xml_text(xml2::xml_find_first(x, "./Q1")))
  ) |>
    mutate(
      date_hr = ymd_hms(date_hr, tz = "Pacific/Auckland"),
      m = as.numeric(m),
      quality = as.integer(quality)
    ) |>
    rename_with(\(x) measure_type, m)
  measures
  
}

gw_monitoring("flow", "Hutt River at Birchville", "10/12/2026 00:00:00", "17/12/2026 23:59:59")
gw_monitoring("rainfall", "Akatarawa River at Cemetery", "10/12/2026 00:00:00", "17/12/2026 23:59:59")

# this is slow - better to use the previously downloaded csvs
# Akatarawa_River_at_Cemetery_Rainfall <- gw_monitoring("rainfall", "Akatarawa River at Cemetery", "01/01/2021 00:00:00", "17/12/2026 23:59:59")
# Hutt_River_at_Kaitoke_Headworks_Rainfall <- gw_monitoring("rainfall", "Hutt River at Kaitoke Headworks", "01/01/2021 00:00:00", "17/12/2026 23:59:59")
# Hutt_River_at_Te_Marua_Rainfall <- gw_monitoring("rainfall", "Hutt River at Te Marua", "01/01/2021 00:00:00", "17/12/2026 23:59:59")
# Mangaroa_River_at_Maymorn_Pump_Station_Rainfall <- gw_monitoring("rainfall", "Mangaroa River at Maymorn Pump Station", "01/01/2021 00:00:00", "17/12/2026 23:59:59")
# Pakuratahi_River_at_Centre_Ridge_Rainfall <- gw_monitoring("rainfall", "Pakuratahi River at Centre Ridge", "01/01/2021 00:00:00", "17/12/2026 23:59:59")
# Tauherenikau_at_Bull_Mound_Rainfall <- gw_monitoring("rainfall", "Tauherenikau at Bull Mound", "01/01/2021 00:00:00", "17/12/2026 23:59:59")

# start by simply summing together the individual catchment precipitation data - it all flows to Birchville after all

rainfall_list <- list(
  Akatarawa_River_at_Cemetery_Rainfall,
  Hutt_River_at_Kaitoke_Headworks_Rainfall, 
  Hutt_River_at_Te_Marua_Rainfall,
  Mangaroa_River_at_Maymorn_Pump_Station_Rainfall,
  Pakuratahi_River_at_Centre_Ridge_Rainfall,
  Tauherenikau_at_Bull_Mound_Rainfall
)

# Aggregated rainfall across all chosen monitoring sites
rainfall <- rainfall_list %>%
  map(\(df) select(df, -last_col())) %>%
  bind_rows() %>%
  group_by(`Date (NZST)`) %>%
  summarise(rainfall = sum(`Rainfall (mm)`, na.rm = TRUE), .groups = "drop")

glimpse(rainfall)

# aggregate by day to generate a quick historical graph
rainfall_daily_totals <- rainfall %>%
  mutate(date = as_date(`Date (NZST)`)) %>%
  group_by(date) %>%
  summarise(daily_rainfall = sum(rainfall, na.rm = TRUE), .groups = "drop")

ggplot(rainfall_daily_totals, aes(x = date, y = daily_rainfall)) +
  geom_col(fill = "#2b8cbe", width = 0.7) +
  scale_x_date(date_labels = "%d %b", date_breaks = "1 day") +
  labs(
    title = "Daily Aggregated Values",
    x = "Date",
    y = "Total Value"
  ) +
  theme_minimal()


# now let's read in the historical Birchville flow data
flow <- read_csv("Hutt River at Birchville-Flow.csv", 
          col_types = cols(`Date (NZST)` = col_datetime(format = "%d/%m/%Y %H:%M:%S")))

glimpse(flow)

rainfall_flow <- full_join(rainfall, flow %>% select(1:2), by = "Date (NZST)") %>%
  arrange(`Date (NZST)`) %>%
  rename(
    date = `Date (NZST)`,
    flow = `Flow (m3/sec)`
  ) %>%
  mutate(across(where(is.numeric), \(x) replace_na(x, 0)))

# relabel columns ... and it's not necessary but we're checking here if we have
# data captured within the hour so that it could be aggregated up - if we do have to
# then we sum the rainfall but mean the flow. I blame copilot for that.
rainfall_flow_hrly <- rainfall_flow %>%
  mutate(date_hr = floor_date(date, unit = "hour")) %>%
  group_by(date_hr) %>%
  summarise(
    rainfall = sum(rainfall, na.rm = TRUE),
    flow     = mean(flow, na.rm = TRUE),
    .groups  = "drop"
  )

glimpse(rainfall_flow_hrly)

create_hydro_features <- function(df) {
  df %>%
    arrange(date_hr) %>%
    mutate(
      # 1. Short-term rainfall lags (adjust based on catchment response time)
      rain_lag1 = lag(rainfall, 1),
      rain_lag2 = lag(rainfall, 2),
      rain_lag3 = lag(rainfall, 3),
      rain_lag6 = lag(rainfall, 6),
      rain_lag12 = lag(rainfall, 12),
      
      # 2. Rolling cumulative rainfall (captures soil saturation / antecedent wetness)
      rain_sum_6h  = rollapplyr(rainfall, width = 6, FUN = sum, fill = NA),
      rain_sum_24h = rollapplyr(rainfall, width = 24, FUN = sum, fill = NA),
      rain_sum_72h = rollapplyr(rainfall, width = 72, FUN = sum, fill = NA),
      
      # 3. Seasonality (evapotranspiration varies by month/time of day)
      month = month(date_hr),
      hour = hour(date_hr)
    )
}

model_rainfall_flow <- create_hydro_features(rainfall_flow_hrly) %>%
  drop_na() # Remove initial rows with NA from lagging/rolling

model_rainfall_flow <- create_hydro_features(rainfall_flow) %>%
  drop_na() # Remove initial rows with NA from lagging/rolling

glimpse(model_rainfall_flow)

# 80/20 Chronological Split
split_idx <- floor(0.8 * nrow(model_rainfall_flow))
train_mrf <- model_rainfall_flow[1:split_idx, ]
test_mrf  <- model_rainfall_flow[(split_idx + 1):nrow(model_rainfall_flow), ]



# first we try random forest... then we try gradient boost

# Train Random Forest model
rf_model <- ranger(
  formula = flow ~ rainfall + rain_lag1 + rain_lag2 + rain_lag3 + 
    rain_lag6 + rain_lag12 + rain_sum_6h + rain_sum_24h + rain_sum_72h + 
    month + hour,
  data = train_mrf,
  num.trees = 500,
  importance = "impurity",
  seed = 42
)

# Evaluate on test set
test_mrf$predicted_level <- predict(rf_model, data = test_mrf)$predictions

# Calculate RMSE and Nash-Sutcliffe Efficiency (NSE - standard in hydrology)
rmse <- sqrt(mean((test_mrf$flow - test_mrf$predicted_level)^2))
nse  <- 1 - (sum((test_mrf$flow - test_mrf$predicted_level)^2) / 
               sum((test_mrf$flow - mean(test_mrf$flow))^2))

cat(sprintf("Test RMSE: %.3f m | Nash-Sutcliffe Efficiency (NSE): %.3f\n", rmse, nse))
# Copilot says... in hydrology, an NSE > 0.75 is generally considered a very good model fit; 1.0 is a perfect match

# to predict we need predicted rainfall at the locations we used for training
# I've got the locations roughly here... but you can get them more accurately
# from the Greater Wellington ArcGIS monitoring map (in NZTM which needs conversion to WGS84 lat lon)
# Akatarawa_River_at_Cemetery             175.10, -41.09
# Mangaroa_River_at_Maymorn_Pump_Station  175.13, -41.10
# Hutt_River_at_Kaitoke_Headworks         175.19, -41.06
# Hutt_River_at_Te_Marua                  175.14, -41.07
# Pakuratahi_River_at_Centre_Ridge        175.19, -41.12
# Tauherenikau_at_Bull_Mound              175.32, -40.98

# the question comes up... how comparable is openmeteo's forecast for a location to
# the actual measured rainfall?

library(devtools)
devtools::load_all("..//ropenmeteo")

# let's check Bull Mound as an example over the last two weeks and compare to actual measures

openmeteo_bull_mound_last_2_weeks <- get_ensemble_forecast(
  latitude = -40.98,
  longitude = 175.32,
  forecast_days = 3,
  past_days = 14,
  model = "ecmwf_ifs",
  variables = c("precipitation"))


bull_mound_actual_last_2_weeks <- gw_monitoring("rainfall", 
                                     "Tauherenikau at Bull Mound", 
                                     format(today() - days(14), "%d/%m/%Y 00:00"), 
                                     format(today(), "%d/%m/%Y 00:00"))

compare_actual_and_openmeteo_rainfall_at_bull_mound <- 
  openmeteo_bull_mound_last_2_weeks |> 
  left_join(bull_mound_actual_last_2_weeks, by = join_by(datetime == date_hr))
glimpse(compare_actual_and_openmeteo_rainfall_at_bull_mound)

ggplot(compare_actual_and_openmeteo_rainfall_at_bull_mound, aes(x = datetime)) +
  geom_line(aes(y = rainfall, colour = "Actual Rainfall")) +
  geom_line(aes(y = prediction, colour = "Predicted rainfall")) +
  labs(
    title = "Predicted versus Actual Rainfall at Bull Mound",
    x = "Date and Time",
    y = "Rainfall (mm)",
    colour = "Source"
  ) +
  theme_minimal()

# in my particular case what I see is Open Meteo underestimating the high peaks but otherwise
# it's not completely out of whack.

# so let's continue.. we'll use 7 days of OpenMeteo forecast rainfall and 
# 3 days of historical actual rainfall to predict future river level
#
forecast_Akatarawa_River_at_Cemetery <- get_ensemble_forecast(
  latitude = -41.10,
  longitude = 175.13,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))
head(forecast_Akatarawa_River_at_Cemetery)

forecast_Mangaroa_River_at_Maymorn_Pump_Station <- get_ensemble_forecast(
  latitude = -41.09,
  longitude = 175.10,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))

forecast_Mangaroa_River_at_Maymorn_Pump_Station <- get_ensemble_forecast(
  latitude = -41.09,
  longitude = 175.10,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))

forecast_Hutt_River_at_Kaitoke_Headworks <- get_ensemble_forecast(
  latitude = -41.06,
  longitude = 175.19,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))

forecast_Hutt_River_at_Te_Marua <- get_ensemble_forecast(
  latitude = -41.07,
  longitude = 175.14,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))

forecast_Pakuratahi_River_at_Centre_Ridge <- get_ensemble_forecast(
  latitude = -41.12,
  longitude = 175.19,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))

forecast_Tauherenikau_at_Bull_Mound <- get_ensemble_forecast(
  latitude = -40.98,
  longitude = 175.32,
  forecast_days = 7,
  past_days = 0,
  model = "ecmwf_ifs",
  variables = c("precipitation"))

# I add these together - so the data should mirror the shape of 
# the first two columns of rainfall_flow_hrly 
# ie 
#   date_hr <dttm>, rainfall <dbl>, flow <dbl>

openmeteo_predicted_rainfall_list <- 
  list(
    forecast_Akatarawa_River_at_Cemetery,
    forecast_Mangaroa_River_at_Maymorn_Pump_Station,
    forecast_Hutt_River_at_Kaitoke_Headworks,
    forecast_Hutt_River_at_Te_Marua,
    forecast_Pakuratahi_River_at_Centre_Ridge,
    forecast_Tauherenikau_at_Bull_Mound
)

openmeteo_predicted_rainfall_next7 <- openmeteo_predicted_rainfall_list %>%
  map(\(df) select(df, -last_col())) %>%
  bind_rows() %>%
  group_by(datetime) %>%
  summarise(rainfall = sum(prediction, na.rm = TRUE), .groups = "drop") |>
  rename(date_hr = datetime)

glimpse (openmeteo_predicted_rainfall_next7)

openmeteo_predicted_rainfall_next7 |>
  ggplot(aes(x = date_hr, y = rainfall)) +
  geom_line() 

# and now... get the last 3 days worth of actual rainfall

Akatarawa_River_at_Cemetery_Rainfall_past3 <- gw_monitoring("rainfall", "Akatarawa River at Cemetery", format(today() - days(3), "%d/%m/%Y 00:00"), format(today(), "%d/%m/%Y 00:00"))
Hutt_River_at_Kaitoke_Headworks_Rainfall_past3 <- gw_monitoring("rainfall", "Hutt River at Kaitoke Headworks", format(today() - days(3), "%d/%m/%Y 00:00"), format(today(), "%d/%m/%Y 00:00"))
Hutt_River_at_Te_Marua_Rainfall_past3 <- gw_monitoring("rainfall", "Hutt River at Te Marua", format(today() - days(3), "%d/%m/%Y 00:00"), format(today(), "%d/%m/%Y 00:00"))
Mangaroa_River_at_Maymorn_Pump_Station_Rainfall_past3 <- gw_monitoring("rainfall", "Mangaroa River at Maymorn Pump Station", format(today() - days(3), "%d/%m/%Y 00:00"), format(today(), "%d/%m/%Y 00:00"))
Pakuratahi_River_at_Centre_Ridge_Rainfall_past3 <- gw_monitoring("rainfall", "Pakuratahi River at Centre Ridge", format(today() - days(3), "%d/%m/%Y 00:00"), format(today(), "%d/%m/%Y 00:00"))
Tauherenikau_at_Bull_Mound_Rainfall_past3 <- gw_monitoring("rainfall", "Tauherenikau at Bull Mound", format(today() - days(3), "%d/%m/%Y 00:00"), format(today(), "%d/%m/%Y 00:00"))

rainfall_list_past3 <- list(
  Akatarawa_River_at_Cemetery_Rainfall_past3,
  Hutt_River_at_Kaitoke_Headworks_Rainfall_past3,
  Hutt_River_at_Te_Marua_Rainfall_past3,
  Mangaroa_River_at_Maymorn_Pump_Station_Rainfall_past3,
  Pakuratahi_River_at_Centre_Ridge_Rainfall_past3,
  Tauherenikau_at_Bull_Mound_Rainfall_past3
)

# Aggregated rainfall across all chosen monitoring sites over the last 3 days
rainfall_past3 <- rainfall_list_past3 %>%
  map(\(df) select(df, -last_col())) %>%
  bind_rows() %>%
  group_by(date_hr) %>%
  summarise(rainfall = sum(rainfall, na.rm = TRUE), .groups = "drop")


# TBD we combine the past 3 days rainfall with the predicted rainfall to create the features

# need to use these predicted rainfall values to extend the tibble
# what goes in create_hydro_features is date_hr, rainfall, flow which we get from rainfall_flow_hrly
# with prediction we just send in 0s for the flow?

# rainfall_flow_hrly last row is 2026-12-15 18:00:00
# first row on the openmeteo data is 2026-12-15 00:00:00
# I only want the new openmeteo data that comes after the max datetime in rainfall_flow_hrly
glimpse(rainfall_flow_hrly)

# this is what I was doing when I simply had all the historical data up to the present
# openmeteo_predicted_rainfall |> filter(date_hr > max(rainfall_flow_hrly$date_hr)) |> glimpse()

# combine data so that rows are only for the future but they incorporate lag data
# from the past
# current_future_rainfall_flow <- bind_rows(
#   rainfall_flow_hrly,
#   openmeteo_predicted_rainfall |> filter(date_hr > max(rainfall_flow_hrly$date_hr)) |> mutate(flow = 0)
# )

current_future_rainfall <- bind_rows(
  openmeteo_predicted_rainfall_next7,
  rainfall_past3
)

current_future_rainfall |>
  ggplot(aes(x = date_hr, y = rainfall)) +
  geom_line() 

future_rainfall_features_flow <- create_hydro_features(current_future_rainfall)

# Generate river level predictions
future_rainfall_features_flow$predicted_river_level_m <- predict(rf_model, data = future_rainfall_features_flow)$predictions

# View forecast output
future <- future_rainfall_features_flow %>%
  select(date_hr, rainfall, rain_sum_24h, predicted_river_level_m) %>%
  print(n = 24)

future |>
  ggplot(aes(x = date_hr, y = rainfall)) +
  geom_line() 

ggplot(future, aes(x = date_hr)) +
  geom_line(aes(y = rainfall, colour = "Predicted rainfall")) +
  geom_line(aes(y = predicted_river_level_m, colour = "Predicted river level")) +
  labs(
    title = "Predicted Birchville Flow versus Predicted Rainfall",
    x = "Date and Time",
    y = "",
    colour = "Source"
  ) +
  theme_minimal()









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
