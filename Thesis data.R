file.choose()
setwd("/Users/alexandernemski/Documents/R Codes ")
install.packages(c("readxl", "tidyverse", "forecast", "tseries"))
library(readxl)
library(tidyverse)
library(forecast)
library(tseries)

raw <- read_excel("ds-045409__custom_20195403_spreadsheet.xlsx", 
                  sheet = "Sheet 1", 
                  col_names = FALSE)
# Extract time periods
time_labels <- as.character(raw[10, 2:121])

# Country names and regions
country_names <- c("Belgium", "Bulgaria", "Czechia", "Germany", 
                   "France", "Hungary", "Italy", "Netherlands", 
                   "Poland", "Romania")

regions <- c("West", "East", "East", "West",
             "West", "East", "West", "West",
             "East", "East")

# Extract data rows
data_rows <- raw[13:22, 2:121]

# Build long dataframe
df <- data_rows %>%
  mutate(country = country_names, region = regions) %>%
  pivot_longer(cols = 1:120, names_to = "col_idx", values_to = "quantity_100kg") %>%
  mutate(
    date = rep(time_labels, times = 10),
    quantity_tons = as.numeric(quantity_100kg) / 10,
    date = as.Date(paste0(date, "-01"))
  ) %>%
  select(country, region, date, quantity_tons) %>%
  arrange(country, date)

# Check missing values
df %>% group_by(country) %>% 
  summarise(missing = sum(is.na(quantity_tons))) %>% print()
# STEP 2: DEFINE SHOCK WINDOWS
baseline_end   <- as.Date("2019-12-01")
covid_start    <- as.Date("2020-01-01")
covid_end      <- as.Date("2021-12-01")
war_start      <- as.Date("2022-03-01")
war_end        <- as.Date("2024-12-01")

# STEP 3: FORECAST FUNCTION
run_forecast <- function(country_data, country_name) {
  
  train <- country_data %>% filter(date <= baseline_end)
  full  <- country_data
  
  ts_train <- ts(train$quantity_tons, start = c(2015, 1), frequency = 12)
  
  all_dates <- full %>% filter(date > baseline_end) %>% pull(date)
  
  results <- list()
  
  for (i in seq_along(all_dates)) {
    target_date <- all_dates[i]
    
    history <- full %>% filter(date < target_date) %>% pull(quantity_tons)
    ts_hist <- ts(history, start = c(2015, 1), frequency = 12)
    
    actual <- full %>% filter(date == target_date) %>% pull(quantity_tons)
    
    # Seasonal naive forecast
    sn_fc <- tail(snaive(ts_hist, h = 1)$mean, 1)
    
    # ARIMA forecast
    arima_fc <- tryCatch({
      fit <- auto.arima(ts_hist, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
      forecast(fit, h = 1)$mean[1]
    }, error = function(e) NA)
    
    results[[i]] <- tibble(
      country = country_name,
      date = target_date,
      actual = actual,
      snaive_fc = as.numeric(sn_fc),
      arima_fc = as.numeric(arima_fc)
    )
  }
  
  bind_rows(results)
}

# STEP 4: RUN FOR ALL COUNTRIES
cat("Starting forecasts... this will take 20-40 minutes\n")

all_results <- map2_dfr(
  split(df, df$country),
  country_names,
  ~ {
    cat("Processing:", .y, "\n")
    run_forecast(.x, .y)
  }
)

cat("Forecasts complete!\n")

# STEP 5: CALCULATE RMSE AND MAE BY PERIOD

all_results <- all_results %>%
  mutate(period = case_when(
    date >= covid_start & date <= covid_end ~ "COVID",
    date >= war_start   & date <= war_end   ~ "WAR",
    TRUE ~ "TRANSITION"
  )) %>%
  filter(period != "TRANSITION") %>%
  left_join(df %>% select(country, region) %>% distinct(), by = "country")

# By country and period
accuracy_table <- all_results %>%
  group_by(country, region, period) %>%
  summarise(
    RMSE_snaive = sqrt(mean((actual - snaive_fc)^2, na.rm = TRUE)),
    MAE_snaive  = mean(abs(actual - snaive_fc), na.rm = TRUE),
    RMSE_arima  = sqrt(mean((actual - arima_fc)^2, na.rm = TRUE)),
    MAE_arima   = mean(abs(actual - arima_fc), na.rm = TRUE),
    .groups = "drop"
  )

print(accuracy_table)

# By region and period
regional_accuracy <- all_results %>%
  group_by(region, period) %>%
  summarise(
    RMSE_snaive = sqrt(mean((actual - snaive_fc)^2, na.rm = TRUE)),
    MAE_snaive  = mean(abs(actual - snaive_fc), na.rm = TRUE),
    RMSE_arima  = sqrt(mean((actual - arima_fc)^2, na.rm = TRUE)),
    MAE_arima   = mean(abs(actual - arima_fc), na.rm = TRUE),
    .groups = "drop"
  )

print(regional_accuracy)

# STEP 6: SAVE RESULTS
write_csv(accuracy_table, "accuracy_by_country.csv")
write_csv(regional_accuracy, "accuracy_by_region.csv")
write_csv(all_results, "all_forecasts.csv")

cat("Results saved!\n")

# BASELINE forecast errors (within-sample comparison)
# We need to also evaluate the model on a held-out baseline period
# Use 2015-2017 as training, 2018-2019 as baseline evaluation

baseline_results <- map2_dfr(
  split(df, df$country),
  country_names,
  ~ {
    country_data <- .x
    country_name <- .y
    
    train_end <- as.Date("2017-12-01")
    eval_start <- as.Date("2018-01-01")
    eval_end <- as.Date("2019-12-01")
    
    eval_dates <- country_data %>% 
      filter(date >= eval_start & date <= eval_end) %>% 
      pull(date)
    
    results <- list()
    
    for (i in seq_along(eval_dates)) {
      target_date <- eval_dates[i]
      
      history <- country_data %>% filter(date < target_date) %>% pull(quantity_tons)
      ts_hist <- ts(history, start = c(2015, 1), frequency = 12)
      actual <- country_data %>% filter(date == target_date) %>% pull(quantity_tons)
      
      sn_fc <- tail(snaive(ts_hist, h = 1)$mean, 1)
      
      arima_fc <- tryCatch({
        fit <- auto.arima(ts_hist, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
        forecast(fit, h = 1)$mean[1]
      }, error = function(e) NA)
      
      results[[i]] <- tibble(
        country = country_name,
        date = target_date,
        actual = actual,
        snaive_fc = as.numeric(sn_fc),
        arima_fc = as.numeric(arima_fc)
      )
    }
    bind_rows(results)
  }
)

# Baseline accuracy
baseline_accuracy <- baseline_results %>%
  left_join(df %>% select(country, region) %>% distinct(), by = "country") %>%
  group_by(country, region) %>%
  summarise(
    RMSE_snaive = sqrt(mean((actual - snaive_fc)^2, na.rm = TRUE)),
    MAE_snaive  = mean(abs(actual - snaive_fc), na.rm = TRUE),
    RMSE_arima  = sqrt(mean((actual - arima_fc)^2, na.rm = TRUE)),
    MAE_arima   = mean(abs(actual - arima_fc), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(period = "BASELINE")

print(baseline_accuracy)
write_csv(baseline_accuracy, "accuracy_baseline.csv")
cat("Baseline done!\n")

# Combine all periods into one master table
full_comparison <- bind_rows(
  baseline_accuracy %>% select(country, region, period, 
                               RMSE_snaive, MAE_snaive, 
                               RMSE_arima, MAE_arima),
  accuracy_table
) %>%
  arrange(country, period)

write_csv(full_comparison, "full_comparison_table.csv")

# Regional baseline
regional_baseline <- baseline_results %>%
  left_join(df %>% select(country, region) %>% distinct(), by = "country") %>%
  group_by(region) %>%
  summarise(
    RMSE_snaive = sqrt(mean((actual - snaive_fc)^2, na.rm = TRUE)),
    MAE_snaive  = mean(abs(actual - snaive_fc), na.rm = TRUE),
    RMSE_arima  = sqrt(mean((actual - arima_fc)^2, na.rm = TRUE)),
    MAE_arima   = mean(abs(actual - arima_fc), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(period = "BASELINE")

full_regional <- bind_rows(regional_baseline, regional_accuracy) %>%
  arrange(region, period)

print(full_regional)
write_csv(full_regional, "full_regional_comparison.csv")
cat("All files saved!\n")

library(ggplot2)
ggplot(df, aes(x = date, y = quantity_tons)) +
  geom_line() +
  facet_wrap(~country, scales = "free_y") +
  theme_minimal()

fit <- auto.arima(ts(df %>% filter(country == "Germany") %>% pull(quantity_tons), 
                     start = c(2015,1), frequency = 12))
summary(fit)



# ============================================================
# ARIMA ORDERS TABLE - Evidence of seasonality & autocorrelation
# ============================================================

# Function to extract ARIMA orders for each country
get_arima_orders <- function(country_data, country_name) {
  
  # Train on baseline period only (2015-2019)
  train <- country_data %>% filter(date <= baseline_end)
  ts_train <- ts(train$quantity_tons, start = c(2015, 1), frequency = 12)
  
  # Fit auto.arima
  fit <- auto.arima(ts_train, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
  
  # Extract the orders
  ord <- arimaorder(fit)
  
  # Build readable specification
  # Non-seasonal: p, d, q  |  Seasonal: P, D, Q
  if (length(ord) == 7) {
    # Has seasonal component
    spec <- sprintf("ARIMA(%d,%d,%d)(%d,%d,%d)[%d]",
                    ord["p"], ord["d"], ord["q"],
                    ord["P"], ord["D"], ord["Q"], ord["Frequency"])
    has_seasonal <- (ord["P"] + ord["D"] + ord["Q"]) > 0
    has_ar <- ord["p"] > 0
  } else {
    # Non-seasonal only
    spec <- sprintf("ARIMA(%d,%d,%d)", ord["p"], ord["d"], ord["q"])
    has_seasonal <- FALSE
    has_ar <- ord["p"] > 0
  }
  
  tibble(
    country = country_name,
    arima_specification = spec,
    seasonal_terms = ifelse(has_seasonal, "Yes", "No"),
    ar_terms = ifelse(has_ar, "Yes", "No")
  )
}

# Run for all countries
arima_orders_table <- map2_dfr(
  split(df, df$country),
  country_names,
  ~ get_arima_orders(.x, .y)
)

print(arima_orders_table)

# Save it
write_csv(arima_orders_table, "arima_orders_table.csv")
cat("ARIMA orders table saved!\n")

library(ggplot2)

# Create a cleaner plot with 2 countries per row

ggplot(df, aes(x = date, y = quantity_tons)) +
  geom_line(color = "steelblue", linewidth = 0.4) +
  facet_wrap(~country, scales = "free_y", ncol = 2) +
  scale_y_continuous(
    labels = scales::label_number(scale = 1e-6, suffix = "M"),
    n.breaks = 3  # ADD THIS - only 3 tick marks per panel
  ) +
  labs(x = "Year", 
       y = "Export quantity (millions of metric tons)") +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold", size = 11),
    panel.spacing = unit(1, "lines"),
    axis.text = element_text(size = 8),
    axis.text.y = element_text(size = 8)
  )

ggsave("time_series_plot_v3.png", 
       width = 10, height = 14, dpi = 300, bg = "white")

library(ggplot2)
library(dplyr)

# Prepare regional data in long format for plotting
regional_plot_data <- full_regional %>%
  select(region, period, RMSE_arima) %>%
  mutate(period = factor(period, levels = c("BASELINE", "COVID", "WAR")))

# Bar chart comparing regions across periods
ggplot(regional_plot_data, aes(x = period, y = RMSE_arima, fill = region)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_y_continuous(labels = scales::label_number(scale = 1e-6, suffix = "M")) +
  scale_fill_manual(values = c("East" = "#E69F00", "West" = "#0072B2")) +
  labs(x = "Period", 
       y = "RMSE (millions of metric tons)",
       fill = "Region",
       title = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

ggsave("regional_comparison.png", width = 8, height = 5, dpi = 300, bg = "white")

library(tidyr)

# Prepare data comparing both models
model_compare <- full_regional %>%
  select(region, period, RMSE_snaive, RMSE_arima) %>%
  pivot_longer(cols = c(RMSE_snaive, RMSE_arima),
               names_to = "model", values_to = "RMSE") %>%
  mutate(
    model = ifelse(model == "RMSE_snaive", "Seasonal Naive", "ARIMA"),
    period = factor(period, levels = c("BASELINE", "COVID", "WAR"))
  )

# Faceted bar chart
ggplot(model_compare, aes(x = period, y = RMSE, fill = model)) +
  geom_col(position = "dodge", width = 0.7) +
  facet_wrap(~region, scales = "free_y") +
  scale_y_continuous(labels = scales::label_number(scale = 1e-6, suffix = "M")) +
  scale_fill_manual(values = c("Seasonal Naive" = "#999999", "ARIMA" = "#0072B2")) +
  labs(x = "Period", 
       y = "RMSE (millions of metric tons)",
       fill = "Model") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

ggsave("model_comparison.png", width = 10, height = 5, dpi = 300, bg = "white")



library(forecast)

# Diebold-Mariano test: ARIMA vs Seasonal Naive
# Compare forecast errors across all out-of-sample observations

# Combine all shock-period forecasts
dm_data <- all_results %>%
  mutate(
    error_arima = actual - arima_fc,
    error_snaive = actual - snaive_fc
  ) %>%
  filter(!is.na(error_arima) & !is.na(error_snaive))

# Run the DM test
dm_result <- dm.test(
  dm_data$error_arima,
  dm_data$error_snaive,
  alternative = "less",   # tests if ARIMA errors are smaller
  h = 1,
  power = 2
)

print(dm_result)