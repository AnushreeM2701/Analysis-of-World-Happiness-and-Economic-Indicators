install.packages("lubridate")
install.packages("tsibble")
install.packages("fable")
install.packages("feasts")
install.packages("prophet")
install.packages("readr")
install.packages("forecast")
install.packages("broom")

# --- Load Required Packages ---
library(readr)
library(dplyr)
library(tsibble)
library(fable)
library(feasts)
library(lubridate)
library(ggplot2)
library(purrr)
library(broom)

# --- Load processed data ---
data <- read_csv("data/processed/happiness_filled.csv")

# --- Select useful cols & ensure year numeric ---
ts_data <- data %>%
  select(country, year, happiness) %>%
  mutate(year = as.integer(year))

# --- Convert to tsibble ---
# Remove duplicates: average happiness if duplicated country-year
ts_data <- ts_data %>%
  group_by(country, year) %>%
  summarise(happiness = mean(happiness, na.rm = TRUE), .groups = "drop")

ts_data <- ts_data %>%
  as_tsibble(key = country, index = year)

# --- Fit ARIMA model for each country ---
arima_models <- ts_data %>%
  model(arima = ARIMA(happiness ~ year))

# --- Forecast next 5 years ---
future_forecast <- arima_models %>%
  forecast(h = 5)

write_csv(future_forecast, "artifacts/happiness_forecast.csv")

# ===================================================================
# Extract Trend Slopes (Rate of change of happiness over time)
# ===================================================================

# safe slope extraction
safe_slope <- function(model) {
  coef <- tryCatch(coef(model), error = function(e) return(NULL))
  if (!is.null(coef) && "year" %in% names(coef)) {
    return(as.numeric(coef["year"]))
  } else {
    return(NA_real_)
  }
}

# Fit linear trend model for each country
trend_data <- ts_data %>%
  group_by(country) %>%
  do(model = lm(happiness ~ year, data = .)) %>%
  mutate(
    trend_slope = coef(model)[["year"]]
  ) %>%
  select(country, trend_slope) %>%
  ungroup()

write_csv(trend_data, "artifacts/happiness_trend_slopes.csv")

# ===================================================================
# Identify Top / Bottom Trending Countries
# ===================================================================

# Top 10 increasing countries
top_countries <- trend_data %>%
  arrange(desc(trend_slope)) %>%
  slice(1:10)

# Top 10 declining countries
worst_countries <- trend_data %>%
  arrange(trend_slope) %>%
  slice(1:10)

print("Top 10 Countries — Increasing Happiness Trend")
print(top_countries)

print("Top 10 Countries — Declining Happiness Trend")
print(worst_countries)
# ===================================================================
# Plot Global Trend Distribution
# ===================================================================

ggplot(trend_data, aes(trend_slope)) +
  geom_histogram(bins = 40, fill = "#2C7BB6", color = "white", alpha = 0.8) +
  theme_minimal() +
  labs(
    title = "Distribution of Happiness Trends Across Countries",
    x = "Annual Change in Happiness Score",
    y = "Number of Countries"
  )

ggsave("artifacts/happiness_trend_distribution.png")

# ===================================================================
# Plot Forecast example: Finland (Change to any country)
# ===================================================================

countries_to_plot <- c("Finland", "Benin", "Venezuela")

for (c in countries_to_plot) {
  country_fc <- future_forecast %>% filter(country == c)
  
  p <- autoplot(country_fc) +
    labs(title = paste("Happiness Forecast for", c),
         x = "Year", y = "Happiness Score") +
    theme_minimal()
  
  ggsave(paste0("artifacts/forecast_", c, ".png"), plot = p, width = 7, height = 5)
}




