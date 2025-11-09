# =====================================================================
# 10_causal_forest.R
# Causal Forest for World Happiness Data
# Estimates treatment effects for multiple happiness drivers
# =====================================================================
install.packages("grf")

library(tidyverse)
library(grf)
library(readr)
library(dplyr)

# ---------------------------
# Load Data
# ---------------------------
hdata <- read_csv("data/processed/happiness_filled.csv")

# Keep only necessary columns
hdata <- hdata %>%
  dplyr::select(country, happiness, gdp, social, health, freedom, generosity, corruption)

# Drop any remaining NAs (should be none)
hdata <- na.omit(hdata)

# ------------------------------------------------------------
# Step 2: Create Binary Treatment Variable
# ------------------------------------------------------------
# Treatment: 1 = high freedom (above median), 0 = low freedom

hdata <- hdata %>%
  mutate(treat_freedom = ifelse(freedom > median(freedom, na.rm = TRUE), 1, 0))

# ------------------------------------------------------------
# Step 3: Define Variables for Causal Forest
# ------------------------------------------------------------

Y <- hdata$happiness                 # Outcome
W <- hdata$treat_freedom             # Treatment indicator (binary)

X <- hdata %>%
  dplyr::select(gdp, social, health, generosity, corruption) %>%
  as.matrix()
# ------------------------------------------------------------
# Step 4: Train Causal Forest
# ------------------------------------------------------------

set.seed(123)

cf <- causal_forest(
  X = X,
  Y = Y,
  W = W,
  tune.parameters = "all"
)

# ------------------------------------------------------------
# Step 5: Estimate Average Treatment Effect (ATE)
# ------------------------------------------------------------

ate <- average_treatment_effect(cf)
print("Average Treatment Effect of Freedom on Happiness:")
print(ate)

# ------------------------------------------------------------
# Step 6: Individual Treatment Effects (ITEs)
# ------------------------------------------------------------

ite <- predict(cf)$predictions
hdata <- hdata %>%
  mutate(tau = ite)

country_effects <- hdata %>%
  group_by(country) %>%
  summarise(
    avg_tau = mean(tau, na.rm = TRUE),
    mean_freedom = mean(freedom, na.rm = TRUE)
  ) %>%
  arrange(desc(avg_tau))


# Show countries with largest positive causal effect
top_countries <- country_effects %>% head(10)
print("Top Countries: Biggest Positive Effect of Freedom on Happiness")
print(top_countries)


# Show countries with smallest causal effect
bottom_countries <- country_effects %>% tail(10)
print("Bottom Countries: Smallest Effect of Freedom on Happiness")
print(bottom_countries)

library(ggplot2)

country_effects %>%
  ggplot(aes(x = reorder(country, avg_tau), y = avg_tau)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Causal Effect of Freedom on Happiness by Country",
    x = "Country",
    y = "Average Causal Effect (Tau)"
  )


# ------------------------------------------------------------
# Step 7: Save Outputs
# ------------------------------------------------------------

saveRDS(cf, "artifacts/causal_forest_model.rds")
write_csv(hdata, "artifacts/causal_forest_effects.csv")

