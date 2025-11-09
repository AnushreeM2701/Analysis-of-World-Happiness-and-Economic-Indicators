# ==========================================
# 13_causal_impact.R
# CausalImpact: COVID effect on Happiness
# ==========================================
install.packages("CausalImpact")
install.packages("zoo")

library(tidyverse)
library(CausalImpact)
library(zoo)

h <- read_csv("data/processed/happiness_filled.csv")

global <- h %>%
  group_by(year) %>%
  summarise(happiness = mean(happiness))

# Convert to zoo format with yearly index
impact_data <- zoo(global$happiness, order.by = global$year)

# Define pre and post COVID periods
pre_period  <- c(2015, 2019)
post_period <- c(2020, 2021)

# Run CausalImpact
ci <- CausalImpact(impact_data, pre_period, post_period)

print(ci)
plot(ci)

