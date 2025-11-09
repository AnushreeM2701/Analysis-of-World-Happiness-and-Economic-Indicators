# ==========================================
# 12_iv_analysis.R
# Instrumental Variable (IV) – 2SLS
# ==========================================
install.packages("AER")

library(tidyverse)
library(AER)  # For IV regression

hdata <- read_csv("data/processed/happiness_filled.csv")

# IV model:
# freedom → happiness (endogenous)
# instrument = region dummies (proxy instrument)

hdata <- hdata %>% mutate(region = as.factor(region))

iv_model <- ivreg(
  happiness ~ freedom + gdp + social + health + generosity + corruption |
    region + gdp + social + health + generosity + corruption,
  data = hdata
)

summary(iv_model)

