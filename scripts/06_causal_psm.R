# =============================================================
# 09_causal_psm.R
# Propensity Score Matching – Effect of Freedom on Happiness
# =============================================================
install.packages("MatchIt")

library(tidyverse)
library(MatchIt)

# Load processed data (unscaled)
hdata <- read_csv("data/processed/happiness_filled.csv")

# Treatment: high vs low freedom
hdata <- hdata %>%
  mutate(treat_freedom = ifelse(freedom > median(freedom, na.rm = TRUE), 1, 0))

# PSM model
m1 <- matchit(
  treat_freedom ~ gdp + social + health + generosity + corruption,
  data = hdata,
  method = "nearest",
  distance = "logit"
)

# Balance summary
psm_summary <- summary(m1)
capture.output(psm_summary, file = "artifacts/psm_summary.txt")

# Extract matched data
matched <- match.data(m1)
write_csv(matched, "artifacts/psm_matched_data.csv")

# Estimate effect
t_test <- t.test(happiness ~ treat_freedom, data = matched)
capture.output(t_test, file = "artifacts/psm_ttest.txt")


print(psm_summary)
print(t_test)
