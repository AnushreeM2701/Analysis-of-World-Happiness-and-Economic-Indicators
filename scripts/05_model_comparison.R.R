# ============================================================
# 07_model_comparison.R
# Summarize all model metrics in one table
# ============================================================

library(tidyverse)

# Load stored metrics
lm_metrics    <- read_csv("artifacts/lm_cv_metrics.csv") %>% filter(.metric %in% c("rmse", "rsq", "mae"))
ridge_metrics <- readRDS("artifacts/ridge_metrics.rds")
lasso_metrics <- readRDS("artifacts/lasso_metrics.rds")
rf_metrics    <- readRDS("artifacts/rf_metrics.rds")
xgb_metrics   <- readRDS("artifacts/xgb_metrics.rds")

# Convert RDS metrics to dataframe
ridge_df <- ridge_metrics %>% mutate(model = "Ridge")
lasso_df <- lasso_metrics %>% mutate(model = "Lasso")
rf_df    <- rf_metrics %>% mutate(model = "Random Forest")
xgb_df   <- xgb_metrics %>% mutate(model = "XGBoost")

# Process LM metrics (rename model column)
lm_df <- lm_metrics %>%
  mutate(model = "Linear Regression") %>%
  select(model, .metric, mean = mean, std_err = std_err) %>%
  rename(.estimate = mean) %>%
  select(model, .metric, .estimate)

# Combine all
comparison <- bind_rows(
  lm_df %>% select(model, .metric, .estimate),
  ridge_df %>% select(model, .metric, .estimate),
  lasso_df %>% select(model, .metric, .estimate),
  rf_df %>% select(model, .metric, .estimate),
  xgb_df %>% select(model, .metric, .estimate)
) %>%
  pivot_wider(
    names_from = .metric,
    values_from = .estimate
  ) %>%
  arrange(desc(rsq))

# Print result
print(comparison)

# Save table
write_csv(comparison, "artifacts/model_comparison_table.csv")

cat("\n✅ Model comparison table generated & saved to artifacts/\n")
