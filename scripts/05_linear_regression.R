# Baseline Linear Regression ----
library(tidymodels)
library(readr)
library(dplyr)

rec   <- readRDS("artifacts/rec_modeling.rds")
folds <- readRDS("artifacts/folds.rds")
split <- readRDS("artifacts/split.rds")
train <- training(split)
test  <- testing(split)

# Model spec
lm_spec <- linear_reg() %>% set_engine("lm")

# Workflow = recipe + model
lm_wf <- workflow() %>%
  add_model(lm_spec) %>%
  add_recipe(rec)

# Cross-validated performance
set.seed(123)
lm_rs <- fit_resamples(
  lm_wf,
  resamples = folds,
  control = control_resamples(save_pred = TRUE),
  metrics = metric_set(rmse, rsq, mae)
)

# Aggregate metrics
lm_metrics <- collect_metrics(lm_rs)
print(lm_metrics)

# Fit on full training and evaluate on test
lm_fit <- fit(lm_wf, data = train)
lm_test_preds <- predict(lm_fit, new_data = test) %>%
  bind_cols(test %>% select(happiness))
lm_test_metrics <- yardstick::metrics(lm_test_preds, truth = happiness, estimate = .pred)
print(lm_test_metrics)

# Save artifacts
saveRDS(lm_fit, "artifacts/lm_fit.rds")
write_csv(lm_metrics, "artifacts/lm_cv_metrics.csv")
write_csv(lm_test_preds, "artifacts/lm_test_predictions.csv")

cat("\n✅ Baseline Linear Regression complete. Metrics saved in /artifacts\n")
