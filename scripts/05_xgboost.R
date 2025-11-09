# ============================================================
# 06_xgboost.R
# XGBoost Regression for World Happiness Prediction
# ============================================================
install.packages("xgboost")

library(tidymodels)
library(xgboost)
library(tidyverse)

# ------------------------------------------------------------
# Load data & preprocessing objects
# ------------------------------------------------------------
split <- readRDS("artifacts/split.rds")
train <- training(split)
test  <- testing(split)

rec <- readRDS("artifacts/rec_modeling.rds")
folds <- readRDS("artifacts/folds.rds")

# ------------------------------------------------------------
# XGBoost Model Spec
# ------------------------------------------------------------
xgb_model <- boost_tree(
  trees = tune(),
  tree_depth = tune(),
  learn_rate = tune(),
  loss_reduction = tune(), # gamma
  sample_size = tune(),
  mtry = tune(),
  min_n = tune()
) %>%
  set_engine("xgboost") %>%
  set_mode("regression")

xgb_wf <- workflow() %>%
  add_model(xgb_model) %>%
  add_recipe(rec)

# ------------------------------------------------------------
# Hyperparameter Grid (efficient randomized search)
# ------------------------------------------------------------
xgb_grid <- grid_latin_hypercube(
  trees(),
  tree_depth(),
  learn_rate(),
  loss_reduction(),
  sample_size = sample_prop(),
  mtry(range = c(1, 6)),
  min_n(),
  size = 30
)

# ------------------------------------------------------------
# Cross-validation tuning
# ------------------------------------------------------------
library(yardstick)
xgb_rs <- tune_grid(
  xgb_wf,
  resamples = folds,
  grid = xgb_grid,
  metrics = metric_set(yardstick::rmse, yardstick::rsq, yardstick::mae)
)

# Show top results
show_best(xgb_rs, metric = "rmse")

# Select best model
best_xgb <- select_best(xgb_rs, metric = "rmse")
best_xgb

# ------------------------------------------------------------
# Fit final model on full training data
# ------------------------------------------------------------
final_xgb <- finalize_workflow(xgb_wf, best_xgb) %>%
  fit(data = train)

# ------------------------------------------------------------
# Predict & evaluate on test data
# ------------------------------------------------------------
library(dplyr)
xgb_preds <- predict(final_xgb, test) %>%
  bind_cols(test %>% dplyr::select(happiness))

xgb_metrics <- xgb_preds %>%
  metrics(truth = happiness, estimate = .pred)

print(xgb_metrics)

# ------------------------------------------------------------
# Save artifacts
# ------------------------------------------------------------
saveRDS(final_xgb, "artifacts/model_xgb.rds")
saveRDS(xgb_metrics, "artifacts/xgb_metrics.rds")
saveRDS(collect_metrics(xgb_rs), "artifacts/xgb_cv_metrics.rds")

cat("\n✅ XGBoost training complete!")
cat("\n✅ Model + metrics saved to artifacts/ \n")

