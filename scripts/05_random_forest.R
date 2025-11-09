# ============================================================
# 05_random_forest.R
# Random Forest Model for World Happiness Prediction
# ============================================================
install.packages("ranger")

library(tidymodels)
library(ranger)
library(tidyverse)
library(yardstick)

# ------------------------------------------------------------
# Load Data, Recipe & Folds
# ------------------------------------------------------------
split <- readRDS("artifacts/split.rds")
train <- training(split)
test  <- testing(split)

rec <- readRDS("artifacts/rec_modeling.rds")
folds <- readRDS("artifacts/folds.rds")

# ------------------------------------------------------------
# Random Forest Model Specification
# ------------------------------------------------------------
rf_model <- rand_forest(
  mtry = tune(),          # number of predictors to sample
  trees = 1000,           # number of trees
  min_n = tune()          # minimum samples per node
) %>%
  set_engine("ranger", importance = "impurity") %>%
  set_mode("regression")

rf_wf <- workflow() %>%
  add_model(rf_model) %>%
  add_recipe(rec)

# ------------------------------------------------------------
# Hyperparameter Grid
# ------------------------------------------------------------
rf_grid <- grid_random(
  mtry(range = c(2, 7)),
  min_n(range = c(2, 20)),
  size = 20
)

# ------------------------------------------------------------
# Cross Validation with Grid Search
# ------------------------------------------------------------
library(yardstick)

rf_rs <- tune_grid(
  rf_wf,
  resamples = folds,
  grid = rf_grid,
  metrics = metric_set(yardstick::rmse, yardstick::rsq, yardstick::mae)
)

# ------------------------------------------------------------
# Best Model Selection
# ------------------------------------------------------------
best_rf <- select_best(rf_rs, metric = "rmse")

cat("Best Random Forest Hyperparameters:\n")
print(best_rf)

# ------------------------------------------------------------
# Finalize & Fit
# ------------------------------------------------------------
final_rf <- finalize_workflow(rf_wf, best_rf) %>%
  fit(data = train)

# ------------------------------------------------------------
# Evaluate on Test Set
# ------------------------------------------------------------
library(dplyr)

rf_preds <- predict(final_rf, test) %>%
  bind_cols(test %>% dplyr::select(happiness))

rf_metrics <- rf_preds %>%
  metrics(truth = happiness, estimate = .pred)

cat("\nRandom Forest Test Metrics:\n")
print(rf_metrics)

# ------------------------------------------------------------
# Save artifacts
# ------------------------------------------------------------
saveRDS(final_rf, "artifacts/model_rf.rds")
saveRDS(rf_metrics, "artifacts/rf_metrics.rds")
saveRDS(collect_metrics(rf_rs), "artifacts/rf_cv_metrics.rds")

# Save feature importance
rf_fit <- extract_fit_parsnip(final_rf)$fit
vip <- ranger::importance(rf_fit)
saveRDS(vip, "artifacts/rf_feature_importance.rds")


vip_df <- tibble(
  feature = names(vip),
  importance = vip
)

vip_df %>%
  arrange(desc(importance)) %>%
  ggplot(aes(x = reorder(feature, importance), y = importance)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Random Forest Feature Importance",
    x = "Feature",
    y = "Importance"
  ) +
  theme_minimal()


