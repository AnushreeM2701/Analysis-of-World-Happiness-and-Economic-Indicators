install.packages("glmnet")

library(tidymodels)
library(glmnet)
library(tidyverse)


# Load processed data & recipe from previous steps
split <- readRDS("artifacts/split.rds")
train <- training(split)
test  <- testing(split)

# Load preprocessing recipe
rec <- readRDS("artifacts/rec_modeling.rds")

# Load CV folds
folds <- readRDS("artifacts/folds.rds")

# Ridge Model (alpha = 0)

ridge_model <- linear_reg(
  mode = "regression",
  penalty = tune(),
  mixture = 0   # alpha = 0 → Ridge
) %>%
  set_engine("glmnet")

ridge_wf <- workflow() %>%
  add_model(ridge_model) %>%
  add_recipe(rec)

lambda_grid <- grid_regular(
  penalty(range = c(-4, 0)), # lambda = 10^-4 to 10^0
  levels = 30
)

ridge_rs <- tune_grid(
  ridge_wf,
  resamples = folds,
  grid = lambda_grid,
  metrics = metric_set(rmse, rsq, mae)
)

# Lasso Model (alpha = 1)

lasso_model <- linear_reg(
  mode = "regression",
  penalty = tune(),
  mixture = 1 # alpha = 1 → Lasso
) %>%
  set_engine("glmnet")

lasso_wf <- workflow() %>%
  add_model(lasso_model) %>%
  add_recipe(rec)

lasso_rs <- tune_grid(
  lasso_wf,
  resamples = folds,
  grid = lambda_grid,
  metrics = metric_set(rmse, rsq, mae)
)

# Compare and extract best models
best_ridge <- select_best(ridge_rs, metric = "rmse")
best_lasso <- select_best(lasso_rs, metric = "rmse")

# Print best metrics
print("Best Ridge Results:")
show_best(ridge_rs, metric = "rmse")

print("Best Lasso Results:")
show_best(lasso_rs, metric = "rmse")

# Finalize and fit on full training data
final_ridge <- finalize_workflow(ridge_wf, best_ridge) %>% fit(data = train)
final_lasso <- finalize_workflow(lasso_wf, best_lasso) %>% fit(data = train)


# Evaluate on Test Set
ridge_preds <- predict(final_ridge, test) %>%
  bind_cols(test %>% select(happiness))

lasso_preds <- predict(final_lasso, test) %>%
  bind_cols(test %>% select(happiness))

ridge_metrics <- ridge_preds %>% metrics(truth = happiness, estimate = .pred)
lasso_metrics <- lasso_preds %>% metrics(truth = happiness, estimate = .pred)

print("Ridge Test Metrics:")
print(ridge_metrics)

print("Lasso Test Metrics:")
print(lasso_metrics)

# Save Model Artifacts
saveRDS(final_ridge, "artifacts/model_ridge.rds")
saveRDS(final_lasso, "artifacts/model_lasso.rds")

saveRDS(ridge_metrics, "artifacts/ridge_metrics.rds")
saveRDS(lasso_metrics, "artifacts/lasso_metrics.rds")

saveRDS(collect_metrics(ridge_rs), "artifacts/ridge_cv_metrics.rds")
saveRDS(collect_metrics(lasso_rs), "artifacts/lasso_cv_metrics.rds")

