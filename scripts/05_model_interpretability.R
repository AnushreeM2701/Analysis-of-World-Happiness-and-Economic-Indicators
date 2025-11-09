install.packages("vip")
install.packages("iml")
install.packages("DALEX")
install.packages("xgboost")

library(xgboost)
library(tidyverse)
library(tidymodels)
library(vip)            # variable importance
library(iml)            # SHAP values
library(DALEX)         # Explainable AI framework

# ---- 1) Load artifacts you already created ----
rf_fit   <- readRDS("artifacts/model_rf.rds")     # finalized workflow fit (random forest)
xgb_fit  <- readRDS("artifacts/model_xgb.rds")    # finalized workflow fit (xgboost)
rec      <- readRDS("artifacts/rec_modeling.rds") # recipe used in modeling
split    <- readRDS("artifacts/split.rds")        # rsample split for train/test

train <- training(split)
test  <- testing(split)

# ---- 2) Prepare data exactly as the models saw it ----
# Bake on training data; drop outcome for model-agnostic explainers
# (Your recipe has the formula happiness ~ gdp + social + health + freedom + generosity + corruption)
baked_train <- rec %>% prep() %>% bake(new_data = train)

# keep only predictors for explainer input
x_train <- baked_train %>% select(-happiness)
y_train <- baked_train$happiness

# (Sanity) Expect these columns:
# names(x_train)  # gdp, social, health, freedom, generosity, corruption

# ---- 3) Extract underlying engines from workflows ----
rf_engine  <- extract_fit_parsnip(rf_fit)$fit       # ranger::ranger object
xgb_engine <- extract_fit_parsnip(xgb_fit)$fit      # xgboost::xgb.Booster

# ============================================================
# A) VARIABLE IMPORTANCE
# ============================================================

# ---- A1) Random Forest VI (requires importance= set at training) ----
# If RF was trained with set_engine("ranger", importance = "impurity"/"permutation"),
# the following will work; otherwise we fall back to permutation VI via iml.

rf_vi <- tryCatch({
  tibble(
    feature    = names(ranger::importance(rf_engine)),
    importance = as.numeric(ranger::importance(rf_engine))
  ) %>% arrange(desc(importance))
}, error = function(e) NULL)

if (is.null(rf_vi)) {
  message("RF importance not stored by ranger; computing permutation VI via iml...")
  rf_pred_fun <- function(model, newdata) {
    predict(model, data = newdata)$predictions
  }
  predictor_rf <- iml::Predictor$new(
    model = rf_engine,
    data  = x_train,
    y     = y_train,
    predict.function = rf_pred_fun
  )
  imp_rf <- iml::FeatureImp$new(predictor_rf, loss = "mae")
  rf_vi <- as_tibble(imp_rf$results) %>%
    rename(feature = feature, importance = importance) %>%
    arrange(desc(importance))
}

# Save + plot RF VI
write_csv(rf_vi, "artifacts/rf_variable_importance.csv")

p_rf_vi <- rf_vi %>%
  ggplot(aes(x = reorder(feature, importance), y = importance)) +
  geom_col() +
  coord_flip() +
  labs(title = "Random Forest — Variable Importance",
       x = "Feature", y = "Importance") +
  theme_minimal(base_size = 12)
ggsave("artifacts/rf_variable_importance.png", p_rf_vi, width = 7, height = 5, dpi = 300)

# ---- A2) XGBoost VI ----
# vip::vi() works directly with an xgb.Booster
# XGBoost variable importance (handles different column names)
xgb_vi_raw <- vip::vi(xgb_engine)

# Inspect names to detect correct format
print(colnames(xgb_vi_raw))

xgb_vi <- vip::vi(xgb_engine) %>%
  as_tibble() %>%
  rename(
    feature = Variable,
    importance = Importance
  ) %>%
  arrange(desc(importance))

print(xgb_vi)


write_csv(xgb_vi, "artifacts/xgb_variable_importance.csv")

p_xgb_vi <- xgb_vi %>%
  ggplot(aes(x = reorder(feature, importance), y = importance)) +
  geom_col() +
  coord_flip() +
  labs(title = "XGBoost — Variable Importance (Gain)",
       x = "Feature", y = "Importance (Gain)") +
  theme_minimal(base_size = 12)
ggsave("artifacts/xgb_variable_importance.png", p_xgb_vi, width = 7, height = 5, dpi = 300)

# ============================================================
# B) SHAP VALUES (TreeSHAP via iml; fast subset for speed)
# ============================================================

# To keep SHAP fast & stable, use a random subset (e.g., 200 rows)
set.seed(123)
idx <- sample.int(nrow(x_train), size = min(200, nrow(x_train)))
x_sub  <- x_train[idx, , drop = FALSE]
y_sub  <- y_train[idx]

# ---- B1) SHAP for Random Forest ----
rf_pred_fun <- function(model, newdata) {
  # ranger predict returns list with $predictions
  predict(model, data = newdata)$predictions
}

predictor_rf <- iml::Predictor$new(
  model = rf_engine,
  data  = x_train,
  y     = y_train,
  predict.function = rf_pred_fun
)

# Global permutation importance (SHAP-like ranking)
imp_rf <- iml::FeatureImp$new(predictor_rf, loss = "mae")
png("artifacts/rf_shap_importance.png", width = 900, height = 600, res = 150)
plot(imp_rf) + ggtitle("Random Forest — SHAP (Permutation) Importance")
dev.off()

# Shapley values for a subset (can be slow; subset already applied)
shap_rf <- iml::Shapley$new(predictor_rf, x = x_sub)
png("artifacts/rf_shap_summary.png", width = 900, height = 600, res = 150)
plot(shap_rf) + ggtitle("Random Forest — SHAP Summary (subset)")
dev.off()

# Optional: dependence plots for key features (top 3 by RF VI)
top3_rf <- rf_vi$feature[1:min(3, nrow(rf_vi))]
for (feat in top3_rf) {
  p <- iml::FeatureEffect$new(predictor_rf, feature = feat, method = "pdp+ice")
  png(sprintf("artifacts/rf_shap_dependence_%s.png", feat), width = 900, height = 600, res = 150)
  print(plot(p) + ggtitle(sprintf("RF — PDP + ICE: %s", feat)))
  dev.off()
}

# ---- B2) SHAP for XGBoost ----
# iml needs a predict function that accepts a data.frame and returns numeric vector
xgb_pred_fun <- function(model, newdata) {
  # xgboost needs matrix input
  predict(model, as.matrix(newdata))
}

predictor_xgb <- iml::Predictor$new(
  model = xgb_engine,
  data  = x_train,
  y     = y_train,
  predict.function = xgb_pred_fun
)

imp_xgb <- iml::FeatureImp$new(predictor_xgb, loss = "mae")
png("artifacts/xgb_shap_importance.png", width = 900, height = 600, res = 150)
plot(imp_xgb) + ggtitle("XGBoost — SHAP (Permutation) Importance")
dev.off()

shap_xgb <- iml::Shapley$new(predictor_xgb, x = x_sub)
png("artifacts/xgb_shap_summary.png", width = 900, height = 600, res = 150)
plot(shap_xgb) + ggtitle("XGBoost — SHAP Summary (subset)")
dev.off()

# Dependence plots for key features (top 3 by XGB VI)
top3_xgb <- xgb_vi$feature[1:min(3, nrow(xgb_vi))]
for (feat in top3_xgb) {
  p <- iml::FeatureEffect$new(predictor_xgb, feature = feat, method = "pdp+ice")
  png(sprintf("artifacts/xgb_shap_dependence_%s.png", feat), width = 900, height = 600, res = 150)
  print(plot(p) + ggtitle(sprintf("XGB — PDP + ICE: %s", feat)))
  dev.off()
}

