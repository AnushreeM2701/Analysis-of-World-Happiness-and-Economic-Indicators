# ==========================================================
# 11_dml_ate.R
# Double Machine Learning (PLR) ATE for World Happiness
# One treatment at a time (continuous), controls = other drivers
# Output: artifacts/dml_ate_summary.csv
# ==========================================================

# ---- Install (first run only) ----
install.packages(c("DoubleML", "mlr3", "mlr3learners", "ranger", "xgboost", "readr", "dplyr"))

library(DoubleML)
library(mlr3)
library(mlr3learners)
library(ranger)
library(xgboost)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)

set.seed(123)

# ---------------------------
# Load processed data
# ---------------------------
df <- read_csv("data/processed/happiness_filled.csv", show_col_types = FALSE) %>%
  dplyr::select(country, happiness, gdp, social, health, freedom, generosity, corruption) %>%
  drop_na()

# All candidate treatments (continuous)
treatments <- c("freedom", "gdp", "social", "health", "generosity", "corruption")

# Helper: build DML PLR and return coef + se
fit_dml_plr <- function(data, y_col, d_col, x_cols,
                        learner_g = lrn("regr.ranger",
                                        num.trees = 1000,
                                        mtry.ratio = 0.5,
                                        min.node.size = 5,
                                        respect.unordered.factors = "order"),
                        learner_m = lrn("regr.ranger",
                                        num.trees = 1000,
                                        mtry.ratio = 0.5,
                                        min.node.size = 5,
                                        respect.unordered.factors = "order"),
                        n_folds = 5) {
  
  # DoubleMLData expects a pure data.frame
  dml_data <- DoubleMLData$new(
    data = as.data.frame(data),
    y_col = y_col,
    d_cols = d_col,
    x_cols = x_cols
  )
  
  # Partially Linear Regression (continuous treatment)
  obj <- DoubleMLPLR$new(
    data = dml_data,
    ml_g = learner_g$clone(),
    ml_m = learner_m$clone(),
    n_folds = n_folds,
    score = "partialling out"  # Neyman-orthogonal score
  )
  
  obj$fit()
  list(coef = unname(obj$coef), se = unname(obj$se))
}

results <- list()

# Option: also compute effects per 1-SD increase of treatment (easier to interpret)
standardize_treatment <- TRUE

for (treat in treatments) {
  message("Running DML for treatment = ", treat)
  
  covars <- setdiff(treatments, treat)
  
  df_run <- df %>% dplyr::select(happiness, all_of(treat), all_of(covars))
  
  # Optional: standardize treatment so ATE is "per 1 SD increase in treat"
  if (standardize_treatment) {
    sd_t <- sd(df_run[[treat]], na.rm = TRUE)
    if (sd_t > 0) df_run[[treat]] <- as.numeric(scale(df_run[[treat]]))
  }
  
  # Scale covariates lightly to help tree learners (not required, but stabilizes)
  df_run[, covars] <- lapply(df_run[, covars, drop = FALSE], function(x) as.numeric(scale(x)))
  
  # Fit DML-PLR
  fit <- fit_dml_plr(
    data = df_run,
    y_col = "happiness",
    d_col = treat,
    x_cols = covars
  )
  
  results[[treat]] <- tibble(
    variable = treat,
    ate = fit$coef,
    std_error = fit$se,
    ci_lower = ate - 1.96 * std_error,
    ci_upper = ate + 1.96 * std_error,
    scale = if (standardize_treatment) "per 1 SD" else "per 1 unit"
  )
}

dml_table <- bind_rows(results) %>%
  arrange(desc(ate))

# Save + print
dir.create("artifacts", showWarnings = FALSE, recursive = TRUE)
write_csv(dml_table, "artifacts/dml_ate_summary.csv")
print(dml_table)

cat("\n✅ Double Machine Learning complete.")
cat("\n📄 Saved: artifacts/dml_ate_summary.csv\n")

library(ggplot2)

dml_plot <- dml_table %>%
  mutate(
    variable = str_to_title(variable),  # Pretty variable names
    variable = fct_reorder(variable, ate)  # Sort by effect size
  )

ggplot(dml_plot, aes(x = variable, y = ate)) +
  geom_point(size = 4, color = "#0073C2") +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, color = "#0073C2") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(
    title = "Causal Effect of Key Factors on Happiness (DML)",
    subtitle = "Effects expressed per 1 standard deviation increase",
    x = "Variable",
    y = "Estimated Causal Effect on Happiness"
  ) +
  theme_minimal(base_size = 13)

