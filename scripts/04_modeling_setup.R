install.packages("tidymodels")

library(tidymodels)
library(readr)
library(dplyr)

set.seed(123)

# Load data
data <- read_csv("data/processed/happiness_filled.csv",
                 show_col_types = FALSE) %>%
  # keep only the columns we model
  select(happiness, gdp, social, health, freedom, generosity, corruption, region, year, country)

# Train/Test split (stratify by region to balance geography)
split <- initial_split(data, prop = 0.8, strata = region)
train <- training(split)
test  <- testing(split)

# Cross-validation on training set
# v = 10 folds; repeated once (can increase repeats later)
folds <- vfold_cv(train, v = 10, strata = region)

# Modeling recipe
# Remove IDs not used as predictors (country, year)
# Step_zv removes zero-variance columns if any
# Step_normalize scales numeric predictors only on train folds
rec <- recipe(happiness ~ gdp + social + health + freedom + generosity + corruption,
              data = train) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors())


# Save objects for reuse
saveRDS(rec,   "artifacts/rec_modeling.rds")
saveRDS(folds, "artifacts/folds.rds")
saveRDS(split, "artifacts/split.rds")
