# Clean & Merge World Happiness Data (2015–2021) 
# Includes year extraction from filenames + region fill
#install.packages("tidyverse")
#install.packages("janitor")
#install.packages("here")

install.packages("countrycode")   # Run once
library(tidyverse)
library(janitor)
library(here)
library(stringr)
library(countrycode)

# List all CSVs
raw_paths <- list.files("data/raw", pattern = "\\.csv$", full.names = TRUE)
print(raw_paths)

# To handle inconsistent column names
safe_coalesce <- function(df, possible_names) {
  found <- intersect(names(df), possible_names)
  if (length(found) == 0) {
    return(rep(NA, nrow(df)))
  } else if (length(found) == 1) {
    return(df[[found]])
  } else {
    return(dplyr::coalesce(!!!df[found]))
  }
}

# Function to read, clean, and standardize each file
read_std <- function(path) {
  
  year_inferred <- str_extract(basename(path), "\\d{4}") |> as.integer()
  df <- read_csv(path, show_col_types = FALSE) |> clean_names()
  
  df <- df |>
    mutate(
      year = year_inferred,
      country = safe_coalesce(df, c("country", "country_name", "country_or_region")),
      region  = safe_coalesce(df, c("region", "regional_indicator")),
      happiness = safe_coalesce(df, c("happiness_score", "score", "ladder_score")),
      gdp       = safe_coalesce(df, c("economy_gdp_per_capita", "gdp_per_capita",
                                      "logged_gdp_per_capita")),
      social    = safe_coalesce(df, c("family", "social_support")),
      health    = safe_coalesce(df, c("health_life_expectancy", "healthy_life_expectancy")),
      freedom   = safe_coalesce(df, c("freedom", "freedom_to_make_life_choices")),
      generosity = safe_coalesce(df, c("generosity")),
      corruption = safe_coalesce(df, c("trust_government_corruption", "perceptions_of_corruption"))
    ) |>
    select(country, year, region, happiness, gdp, social, health,
           freedom, generosity, corruption)
  
  # convert numeric columns to numeric
  df <- df |>
    mutate(across(c(happiness, gdp, social, health, freedom, generosity, corruption),
                  ~ suppressWarnings(as.numeric(.))))
  return(df)
}

# Read & merge all CSVs
happiness_all <- map_dfr(raw_paths, read_std)

# Checking the data quality
glimpse(happiness_all)

# Count missing per column
colSums(is.na(happiness_all))

# Count duplicates
sum(duplicated(happiness_all))


happiness_all <- happiness_all %>%
  mutate(
    country_raw = country,  # keeping for audit
    country = countrycode(country, origin = "country.name", destination = "country.name"),
    region = countrycode(country, origin = "country.name", destination = "region")
  )

# Shortening World Bank region names for visuals
happiness_all <- happiness_all %>%
  mutate(region = recode(region,
                         "East Asia & Pacific" = "East Asia",
                         "Europe & Central Asia" = "Europe",
                         "Latin America & Caribbean" = "Latin America",
                         "Middle East & North Africa" = "Middle East",
                         "North America" = "North America",
                         "South Asia" = "South Asia",
                         "Sub-Saharan Africa" = "Africa"))

# Check for missing regions
sum(is.na(happiness_all$region))

# Replace missing numeric predictors with the regional mean
happiness_filled <- happiness_all %>%
  group_by(region) %>%
  mutate(across(c(gdp, social, health, freedom, generosity, corruption),
                ~ ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup()

# to confirm no missing values are present
colSums(is.na(happiness_filled))
summary(happiness_filled)


# Controlling outliers
# Clip extreme z-scores to ±3 SD within each numeric column
clip_to_range <- function(x, low = -3, high = 3) {
  z <- scale(x)
  pmax(pmin(z, high), low)
}

happiness_clipped <- happiness_filled %>%
  mutate(across(c(gdp, social, health, freedom, generosity, corruption),
                ~ as.numeric(clip_to_range(.))))

# To standardize numeric predictors (z-score normalization, mean = 0 and SD = 1)
happiness_scaled <- happiness_clipped %>%
  mutate(across(c(gdp, social, health, freedom, generosity, corruption),
                ~ scale(.)[, 1]))  # converts to numeric vector

# Sanity check
skimr::skim(happiness_scaled)

# Check numeric ranges roughly between -3 and +3
summary(happiness_scaled[, c("gdp", "social", "health",
                             "freedom", "generosity", "corruption")])

# a. Save filled (unscaled) version – good for interpretability
write_csv(happiness_filled, "data/processed/happiness_filled.csv")

# b. Save scaled (analysis-ready) version – good for modeling
write_csv(happiness_scaled, "data/processed/happiness_preprocessed.csv")
