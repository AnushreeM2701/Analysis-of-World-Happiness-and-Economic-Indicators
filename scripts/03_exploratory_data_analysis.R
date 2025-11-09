# Loading the required libraries
install.packages("GGally")
install.packages("plotly")
install.packages("corrplot")
install.packages("skimr")

library(tidyverse)
library(ggplot2)
library(GGally)       # for correlation plots
library(plotly)       # for interactive visualizations
library(corrplot)     # for correlation heatmaps
library(skimr)        # for descriptive summaries

# Read cleaned dataset
happiness <- read_csv("data/processed/happiness_preprocessed.csv")

glimpse(happiness)

# Getting the summary stats for numeric variables
happiness %>%
  select(happiness, gdp, social, health, freedom, generosity, corruption) %>%
  skim()

# To identify which regions have the highest average happiness and factors contributing most
happiness %>%
  group_by(region) %>%
  summarise(across(c(happiness, gdp, social, health, freedom, generosity, corruption),
                   ~ mean(.x, na.rm = TRUE))) %>%
  arrange(desc(happiness))

# Finding the correlation matrix
cor_matrix <- happiness %>%
  select(happiness, gdp, social, health, freedom, generosity, corruption) %>%
  cor(use = "complete.obs")

round(cor_matrix, 2)

# To visualize correlations using heatmaps
corrplot(cor_matrix, method = "color", type = "full",
         tl.col = "black", tl.cex = 0.8, tl.srt = 45, addCoef.col = "black")

# To explore bivariate scatterplots and distributions
ggpairs(
  happiness,
  columns = c("happiness", "gdp", "social", "health",
              "freedom", "generosity", "corruption"),
  aes(color = region, alpha = 0.6),
  upper = list(continuous = wrap("cor", size = 1.8)), 
  diag = list(continuous = "densityDiag"),             
  lower = list(continuous = "points")                 
) +
  theme_bw(base_size = 8) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 8)
  )

# To find geographical and regional trends
# Regional averages over years
region_trends <- happiness %>%
  group_by(region, year) %>%
  summarise(mean_happiness = mean(happiness, na.rm = TRUE)) %>%
  ungroup()

ggplot(region_trends, aes(year, mean_happiness, color = region)) +
  geom_line(size = 1.1) +
  geom_point() +
  labs(title = "Happiness Trends by Region (2015–2021)",
       x = "Year", y = "Average Happiness Score") +
  theme_minimal()


# top 10 happiest countries
top_countries <- happiness %>%
  group_by(country) %>%
  summarise(avg_happiness = mean(happiness, na.rm = TRUE)) %>%
  slice_max(avg_happiness, n = 10)

ggplot(top_countries, aes(x = reorder(country, avg_happiness), y = avg_happiness)) +
  geom_col(fill = "skyblue") +
  coord_flip() +
  labs(title = "Top 10 Happiest Countries (2015–2021)",
       x = "", y = "Average Happiness") +
  theme_minimal()

# GDP vs Happiness
ggplot(happiness, aes(gdp, happiness, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "GDP vs Happiness", x = "GDP per Capita (log)", y = "Happiness Score") +
  theme_minimal()

# Freedom vs Happiness
ggplot(happiness, aes(freedom, happiness, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Freedom vs Happiness", x = "Freedom to Make Life Choices", y = "Happiness Score") +
  theme_minimal()

# Health vs Happiness
ggplot(happiness, aes(health, happiness, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Health (Life Expectancy) vs Happiness", x = "Healthy Life Expectancy", y = "Happiness Score") +
  theme_minimal()

# Social vs Happiness
ggplot(happiness, aes(social, happiness, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Health (Life Expectancy) vs Happiness", x = "Healthy Life Expectancy", y = "Happiness Score") +
  theme_minimal()

# Corruption vs Happiness
ggplot(happiness, aes(corruption, happiness, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Health (Life Expectancy) vs Happiness", x = "Healthy Life Expectancy", y = "Happiness Score") +
  theme_minimal()

# Generosity vs Happiness
ggplot(happiness, aes(generosity, happiness, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Health (Life Expectancy) vs Happiness", x = "Healthy Life Expectancy", y = "Happiness Score") +
  theme_minimal()

p <- ggplot(happiness, aes(gdp, happiness, color = region, text = country)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(title = "Interactive GDP vs Happiness (Hover for Country)") +
  theme_minimal()

ggplotly(p)

