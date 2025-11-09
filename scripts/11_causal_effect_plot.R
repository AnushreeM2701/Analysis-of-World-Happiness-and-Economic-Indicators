library(tidyverse)

# Causal DML Results From Your Model
dml_table <- tribble(
  ~variable, ~ate,
  "GDP", 1.97,
  "Health", 0.973,
  "Freedom", 0.308,
  "Social Support", 0.175,
  "Less Corruption", 0.0996,
  "Generosity", 0.047
)

# Convert ATE (per +1 SD) into % effect per +1% increase
dml_plot_data <- dml_table %>%
  mutate(effect_per_1pct = ate / 100)

# Plot
ggplot(dml_plot_data, aes(x = reorder(variable, effect_per_1pct), 
                          y = effect_per_1pct, fill = variable)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Causal Effect of Key Drivers on Happiness",
    subtitle = "Effect on Happiness Score per +1% Increase in Each Variable",
    x = "",
    y = "Increase in Happiness (per 1% rise)",
    caption = "Method: Double Machine Learning (DML)"
  ) +
  geom_text(aes(label = sprintf("%.4f", effect_per_1pct)),
            hjust = -0.1, size = 4) +
  theme_minimal() +
  theme(legend.position = "none")
