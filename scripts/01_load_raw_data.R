install.packages("readr")
install.packages("janitor")
install.packages("skimr")

# Load & Preview World Happiness Data ----

library(readr)
library(janitor)
library(skimr)

# List CSVs placed in data/raw
raw_paths <- list.files("data/raw", pattern = "\\.csv$", full.names = TRUE)
print(raw_paths)

# Read and preview the first file
df <- read_csv(raw_paths[1]) |> clean_names()
names(df)
skim(df)
