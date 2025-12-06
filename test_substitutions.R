library(igraph)
library(tidyverse)

g <- readRDS("data/processed/food_food_graph.rds")
food_panel <- read_csv("data/processed/food_panel_100g_imputed.csv", show_col_types = FALSE)
source("advanced_analysis.R")

## Example 1: Milk substitution
milk_foods <- V(g)$name[str_detect(V(g)$name, regex("milk.*whole", ignore_case = TRUE))]
if (length(milk_foods) > 0) {
  result <- find_substitutes(milk_foods[1], g, food_panel, constraints = list())
}

## Example 2: Low-sodium substitution
high_sodium <- food_panel %>%
  filter(sodium > 500) %>%
  filter(description %in% V(g)$name) %>%
  arrange(desc(sodium)) %>%
  head(1)

if (nrow(high_sodium) > 0) {
  result2 <- find_substitutes(high_sodium$description[1], g, food_panel, 
                               constraints = list(max_sodium = 200))
}

