library(tidyverse)
library(scales)
library(ggraph)
library(tidygraph)
library(igraph)

nodes <- read_csv("outputs/tables/node_metrics.csv", show_col_types = FALSE)
central_nut <- read_csv("outputs/tables/centrality_nutrient_analysis.csv", show_col_types = FALSE)
deg_cat <- read_csv("outputs/tables/degree_by_category.csv", show_col_types = FALSE)
robust <- read_csv("outputs/tables/robustness_analysis.csv", show_col_types = FALSE)
bridges <- read_csv("outputs/tables/top_bridge_foods.csv", show_col_types = FALSE)
central <- read_csv("outputs/tables/top_central_foods.csv", show_col_types = FALSE)

theme_paper <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 11, color = "gray40"),
      axis.title = element_text(size = 11),
      legend.position = "bottom"
    )
}

p1 <- ggplot(central_nut, aes(x = degree, y = nutrient_quality)) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(
    title = "Food Network Centrality vs. Nutrient Quality",
    subtitle = sprintf("Correlation: %.3f (n=%d foods)", 
                       cor(central_nut$degree, central_nut$nutrient_quality, use = "complete.obs"),
                       nrow(central_nut)),
    x = "Degree (Number of Similar Foods)",
    y = "Nutrient Quality Score"
  ) +
  theme_paper()

ggsave("outputs/figures/fig1_centrality_quality.png", p1, width = 8, height = 6, dpi = 300)

p2 <- deg_cat %>%
  filter(n_foods >= 10) %>%
  arrange(desc(avg_degree)) %>%
  head(15) %>%
  ggplot(aes(x = reorder(food_category, avg_degree), y = avg_degree)) +
  geom_col(aes(fill = avg_quality), color = "black", size = 0.3) +
  geom_text(aes(label = n_foods), hjust = -0.2, size = 3) +
  scale_fill_gradient2(low = "red", mid = "yellow", high = "green", 
                       midpoint = 0, name = "Nutrient\nQuality") +
  coord_flip() +
  labs(
    title = "Average Network Degree by Food Category",
    subtitle = "Numbers show food count; color shows nutrient quality",
    x = NULL,
    y = "Average Degree (Connectivity)"
  ) +
  theme_paper()

ggsave("outputs/figures/fig2_degree_by_category.png", p2, width = 10, height = 7, dpi = 300)

top_foods <- bind_rows(
  central %>% head(15) %>% mutate(type = "Central (High Eigenvector)"),
  bridges %>% head(15) %>% mutate(type = "Bridge (High Participation)")
)

p3 <- ggplot(top_foods, aes(x = betweenness, y = degree, color = type, size = eigenvector)) +
  geom_point(alpha = 0.6) +
  scale_color_manual(values = c("Central (High Eigenvector)" = "blue", 
                                 "Bridge (High Participation)" = "orange")) +
  scale_size_continuous(range = c(2, 8)) +
  labs(
    title = "Structural Roles: Central vs. Bridge Foods",
    subtitle = "Central foods are highly connected; bridges connect communities",
    x = "Betweenness Centrality (Bridging Ability)",
    y = "Degree (Number of Connections)",
    color = "Food Type",
    size = "Eigenvector\nCentrality"
  ) +
  theme_paper()

ggsave("outputs/figures/fig3_central_vs_bridge.png", p3, width = 10, height = 7, dpi = 300)

robust_long <- robust %>%
  select(strategy, giant_comp_change_pct, edge_loss_pct) %>%
  pivot_longer(cols = c(giant_comp_change_pct, edge_loss_pct),
               names_to = "metric", values_to = "pct_change") %>%
  mutate(metric = case_when(
    metric == "giant_comp_change_pct" ~ "Giant Component Size",
    metric == "edge_loss_pct" ~ "Edge Count",
    TRUE ~ metric
  ))

p4 <- ggplot(robust_long, aes(x = strategy, y = pct_change, fill = metric)) +
  geom_col(position = "dodge", color = "black", size = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Network Robustness to Node Removal",
    subtitle = "Impact of removing 1% of nodes by different strategies",
    x = "Removal Strategy",
    y = "Percent Change (%)",
    fill = "Network Property"
  ) +
  theme_paper() +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))

ggsave("outputs/figures/fig4_robustness.png", p4, width = 9, height = 6, dpi = 300)

comm <- read_csv("outputs/tables/community_composition.csv", show_col_types = FALSE)

comm_summary <- comm %>%
  group_by(community) %>%
  summarize(total_foods = sum(n), .groups = "drop") %>%
  arrange(desc(total_foods)) %>%
  mutate(community = factor(community),
         pct = total_foods / sum(total_foods) * 100)

p5 <- ggplot(comm_summary, aes(x = reorder(community, -total_foods), y = total_foods)) +
  geom_col(aes(fill = total_foods), color = "black", size = 0.3) +
  geom_text(aes(label = sprintf("%d\n(%.1f%%)", total_foods, pct)), 
            vjust = -0.3, size = 3) +
  scale_fill_gradient(low = "lightblue", high = "darkblue", name = "Foods") +
  labs(
    title = "Food Network Community Structure",
    subtitle = sprintf("12 detected communities using Louvain algorithm (n=7,793 foods)"),
    x = "Community ID",
    y = "Number of Foods"
  ) +
  theme_paper()

ggsave("outputs/figures/fig5_community_sizes.png", p5, width = 10, height = 6, dpi = 300)

centrality_comp <- nodes %>%
  select(food, degree, betweenness, eigenvector, pagerank, food_category) %>%
  arrange(desc(eigenvector)) %>%
  head(20) %>%
  pivot_longer(cols = c(degree, betweenness, eigenvector, pagerank),
               names_to = "metric", values_to = "value") %>%
  group_by(metric) %>%
  mutate(value_scaled = (value - min(value)) / (max(value) - min(value))) %>%
  ungroup()

p6 <- ggplot(centrality_comp, aes(x = reorder(food, value_scaled), y = value_scaled, fill = metric)) +
  geom_col(position = "dodge", color = "black", size = 0.2) +
  coord_flip() +
  scale_fill_brewer(palette = "Set1", 
                    labels = c("Betweenness", "Degree", "Eigenvector", "PageRank")) +
  labs(
    title = "Top 20 Foods by Multiple Centrality Measures",
    subtitle = "Values scaled 0-1 within each metric for comparison",
    x = NULL,
    y = "Normalized Centrality Score",
    fill = "Metric"
  ) +
  theme_paper() +
  theme(axis.text.y = element_text(size = 8))

ggsave("outputs/figures/fig6_centrality_comparison.png", p6, width = 11, height = 9, dpi = 300)

global_metrics <- read_csv("outputs/tables/global_metrics.csv", show_col_types = FALSE)

summary_stats <- tibble(
  Metric = c(
    "Total Foods",
    "Total Connections",
    "Average Degree",
    "Network Density",
    "Clustering Coefficient",
    "Number of Communities",
    "Largest Community Size",
    "Most Central Food",
    "Top Bridge Food"
  ),
  Value = c(
    format(nrow(nodes), big.mark = ","),
    format(global_metrics$n_edges, big.mark = ","),
    sprintf("%.1f", mean(nodes$degree)),
    sprintf("%.2f%%", global_metrics$density * 100),
    sprintf("%.3f", global_metrics$transitivity),
    as.character(max(nodes$community)),
    format(max(comm_summary$total_foods), big.mark = ","),
    central$food[1],
    bridges$food[1]
  )
)

write_csv(summary_stats, "outputs/tables/paper_summary_stats.csv")

