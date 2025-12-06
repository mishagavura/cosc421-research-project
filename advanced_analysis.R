library(tidyverse)
library(igraph)
library(scales)

g <- readRDS("data/processed/food_food_graph.rds")
nodes <- read_csv("outputs/tables/node_metrics.csv", show_col_types = FALSE)
global <- read_csv("outputs/tables/global_metrics.csv", show_col_types = FALSE)
food_panel <- read_csv("data/processed/food_panel_100g_imputed.csv", show_col_types = FALSE)

## RQ1: Centrality and Nutritional Quality

compute_nutrient_quality <- function(food_df) {
  nutrient_cols <- setdiff(names(food_df), 
                           c("fdc_id", "description", "data_type", 
                             "food_category", "missingness"))
  
  beneficial <- c("fiber", "calcium", "iron", "magnesium", 
                  "potassium", "zinc", "vit_a", "vit_c", "vit_d", 
                  "vit_e", "vit_k", "folate")
  limiting <- c("sodium", "sat_fat", "fat_total")
  
  benef_cols <- c()
  for (b in beneficial) {
    matches <- nutrient_cols[str_detect(nutrient_cols, regex(b, ignore_case = TRUE))]
    if (length(matches) > 0) benef_cols <- c(benef_cols, matches[1])
  }
  
  limit_cols <- c()
  for (l in limiting) {
    matches <- nutrient_cols[str_detect(nutrient_cols, regex(l, ignore_case = TRUE))]
    if (length(matches) > 0) limit_cols <- c(limit_cols, matches[1])
  }
  
  zscore <- function(x) {
    mu <- mean(x, na.rm = TRUE)
    sd_val <- sd(x, na.rm = TRUE)
    if (is.na(sd_val) || sd_val == 0) return(rep(0, length(x)))
    (x - mu) / sd_val
  }
  
  if (length(benef_cols) > 0) {
    benef_mat <- as.matrix(food_df[, benef_cols, drop = FALSE])
    benef_z_mat <- apply(benef_mat, 2, zscore)
    benef_z <- rowMeans(benef_z_mat, na.rm = TRUE)
  } else {
    benef_z <- rep(0, nrow(food_df))
  }
  
  if (length(limit_cols) > 0) {
    limit_mat <- as.matrix(food_df[, limit_cols, drop = FALSE])
    limit_z_mat <- apply(limit_mat, 2, zscore)
    limit_z <- rowMeans(limit_z_mat, na.rm = TRUE)
  } else {
    limit_z <- rep(0, nrow(food_df))
  }
  
  benef_z - limit_z
}

food_panel$nutrient_quality <- compute_nutrient_quality(food_panel)

potential_cols <- c("fdc_id", "nutrient_quality", "energy", "protein", "fiber", 
                    "sodium", "sugars", "sat_fat", "iron", "calcium", "vit_c")
available_cols <- intersect(potential_cols, c("fdc_id", "nutrient_quality", names(food_panel)))

analysis_df <- nodes %>%
  left_join(food_panel %>% select(all_of(available_cols)), by = "fdc_id")
cors <- list()
cors$deg_quality <- cor(analysis_df$degree, analysis_df$nutrient_quality, use = "complete.obs")
cors$eigen_quality <- cor(analysis_df$eigenvector, analysis_df$nutrient_quality, use = "complete.obs")
cors$pr_quality <- cor(analysis_df$pagerank, analysis_df$nutrient_quality, use = "complete.obs")
if ("sodium" %in% names(analysis_df)) {
  cors$deg_sodium <- cor(analysis_df$degree, analysis_df$sodium, use = "complete.obs")
}
if ("sat_fat" %in% names(analysis_df)) {
  cors$deg_satfat <- cor(analysis_df$degree, analysis_df$sat_fat, use = "complete.obs")
}
if ("fiber" %in% names(analysis_df)) {
  cors$deg_fiber <- cor(analysis_df$degree, analysis_df$fiber, use = "complete.obs")
}

write_csv(analysis_df, "outputs/tables/centrality_nutrient_analysis.csv")

## RQ2: Bridge Foods & Community Connections
analyze_bridge_connections <- function(g, bridge_nodes, membership) {
  connections <- list()
  
  for (i in seq_along(bridge_nodes)) {
    node_id <- bridge_nodes[i]
    node_comm <- membership[node_id]
    
    # Get neighbors
    neighs <- neighbors(g, node_id)
    neigh_comms <- membership[neighs]
    
    # Count connections to other communities
    comm_counts <- table(neigh_comms[neigh_comms != node_comm])
    
    if (length(comm_counts) > 0) {
      connections[[i]] <- tibble(
        bridge_food = V(g)$name[node_id],
        home_community = node_comm,
        connected_communities = paste(names(comm_counts), collapse = ", "),
        n_external_communities = length(comm_counts)
      )
    }
  }
  
  bind_rows(connections)
}

bridge_ids <- which(V(g)$name %in% head(analysis_df %>% arrange(desc(participation)) %>% pull(food), 20))
membership <- nodes$community
bridge_conn <- analyze_bridge_connections(g, bridge_ids, membership)

write_csv(bridge_conn, "outputs/tables/bridge_connections.csv")

## RQ3: Average Degree Analysis

deg_by_cat <- analysis_df %>%
  group_by(food_category) %>%
  summarise(
    n_foods = n(),
    avg_degree = mean(degree, na.rm = TRUE),
    avg_strength = mean(strength, na.rm = TRUE),
    avg_quality = mean(nutrient_quality, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_degree)) %>%
  filter(n_foods >= 5)

if ("sodium" %in% names(analysis_df)) {
  deg_by_cat_sodium <- analysis_df %>%
    group_by(food_category) %>%
    summarise(avg_sodium = mean(sodium, na.rm = TRUE), .groups = "drop")
  deg_by_cat <- deg_by_cat %>% left_join(deg_by_cat_sodium, by = "food_category")
}

write_csv(deg_by_cat, "outputs/tables/degree_by_category.csv")

## RQ4: Substitution Quality

find_substitutes <- function(food_name, graph, food_data, constraints = list()) {
  food_id <- which(V(graph)$name == food_name)
  if (length(food_id) == 0) return(list(error = "Food not found"))
  
  original <- food_data %>% filter(description == food_name)
  if (nrow(original) == 0) return(list(error = "Food data not found"))
  
  neighs <- neighbors(graph, food_id)
  if (length(neighs) == 0) return(list(error = "No neighbors"))
  
  neighbor_names <- V(graph)$name[neighs]
  edge_weights <- E(graph)[food_id %--% neighs]$weight
  
  substitutes <- food_data %>% 
    filter(description %in% neighbor_names) %>%
    mutate(similarity = edge_weights[match(description, neighbor_names)])
  
  if (!is.null(constraints$max_sodium) && "sodium" %in% names(substitutes)) {
    substitutes <- substitutes %>% filter(sodium <= constraints$max_sodium)
  }
  if (!is.null(constraints$max_sugar) && "sugars" %in% names(substitutes)) {
    substitutes <- substitutes %>% filter(sugars <= constraints$max_sugar)
  }
  if (!is.null(constraints$max_sat_fat) && "sat_fat" %in% names(substitutes)) {
    substitutes <- substitutes %>% filter(sat_fat <= constraints$max_sat_fat)
  }
  if (!is.null(constraints$food_category) && "food_category" %in% names(substitutes)) {
    substitutes <- substitutes %>% filter(food_category == constraints$food_category)
  }
  
  if (nrow(substitutes) == 0) return(list(error = "No substitutes meet constraints"))
  
  key_nutrients <- c("fiber", "calcium", "iron", "vit_c", "vit_a", "vit_d", "zinc", "magnesium")
  available_nutrients <- intersect(key_nutrients, names(original))
  
  recovery <- list()
  for (nut in available_nutrients) {
    orig_val <- original[[nut]]
    if (!is.na(orig_val) && orig_val > 0) {
      substitutes[[paste0(nut, "_recovery")]] <- (substitutes[[nut]] / orig_val) * 100
      recovery[[nut]] <- mean(substitutes[[paste0(nut, "_recovery")]], na.rm = TRUE)
    }
  }
  
  list(
    original = original,
    substitutes = substitutes %>% arrange(desc(similarity)) %>% head(10),
    recovery_pct = recovery,
    n_options = nrow(substitutes)
  )
}

## RQ5: Robustness to Shocks

assess_robustness <- function(graph, food_data, removal_strategy = "degree", 
                               n_remove = 10, seed = 42) {
  set.seed(seed)
  
  nutrient_cols_avail <- intersect(c("fiber", "calcium", "iron", "vit_c", "zinc"), names(food_data))
  
  baseline <- list(
    n_nodes = gorder(graph),
    n_edges = gsize(graph),
    giant_component_size = max(components(graph)$csize),
    avg_degree = mean(degree(graph))
  )
  
  if (length(nutrient_cols_avail) > 0) {
    baseline$total_nutrients <- colSums(food_data %>% 
                                 select(all_of(nutrient_cols_avail)) %>%
                                 replace(is.na(.), 0))
  } else {
    baseline$total_nutrients <- numeric(0)
  }
  
  if (removal_strategy == "degree") {
    node_metrics <- data.frame(
      id = 1:gorder(graph),
      score = degree(graph)
    )
    remove_ids <- node_metrics %>% arrange(desc(score)) %>% head(n_remove) %>% pull(id)
  } else if (removal_strategy == "betweenness") {
    node_metrics <- data.frame(
      id = 1:gorder(graph),
      score = betweenness(graph, weights = 1/E(graph)$weight)
    )
    remove_ids <- node_metrics %>% arrange(desc(score)) %>% head(n_remove) %>% pull(id)
  } else if (removal_strategy == "random") {
    remove_ids <- sample(1:gorder(graph), n_remove)
  } else {
    stop("Unknown strategy")
  }
  
  g_perturbed <- delete_vertices(graph, remove_ids)
  remaining_foods <- food_data %>% filter(fdc_id %in% V(g_perturbed)$fdc_id)
  
  perturbed <- list(
    n_nodes = gorder(g_perturbed),
    n_edges = gsize(g_perturbed),
    giant_component_size = if (gorder(g_perturbed) > 0) max(components(g_perturbed)$csize) else 0,
    avg_degree = if (gorder(g_perturbed) > 0) mean(degree(g_perturbed)) else 0
  )
  
  if (length(nutrient_cols_avail) > 0) {
    perturbed$total_nutrients <- colSums(remaining_foods %>% 
                                  select(all_of(nutrient_cols_avail)) %>%
                                  replace(is.na(.), 0))
  } else {
    perturbed$total_nutrients <- numeric(0)
  }
  
  pct_change <- list(
    nodes = (perturbed$n_nodes - baseline$n_nodes) / baseline$n_nodes * 100,
    edges = (perturbed$n_edges - baseline$n_edges) / baseline$n_edges * 100,
    giant_comp = (perturbed$giant_component_size - baseline$giant_component_size) / 
                  baseline$giant_component_size * 100
  )
  
  if (length(baseline$total_nutrients) > 0) {
    for (nut_name in names(baseline$total_nutrients)) {
      if (baseline$total_nutrients[nut_name] > 0) {
        pct_change[[nut_name]] <- (perturbed$total_nutrients[nut_name] - baseline$total_nutrients[nut_name]) /
                                    baseline$total_nutrients[nut_name] * 100
      }
    }
  }
  
  list(
    baseline = baseline,
    perturbed = perturbed,
    pct_change = pct_change
  )
}

n_remove_test <- min(20, floor(gorder(g) * 0.01))

robust_deg <- assess_robustness(g, food_panel, "degree", n_remove_test)
robust_bet <- assess_robustness(g, food_panel, "betweenness", n_remove_test)
robust_rand <- assess_robustness(g, food_panel, "random", n_remove_test)

robustness_summary <- tibble(
  strategy = c("High-Degree", "High-Betweenness", "Random"),
  giant_comp_change_pct = c(
    robust_deg$pct_change$giant_comp,
    robust_bet$pct_change$giant_comp,
    robust_rand$pct_change$giant_comp
  ),
  edge_loss_pct = c(
    robust_deg$pct_change$edges,
    robust_bet$pct_change$edges,
    robust_rand$pct_change$edges
  )
)

# Add nutrient losses if available
# Check which nutrients were computed
if (!is.null(robust_deg$pct_change$fiber)) {
  robustness_summary$fiber_loss_pct <- c(
    robust_deg$pct_change$fiber,
    robust_bet$pct_change$fiber,
    robust_rand$pct_change$fiber
  )
}

if (!is.null(robust_deg$pct_change$iron)) {
  robustness_summary$iron_loss_pct <- c(
    robust_deg$pct_change$iron,
    robust_bet$pct_change$iron,
    robust_rand$pct_change$iron
  )
}

if (!is.null(robust_deg$pct_change$calcium)) {
  robustness_summary$calcium_loss_pct <- c(
    robust_deg$pct_change$calcium,
    robust_bet$pct_change$calcium,
    robust_rand$pct_change$calcium
  )
}

write_csv(robustness_summary, "outputs/tables/robustness_analysis.csv")

