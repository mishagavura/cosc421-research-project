suppressPackageStartupMessages({
  pkgs <- c("tidyverse","httr","jsonlite","janitor","readr",
            "Matrix","igraph","tidygraph","ggraph","scales")
  to_install <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
  if (length(to_install) > 0) install.packages(to_install)
  lapply(pkgs, library, character.only = TRUE)
})

root <- tryCatch({
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(p)) dirname(p) else getwd()
  } else getwd()
}, error = function(e) getwd())

paths <- file.path(root, c("data/raw", "data/interim", "data/processed",
                           "outputs/figures", "outputs/tables", "logs"))
for (p in paths) {
  if (!dir.exists(p)) {
    ok <- dir.create(p, recursive = TRUE, showWarnings = FALSE)
    if (!ok) stop("Failed to create directory: ", p)
  }
}
setwd(root)

options(warn = 1)
SHOW_PROGRESS <- TRUE
VERBOSE_API <- TRUE
HTTR_RETRY_TIMES <- 3
HTTR_TIMEOUT_SECS <- 30

INLINE_FDC_API_KEY <- ""
if (nzchar(INLINE_FDC_API_KEY)) Sys.setenv(FDC_API_KEY = INLINE_FDC_API_KEY)

API_PAGES <- 1
API_PAGE_SIZE <- 50
DETAILS_CHUNK <- 20
PROJECTION_TOPK <- 8
SIM_THRESHOLD <- 0.85

USE_FDC_API <- FALSE
FDC_BULK_ZIP_URL <- Sys.getenv("FDC_BULK_ZIP_URL", "")

zip_find <- function() {
  zips <- dir("data/raw", pattern = "FoodData_Central_csv.*\\.zip$", full.names = TRUE)
  if (length(zips) == 0) return(NA_character_)
  zips[1]
}

maybe_download_bulk <- function() {
  if (USE_FDC_API) return(invisible(NULL))
  
  extracted <- find_extracted_fdc()
  if (!is.na(extracted)) return(extracted)
  
  zip_path <- zip_find()
  if (!is.na(zip_path)) return(zip_path)
  
  if (FDC_BULK_ZIP_URL != "") {
    dest <- file.path("data/raw", basename(FDC_BULK_ZIP_URL))
    httr::GET(FDC_BULK_ZIP_URL, httr::write_disk(dest, overwrite = TRUE), httr::timeout(600))
    return(dest)
  }
  stop("FDC bulk CSV not available")
}

unzip_bulk_if_needed <- function(zip_path) {
  stopifnot(file.exists(zip_path))
  out_dir <- file.path("data/raw", tools::file_path_sans_ext(basename(zip_path)))
  if (!dir.exists(out_dir)) unzip(zip_path, exdir = out_dir)
  out_dir
}

find_extracted_fdc <- function() {
  root_dirs <- dir(".", pattern = "FoodData_Central.*csv.*", full.names = TRUE)
  root_dirs <- root_dirs[file.info(root_dirs)$isdir]
  if (length(root_dirs) > 0) return(root_dirs[1])
  
  raw_dirs <- dir("data/raw", pattern = "FoodData_Central.*csv.*", full.names = TRUE)
  raw_dirs <- raw_dirs[file.info(raw_dirs)$isdir]
  if (length(raw_dirs) > 0) return(raw_dirs[1])
  
  return(NA_character_)
}

load_fdc_bulk <- function(unzip_dir) {
  p <- function(name) file.path(unzip_dir, paste0(name, ".csv"))
  files <- c("food","food_nutrient","nutrient","food_category")
  missing <- files[!file.exists(p(files))]
  if (length(missing) > 0) stop("Missing CSV(s): ", paste(missing, collapse=", "))
  food <- readr::read_csv(p("food"), show_col_types = FALSE)
  food_nutrient <- readr::read_csv(p("food_nutrient"), show_col_types = FALSE)
  nutrient <- readr::read_csv(p("nutrient"), show_col_types = FALSE)
  food_category <- readr::read_csv(p("food_category"), show_col_types = FALSE)
  list(food=food, food_nutrient=food_nutrient, nutrient=nutrient, food_category=food_category)
}
fdc_api_get <- function(path, query = list()) {
  key <- Sys.getenv("FDC_API_KEY")
  base <- "https://api.nal.usda.gov/fdc/v1"
  url <- paste0(base, path)
  res <- httr::GET(url, query = c(api_key = key, query), httr::timeout(HTTR_TIMEOUT_SECS))
  httr::stop_for_status(res)
  jsonlite::fromJSON(httr::content(res, as = "text", encoding = "UTF-8"), flatten = TRUE)
}

fdc_api_fetch_foods <- function(data_types = c("Foundation","SR Legacy"), pages = 20, pageSize = 200) {
  rows <- list()
  for (ty in data_types) {
    for (pg in seq_len(pages)) {
      dat <- try(httr::RETRY("GET",
                             url = "https://api.nal.usda.gov/fdc/v1/foods/list",
                             query = list(api_key = Sys.getenv("FDC_API_KEY"), pageNumber = pg, pageSize = pageSize, dataType = ty),
                             times = HTTR_RETRY_TIMES, pause_min = 0.5, pause_cap = 4,
                             terminate_on = c(400,401,403,404,415,422),
                             httr::timeout(HTTR_TIMEOUT_SECS)), silent = TRUE)
      if (inherits(dat, "try-error")) break
      httr::stop_for_status(dat)
      dat <- jsonlite::fromJSON(httr::content(dat, as = "text", encoding = "UTF-8"), flatten = TRUE)
      if (length(dat)==0) break
      rows[[length(rows)+1]] <- dat
    }
  }
  bind_rows(rows)
}

fdc_api_fetch_foods_details <- function(fdc_ids, chunk = 150) {
  key <- Sys.getenv("FDC_API_KEY")
  base_post <- "https://api.nal.usda.gov/fdc/v1/foods"
  base_get  <- "https://api.nal.usda.gov/fdc/v1/food/"
  fdc_ids <- unique(na.omit(as.integer(fdc_ids)))
  if (length(fdc_ids) == 0) return(tibble())
  parts <- split(fdc_ids, ceiling(seq_along(fdc_ids)/chunk))
  out <- list()
  for (i in seq_along(parts)) {
    ids <- parts[[i]]
    try_post <- try({
      res <- httr::POST(base_post, query = list(api_key = key),
                        body = list(fdcIds = ids), encode = "json", httr::timeout(HTTR_TIMEOUT_SECS))
      list(ok = httr::status_code(res) < 300,
           status = httr::status_code(res),
           txt = httr::content(res, as = "text", encoding = "UTF-8"))
    }, silent = TRUE)
    if (!inherits(try_post, "try-error") && isTRUE(try_post$ok)) {
      parsed_post <- jsonlite::fromJSON(try_post$txt, flatten = TRUE)
      # Save raw POST response for debugging
      saveRDS(parsed_post, file.path("logs", sprintf("raw_post_batch_%d.rds", i)))
      if (is.data.frame(parsed_post)) {
        problematic_cols <- c("inputFoods", "aggregateFoods", "foodComponents", "foodAttributes", 
                              "foodPortions", "foodUpdateLog", "nutrientConversionFactors", 
                              "foodClass", "isHistoricalReference", "ndbNumber")
        for (col in problematic_cols) {
          if (col %in% names(parsed_post)) parsed_post[[col]] <- NULL
        }
      }
      out[[i]] <- parsed_post
    } else {
      ids2 <- ids
      pb <- NULL
      if (SHOW_PROGRESS) pb <- utils::txtProgressBar(min = 0, max = length(ids2), style = 3)
      batch <- vector("list", length(ids2))
      for (j in seq_along(ids2)) {
        id <- ids2[[j]]
        resg <- try(httr::RETRY("GET", paste0(base_get, id),
                                query = list(api_key = key),
                                times = HTTR_RETRY_TIMES, pause_min = 0.5, pause_cap = 8,
                                terminate_on = c(400,401,403,404,415,422),
                                httr::timeout(HTTR_TIMEOUT_SECS)), silent = TRUE)
        if (!inherits(resg, "try-error") && httr::status_code(resg) < 300) {
          txt <- httr::content(resg, as = "text", encoding = "UTF-8")
          parsed <- try(jsonlite::fromJSON(txt, flatten = TRUE), silent = TRUE)
          if (!inherits(parsed, "try-error")) batch[[j]] <- parsed
        }
        if (!is.null(pb)) utils::setTxtProgressBar(pb, j)
      }
      if (!is.null(pb)) close(pb)
      batch <- batch[!sapply(batch, is.null)]
      if (length(batch) > 0) {
        saveRDS(batch, file.path("logs", sprintf("raw_get_batch_%d.rds", i)))
        batch_normalized <- lapply(batch, function(item) {
          item$inputFoods <- NULL
          item$aggregateFoods <- NULL
          item$foodComponents <- NULL
          item$foodAttributes <- NULL
          item$foodPortions <- NULL
          item$foodUpdateLog <- NULL
          item$ndbNumber <- NULL
          item$nutrientConversionFactors <- NULL
          item$foodClass <- NULL
          item$isHistoricalReference <- NULL
          item
        })
        out[[i]] <- dplyr::bind_rows(batch_normalized)
      }
    }
  }
  if (length(out) == 0) return(tibble())
  bind_rows(out)
}

api_details_to_tables <- function(details_json) {
  if (nrow(details_json) == 0) {
    return(list(food=tibble(), food_nutrient=tibble(), nutrient=tibble(), food_category=tibble()))
  }
  n <- nrow(details_json)
  fc   <- if ("foodCategory"   %in% names(details_json)) details_json$foodCategory   else rep(NA_character_, n)
  fcid <- if ("foodCategoryId" %in% names(details_json)) details_json$foodCategoryId else rep(NA_integer_,  n)
  
  food <- tibble(
    fdc_id = as.integer(details_json$fdcId),
    description = details_json$description,
    data_type   = details_json$dataType,
    publication_date = details_json$publicationDate,
    food_category    = as.character(fc),
    food_category_id = as.integer(fcid)
  )
  
  fn <- details_json %>% select(fdcId, foodNutrients) %>% tidyr::unnest(foodNutrients)
  if ("nutrient" %in% names(fn) && is.list(fn$nutrient)) fn <- tidyr::unnest_wider(fn, nutrient, names_sep = ".")
  nid <- if ("nutrient.id" %in% names(fn)) as.integer(fn$`nutrient.id`) else if ("nutrientId" %in% names(fn)) as.integer(fn$nutrientId) else rep(NA_integer_, nrow(fn))
  amt <- if ("amount" %in% names(fn)) as.numeric(fn$amount) else if ("value" %in% names(fn)) as.numeric(fn$value) else rep(NA_real_, nrow(fn))
  food_nutrient <- tibble(
    fdc_id = as.integer(fn$fdcId),
    nutrient_id = nid,
    amount = amt
  ) %>% filter(!is.na(nutrient_id), !is.na(amount))
  
  if (all(c("nutrient.id","nutrient.name","nutrient.unitName") %in% names(fn))) {
    nutrient <- tibble(
      id = as.integer(fn$`nutrient.id`),
      name = fn$`nutrient.name`,
      unit_name = fn$`nutrient.unitName`
    ) %>% distinct()
  } else if ("nutrientId" %in% names(fn)) {
    nutrient <- tibble(id = as.integer(fn$nutrientId)) %>% distinct() %>% mutate(name = NA_character_, unit_name = NA_character_)
  } else {
    nutrient <- tibble(id = integer(), name = character(), unit_name = character())
  }
  
  food_category <- tibble(
    id = as.integer(fcid),
    code = as.character(fc),
    description = as.character(fc)
  ) %>% distinct()
  
  list(food=food, food_nutrient=food_nutrient, nutrient=nutrient, food_category=food_category)
}

nutrient_name_patterns <- c(
  energy    = "Energy",
  protein   = "Protein",
  fat_total = "Total lipid|Total Fat",
  sat_fat   = "Fatty acids, total saturated",
  carbs     = "Carbohydrate, by difference",
  fiber     = "Fiber, total dietary",
  sugars    = "Sugars, total.*",
  sodium    = "Sodium, Na",
  potassium = "Potassium, K",
  calcium   = "Calcium, Ca",
  iron      = "Iron, Fe",
  vitA      = "Vitamin A, RAE|Retinol activity equivalents",
  vitC      = "Vitamin C, total ascorbic acid",
  vitD      = "Vitamin D.*(D2|D3|IU|mcg).*",
  vitE      = "Vitamin E .*alpha-tocopherol|alpha tocopherol",
  vitK      = "Vitamin K.*phylloquinone",
  B1        = "Thiamin",
  B2        = "Riboflavin",
  B3        = "Niacin",
  B6        = "Vitamin B-6",
  B12       = "Vitamin B-12",
  folate    = "Folate, total",
  magnesium = "Magnesium, Mg",
  zinc      = "Zinc, Zn"
)

resolve_nutrient_panel <- function(nutrient_tbl, food_nutrient, target_n = 24) {
  sel_list <- lapply(nutrient_name_patterns, function(pat) {
    nutrient_tbl %>%
      filter(!is.na(name)) %>%
      filter(str_detect(name, regex(pat, ignore_case = TRUE))) %>%
      arrange(desc(nchar(name))) %>%
      slice(1)
  })
  panel_by_name <- bind_rows(sel_list, .id = "panel_name") %>% distinct(id, .keep_all = TRUE)
  
  if (nrow(panel_by_name) < min(12, length(nutrient_name_patterns))) {
    freq_ids <- food_nutrient %>% count(nutrient_id, sort = TRUE) %>% slice_head(n = target_n)
    nm <- nutrient_tbl %>% select(id, name) %>% distinct()
    fallback <- freq_ids %>% left_join(nm, by = c("nutrient_id" = "id")) %>%
      transmute(panel_name = ifelse(is.na(name) | name == "", paste0("Nutrient_", nutrient_id), name),
                id = nutrient_id,
                name = name)
    panel <- fallback %>% distinct(id, .keep_all = TRUE)
  } else {
    panel <- panel_by_name
  }
  panel
}

standardize_panel <- function(food, food_nutrient, nutrient, food_category) {
  food2 <- food %>% filter(data_type %in% c("SR Legacy","Foundation","sr_legacy_food","foundation_food","Survey (FNDDS)"))
  if (!("food_category" %in% names(food2))) food2$food_category <- NA_character_
  if ("food_category_id" %in% names(food2) && any(!is.na(food2$food_category_id)) &&
      ("id" %in% names(food_category) && "description" %in% names(food_category))) {
    food2 <- food2 %>%
      left_join(food_category %>% select(food_category_id = id, fc_desc = description), by = "food_category_id") %>%
      mutate(food_category = dplyr::coalesce(food_category, fc_desc)) %>%
      select(-fc_desc)
  }
  food2$food_category[is.na(food2$food_category)] <- "Unknown"
  
  panel <- resolve_nutrient_panel(nutrient, food_nutrient, target_n = 24)
  if (nrow(panel) == 0) stop("Nutrient panel is empty")
  readr::write_csv(panel, "outputs/tables/nutrient_panel_resolved.csv")
  
  fn <- food_nutrient %>% inner_join(panel %>% select(panel_name, id), by = c("nutrient_id" = "id"))
  
  mat <- fn %>%
    inner_join(food2 %>% select(fdc_id, description, data_type, food_category), by = "fdc_id") %>%
    mutate(amount = as.numeric(amount)) %>%
    select(fdc_id, description, data_type, food_category, panel_name, amount)
  
  mat_wide <- mat %>% tidyr::pivot_wider(names_from = panel_name, values_from = amount) %>% janitor::clean_names()
  
  nutrient_cols <- setdiff(names(mat_wide), c("fdc_id","description","data_type","food_category"))
  miss_share <- mat_wide %>% mutate(missing = rowMeans(is.na(across(all_of(nutrient_cols))))) %>% pull(missing)
  
  imputed <- mat_wide %>% group_by(food_category) %>%
    mutate(across(all_of(nutrient_cols), ~ ifelse(is.na(.x), median(.x, na.rm = TRUE), .x))) %>% ungroup()
  imputed <- imputed %>% mutate(across(all_of(nutrient_cols), ~ ifelse(is.na(.x), median(.x, na.rm = TRUE), .x)))
  imputed$missingness <- miss_share
  readr::write_csv(imputed, "data/processed/food_panel_100g_imputed.csv")
  imputed
}

zscore <- function(x) {
  mu <- mean(x, na.rm=TRUE)
  sdv <- sd(x, na.rm=TRUE)
  if (is.na(sdv) || sdv == 0) return(rep(0, length(x)))
  (x - mu)/sdv
}

build_projection <- function(imputed_tbl) {
  nutrient_cols <- setdiff(names(imputed_tbl), c("fdc_id","description","data_type","food_category","missingness"))
  if (length(nutrient_cols) == 0) stop("No nutrient columns")
  
  X <- imputed_tbl %>% select(all_of(nutrient_cols)) %>% as.matrix()
  Xz <- apply(X, 2, zscore)
  Xz[is.na(Xz)] <- 0
  
  Xsp <- Matrix(Xz, sparse = FALSE)
  norms <- sqrt(rowSums(Xsp^2))
  K <- Xsp %*% t(Xsp)
  denom <- tcrossprod(norms)
  S <- as.matrix(K / pmax(denom, 1e-8))
  diag(S) <- 0
  
  keep <- matrix(FALSE, nrow(S), ncol(S))
  keep <- keep | (S >= SIM_THRESHOLD)
  for (i in seq_len(nrow(S))) {
    idx <- order(S[i,], decreasing = TRUE)[seq_len(min(PROJECTION_TOPK, ncol(S)))]
    keep[i, idx] <- TRUE
  }
  keep <- keep | t(keep)
  
  S_filt <- S
  S_filt[!keep] <- 0
  g <- igraph::graph_from_adjacency_matrix(S_filt, mode = "undirected", weighted = TRUE, diag = FALSE)
  
  if (igraph::gsize(g) == 0 && nrow(S) > 1) {
    message("Empty graph, retrying with lower threshold")
    keep2 <- matrix(FALSE, nrow(S), ncol(S))
    keep2 <- keep2 | (S >= 0.3)
    for (i in seq_len(nrow(S))) {
      idx <- order(S[i,], decreasing = TRUE)[seq_len(min(15, ncol(S)))]
      keep2[i, idx] <- TRUE
    }
    keep2 <- keep2 | t(keep2)
    S_filt2 <- S
    S_filt2[!keep2] <- 0
    g <- igraph::graph_from_adjacency_matrix(S_filt2, mode = "undirected", weighted = TRUE, diag = FALSE)
  }
  
  V(g)$name <- imputed_tbl$description
  V(g)$fdc_id <- imputed_tbl$fdc_id
  V(g)$data_type <- imputed_tbl$data_type
  V(g)$food_category <- imputed_tbl$food_category
  V(g)$missingness <- imputed_tbl$missingness
  g
}

compute_and_save_metrics <- function(g) {
  global <- tibble(
    n_nodes = igraph::gorder(g),
    n_edges = igraph::gsize(g),
    density = igraph::edge_density(g),
    avg_degree = mean(igraph::degree(g)),
    avg_strength = mean(igraph::strength(g, weights = E(g)$weight)),
    transitivity = igraph::transitivity(g, type = "average"),
    assort_by_category = igraph::assortativity_nominal(g, factor(as.integer(as.factor(V(g)$food_category))), directed = FALSE)
  )
  readr::write_csv(global, "outputs/tables/global_metrics.csv")
  
  lc <- igraph::cluster_louvain(g, weights = E(g)$weight)
  memb <- igraph::membership(lc)
  
  node_tbl <- tibble(
    fdc_id = V(g)$fdc_id,
    food = V(g)$name,
    data_type = V(g)$data_type,
    food_category = V(g)$food_category,
    missingness = V(g)$missingness,
    degree = igraph::degree(g),
    strength = igraph::strength(g, weights = E(g)$weight),
    community = memb
  )
  
  node_tbl$betweenness <- igraph::betweenness(g, weights = 1/E(g)$weight, normalized = TRUE)
  node_tbl$closeness_harm <- igraph::closeness(g, weights = 1/E(g)$weight, normalized = TRUE, mode = "all")
  node_tbl$eigenvector <- igraph::eigen_centrality(g, weights = E(g)$weight)$vector
  node_tbl$pagerank <- igraph::page_rank(g, weights = E(g)$weight)$vector
  node_tbl$kcore <- igraph::coreness(g)
  participation <- function(g, membership) {
    A <- igraph::as_adjacency_matrix(g, attr = "weight", sparse = TRUE)
    k_i <- Matrix::rowSums(A)
    P <- rep(NA_real_, igraph::gorder(g))
    for (i in seq_len(igraph::gorder(g))) {
      if (k_i[i] == 0) { P[i] <- 0; next }
      frac2 <- 0
      for (s in unique(membership)) {
        nodes_s <- which(membership == s)
        k_is <- sum(A[i, nodes_s])
        frac2 <- frac2 + (k_is / k_i[i])^2
      }
      P[i] <- 1 - frac2
    }
    P
  }
  node_tbl$participation <- participation(g, memb)
  
  readr::write_csv(node_tbl, "outputs/tables/node_metrics.csv")
  
  top_central <- node_tbl %>% arrange(desc(eigenvector)) %>% slice_head(n=50)
  top_bridges <- node_tbl %>% arrange(desc(participation)) %>% slice_head(n=50)
  readr::write_csv(top_central, "outputs/tables/top_central_foods.csv")
  readr::write_csv(top_bridges, "outputs/tables/top_bridge_foods.csv")
  
  comm_tbl <- node_tbl %>% count(community, food_category, sort = TRUE)
  readr::write_csv(comm_tbl, "outputs/tables/community_composition.csv")
  
  list(global=global, node=node_tbl, communities=comm_tbl, louvain=lc)
}

plot_degree_distribution <- function(g) {
  deg <- igraph::degree(g)
  p <- tibble(degree = deg) %>%
    ggplot(aes(degree)) +
    geom_histogram(bins = 50) +
    labs(title = "Degree distribution", x = "Degree", y = "Count") +
    theme_minimal(base_size = 12)
  ggsave("outputs/figures/degree_distribution.png", p, width = 7, height = 5, dpi = 150)
}

plot_network_overview <- function(g, lc) {
  set.seed(42)
  tg <- tidygraph::as_tbl_graph(g)
  memb <- try(igraph::membership(lc), silent = TRUE)
  if (inherits(memb, "try-error") || length(memb) != igraph::gorder(g)) {
    memb <- rep(NA_integer_, igraph::gorder(g))
  }
  tg <- tg %>% mutate(community = ifelse(is.na(memb), "All", paste0("C", memb)), 
                      deg = tidygraph::centrality_degree())
  p <- ggraph::ggraph(tg, layout = "fr")
  if (igraph::gsize(g) > 0) p <- p + ggraph::geom_edge_link(alpha = 0.2, show.legend = FALSE)
  p <- p + ggraph::geom_node_point(aes(size = deg, shape = data_type), alpha = 0.75) +
    ggraph::theme_graph(base_size = 10) + labs(title = "Food Network")
  uniq_com <- unique(tg$community)
  if (length(uniq_com) > 1 && !all(is.na(uniq_com))) p <- p + ggraph::facet_wrap(~ community)
  ggsave("outputs/figures/network_facets.png", p, width = 12, height = 8, dpi = 150)
}

run_pipeline <- function() {
  if (USE_FDC_API) {
    test_ok <- TRUE
    test_res <- try(httr::GET("https://api.nal.usda.gov/fdc/v1/foods/list",
                              query = list(api_key = Sys.getenv("FDC_API_KEY"), pageSize = 1),
                              httr::timeout(HTTR_TIMEOUT_SECS)), silent = TRUE)
    if (inherits(test_res, "try-error")) test_ok <- FALSE else if (httr::status_code(test_res) >= 400) test_ok <- FALSE
    if (!test_ok) USE_FDC_API <<- FALSE
  }
  
  if (USE_FDC_API) {
    foods_list <- fdc_api_fetch_foods(data_types = c("Foundation","SR Legacy"), pages = API_PAGES, pageSize = API_PAGE_SIZE)
    details <- fdc_api_fetch_foods_details(foods_list$fdcId, chunk = DETAILS_CHUNK)
    tbls <- api_details_to_tables(details)
  } else {
    path <- maybe_download_bulk()
    if (file.info(path)$isdir) {
      unzip_dir <- path
    } else {
      unzip_dir <- unzip_bulk_if_needed(path)
    }
    tbls <- load_fdc_bulk(unzip_dir)
  }
  
  imputed <- standardize_panel(tbls$food, tbls$food_nutrient, tbls$nutrient, tbls$food_category)
  g <- build_projection(imputed)
  
  mts <- compute_and_save_metrics(g)
  plot_degree_distribution(g)
  plot_network_overview(g, mts$louvain)
  
  saveRDS(g, file = "data/processed/food_food_graph.rds")
}

RUN_ON_SOURCE <- TRUE
if (RUN_ON_SOURCE) run_pipeline()
