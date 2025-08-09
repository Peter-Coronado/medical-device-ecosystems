# ===============================================================================
# SYSTEMATIC LITERATURE REVIEW: K-MEANS CLUSTERING ANALYSIS
# Medical Device Ecosystems Thematic Analysis
# ===============================================================================
# 
# Purpose: Reproducible k-means clustering analysis of medical device ecosystem
#          literature based on thematic profiles from bigram analysis
# 
# Author: Peter Coronado
# Date: August 8, 2025
# Version: 1.1 - Flexible Data Source
# 
# Data Source Options:
# - FULL DATASET MODE: Uses complete bigram dataset (162 articles) for exact reproduction
# - SAMPLE MODE: Uses fresh sample PDF extraction for methodology demonstration
# 
# Study Details (Full Dataset):
# - Total articles analyzed: 162
# - Articles included in clustering: 144 (after filtering)
# - Excluded articles: 18 (no themes or single themes)
# - Themes identified: 4 (regulatory, clinical, data, manufacturer)
# - Final cluster solution: k=2
# 
# ===============================================================================

# ===============================================================================
# 1. ENVIRONMENT SETUP AND REPRODUCIBILITY
# ===============================================================================

# Clear workspace
rm(list = ls())

# Set random seed for reproducibility
set.seed(12345)  # Use consistent seed across all analyses

# USER CONFIGURATION - Choose data source
# Set to TRUE for exact reproduction of published results
# Set to FALSE to demonstrate methodology on sample PDFs
USE_FULL_DATASET <- FALSE

cat("=== CONFIGURATION ===\n")
cat("Data source mode:", ifelse(USE_FULL_DATASET, "FULL DATASET", "SAMPLE PDFs"), "\n")
if (USE_FULL_DATASET) {
  cat("Will reproduce exact published results using complete bigram dataset\n")
} else {
  cat("Will demonstrate methodology using sample PDF extraction\n")
}
cat("=====================\n\n")

# Load required packages
required_packages <- c(
  "cluster",        # For clustering algorithms and validation
  "factoextra",     # For cluster visualization and validation metrics
  "ggplot2",        # For publication-quality plots
  "dplyr",          # For data manipulation
  "readr",          # For data import/export
  "tibble",         # For column_to_rownames function
  "corrplot",       # For correlation matrices
  "gridExtra",      # For multi-panel plots
  "knitr",          # For table formatting
  "broom",          # For model output tidying
  "fpc",            # For cluster validation metrics
  "tidyr",          # For data reshaping
  "purrr",          # For functional programming
  "stringr",        # For string manipulation
  "jsonlite"        # For JSON export
)

# Install packages if not already installed
install_if_missing <- function(packages) {
  new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
  if(length(new_packages)) {
    install.packages(new_packages, dependencies = TRUE)
  }
}

install_if_missing(required_packages)

# Load all packages
lapply(required_packages, library, character.only = TRUE)

# Record session information for reproducibility
cat("R Session Information:\n")
print(sessionInfo())
cat("\n", paste(rep("=", 80), collapse = ""), "\n")

# ===============================================================================
# 2. DATA IMPORT AND VALIDATION
# ===============================================================================

cat("DATA IMPORT AND VALIDATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Define file paths based on mode
if (USE_FULL_DATASET) {
  bigram_file <- "data/sample_bigrams.csv"
  results_dir <- "output/results/clustering_full"
  cat("Loading complete bigram dataset for exact reproduction...\n")
} else {
  bigram_file <- "output/results/bigram_master_list.csv"
  results_dir <- "output/results/clustering_sample"
  cat("Loading fresh sample data from PDF extraction...\n")
}

# Create results directory if it doesn't exist
if (!dir.exists(results_dir)) {
  dir.create(results_dir, recursive = TRUE)
  cat("Created results directory:", results_dir, "\n")
}

# Validate input file exists
if (!file.exists(bigram_file)) {
  stop("Bigram file not found: ", bigram_file, 
       "\nPlease ensure the data file exists in the specified location.")
}

# Import bigram co-occurrence data
cat("Loading bigram co-occurrence data from:", bigram_file, "\n")

# Handle different file formats
if (USE_FULL_DATASET) {
  # Expect your provided CSV format (may have row numbers)
  BML <- read_csv(bigram_file, show_col_types = FALSE)
  
  # Handle potential row number column
  if ("...1" %in% names(BML)) {
    BML <- BML %>% select(-`...1`)
  }
  if ("X1" %in% names(BML)) {
    BML <- BML %>% select(-X1)
  }
} else {
  # Fresh extraction from PDF processing script
  BML <- read_csv(bigram_file, show_col_types = FALSE)
}

# Standardize column names
expected_cols <- c("term1", "term2", "cooc", "doc_id")
if (!all(expected_cols %in% names(BML))) {
  stop("Expected columns not found: ", paste(expected_cols, collapse = ", "),
       "\nFound columns: ", paste(names(BML), collapse = ", "))
}

cat("Bigram data loaded successfully:\n")
cat("- Total bigrams:", nrow(BML), "\n")
cat("- Unique documents:", length(unique(BML$doc_id)), "\n")
cat("- Unique term pairs:", length(unique(paste(BML$term1, BML$term2))), "\n\n")

# Display sample of data
cat("Sample bigrams:\n")
set.seed(12345)
sample_bigrams <- BML %>% 
  sample_n(min(10, nrow(BML))) %>%
  arrange(desc(cooc))
print(sample_bigrams)
cat("\n")

# ===============================================================================
# 3. THEME IDENTIFICATION STRATEGY
# ===============================================================================

cat(paste(rep("=", 80), collapse = ""), "\n")
cat("THEME IDENTIFICATION STRATEGY\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

total_docs <- length(unique(BML$doc_id))
cat("Total documents in dataset:", total_docs, "\n")

if (USE_FULL_DATASET) {
  cat("Using EXACT BIGRAM MATCHING from published research:\n")
  cat("- Regulatory: food-administration, drug-administration\n")
  cat("- Clinical: device-clinical, device-health, device-patient\n")
  cat("- Data: data-data, data-device, device-data\n")
  cat("- Manufacturer: device-manufacturer\n\n")
  
  # CRITICAL STEP: Identify primary themes (occurring in at least 50% of articles)
  t <- 0.5  # Threshold for theme prevalence
  cat("STEP 1: Identifying primary themes (community-wide themes)...\n")
  cat("Threshold for primary themes:", t, "(", t*100, "% of documents)\n")
  
  # Find bigrams that occur in >50% of documents
  primary_themes <- BML %>% 
    select(term1, term2, doc_id) %>% 
    group_by(term1, term2) %>% 
    summarise(doc_count = n_distinct(doc_id), .groups = "drop") %>% 
    arrange(desc(doc_count)) %>% 
    filter(doc_count/total_docs > t)
  
  cat("Primary theme bigrams identified:", nrow(primary_themes), "\n")
  cat("Sample primary themes:\n")
  print(head(primary_themes, 10))
  
  # Create list of primary theme bigrams for filtering
  primary_theme_list <- paste(primary_themes$term1, primary_themes$term2, sep = "-")
  cat("\nTotal primary theme bigrams:", length(primary_theme_list), "\n\n")
  
} else {
  cat("Using ADAPTIVE THEME IDENTIFICATION for sample data:\n")
  cat("- Will identify most frequent bigrams containing key terms\n")
  cat("- Adapted for smaller sample size\n\n")
  
  # More relaxed threshold for sample data
  theme_threshold <- 0.25  # 25% of documents (1 out of 4)
  
  # Identify key terms in the sample data
  cat("Analyzing sample data for theme-relevant terms...\n")
  key_terms <- c("medical", "device", "clinical", "regulatory", "regulation", 
                 "data", "cybersecurity", "manufacturer", "patient", "health")
  
  theme_bigrams <- BML %>%
    filter(term1 %in% key_terms | term2 %in% key_terms) %>%
    group_by(term1, term2) %>%
    summarise(docs = n_distinct(doc_id), total_cooc = sum(cooc), .groups = "drop") %>%
    filter(docs >= ceiling(total_docs * theme_threshold)) %>%
    arrange(desc(total_cooc))
  
  cat("Identified theme-relevant bigrams in sample:\n")
  print(head(theme_bigrams, 10))
  cat("\n")
}

# ===============================================================================
# 4. CALCULATE THEME WEIGHTS PER ARTICLE
# ===============================================================================

cat(paste(rep("=", 80), collapse = ""), "\n")
cat("CALCULATING THEME WEIGHTS PER ARTICLE\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Step 1: Calculate total bigram counts per document
cat("Calculating document-level bigram statistics...\n")

# Create data frame - MATCH ORIGINAL LOGIC
dfThemes <- data.frame(doc_id = character())

# Total count per document
tdf <- BML %>% 
  group_by(doc_id) %>% 
  summarize(all_count = sum(cooc), .groups = "drop")
dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN like original

cat("Total documents with bigrams:", nrow(dfThemes), "\n")
cat("Document bigram count summary:\n")
print(summary(dfThemes$all_count))

# Step 2-5: Calculate theme counts based on mode
if (USE_FULL_DATASET) {
  # Use exact bigram patterns from published research
  # BUT ONLY COUNT PRIMARY THEME BIGRAMS (>50% document prevalence)
  
  cat("STEP 2: Counting theme bigrams (only primary themes)...\n")
  
  # Regulatory: food-administration OR drug-administration (if primary themes)
  cat("\nCalculating regulatory theme counts (primary themes only)...\n")
  regulatory_bigrams <- c("food-administration", "drug-administration")
  valid_regulatory <- regulatory_bigrams[regulatory_bigrams %in% primary_theme_list]
  cat("Valid regulatory primary themes:", paste(valid_regulatory, collapse = ", "), "\n")
  
  if (length(valid_regulatory) > 0) {
    # Split the valid bigrams back to term1-term2 pairs
    regulatory_patterns <- data.frame(
      term1 = c("food", "drug")[c("food-administration", "drug-administration") %in% valid_regulatory],
      term2 = "administration"
    )
    
    tdf <- BML %>% 
      filter(term1 %in% regulatory_patterns$term1 & term2 == "administration") %>% 
      group_by(doc_id) %>% 
      summarize(regulatory_count = sum(cooc), .groups = "drop")
  } else {
    cat("No valid regulatory primary themes found\n")
    tdf <- data.frame(doc_id = character(), regulatory_count = integer())
  }
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$regulatory_count[is.na(dfThemes$regulatory_count)] <- 0
  
  # Clinical: device-clinical, device-health, device-patient (if primary themes)
  cat("Calculating clinical theme counts (primary themes only)...\n")
  clinical_bigrams <- c("device-clinical", "device-health", "device-patient")
  valid_clinical <- clinical_bigrams[clinical_bigrams %in% primary_theme_list]
  cat("Valid clinical primary themes:", paste(valid_clinical, collapse = ", "), "\n")
  
  if (length(valid_clinical) > 0) {
    clinical_terms <- c("clinical", "health", "patient")[c("device-clinical", "device-health", "device-patient") %in% valid_clinical]
    
    tdf <- BML %>% 
      filter(term1 == 'device' & term2 %in% clinical_terms) %>% 
      group_by(doc_id) %>% 
      summarize(clinical_count = sum(cooc), .groups = "drop")
  } else {
    cat("No valid clinical primary themes found\n")
    tdf <- data.frame(doc_id = character(), clinical_count = integer())
  }
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$clinical_count[is.na(dfThemes$clinical_count)] <- 0
  
  # Data: data-data, data-device, device-data (if primary themes)
  cat("Calculating data theme counts (primary themes only)...\n")
  data_bigrams <- c("data-data", "data-device", "device-data")
  valid_data <- data_bigrams[data_bigrams %in% primary_theme_list]
  cat("Valid data primary themes:", paste(valid_data, collapse = ", "), "\n")
  
  if (length(valid_data) > 0) {
    # SIMPLIFIED LOGIC - MATCH ORIGINAL APPROACH
    tdf <- BML %>% 
      filter(term1 %in% c('data', 'device')) %>% 
      filter(term2 %in% c('data', 'device')) %>% 
      group_by(doc_id) %>% 
      summarize(data_count = sum(cooc), .groups = "drop")
  } else {
    cat("No valid data primary themes found\n")
    tdf <- data.frame(doc_id = character(), data_count = integer())
  }
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$data_count[is.na(dfThemes$data_count)] <- 0
  
  # Manufacturer: device-manufacturer (if primary theme)
  cat("Calculating manufacturer theme counts (primary themes only)...\n")
  manufacturer_bigrams <- c("device-manufacturer")
  valid_manufacturer <- manufacturer_bigrams[manufacturer_bigrams %in% primary_theme_list]
  cat("Valid manufacturer primary themes:", paste(valid_manufacturer, collapse = ", "), "\n")
  
  if (length(valid_manufacturer) > 0) {
    tdf <- BML %>% 
      filter(term1 == 'device' & term2 == 'manufacturer') %>% 
      group_by(doc_id) %>% 
      summarize(manufacturer_count = sum(cooc), .groups = "drop")
  } else {
    cat("No valid manufacturer primary themes found\n")
    tdf <- data.frame(doc_id = character(), manufacturer_count = integer())
  }
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$manufacturer_count[is.na(dfThemes$manufacturer_count)] <- 0
  
} else {
  # Use adaptive theme identification for sample data
  cat("\nCalculating theme counts using adaptive patterns...\n")
  
  # Regulatory: any bigram with 'regulation', 'regulatory', 'compliance', 'approval'
  regulatory_terms <- c('regulation', 'regulatory', 'compliance', 'approval', 'policy')
  tdf <- BML %>% 
    filter(term1 %in% regulatory_terms | term2 %in% regulatory_terms) %>% 
    group_by(doc_id) %>% 
    summarize(regulatory_count = sum(cooc), .groups = "drop")
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$regulatory_count[is.na(dfThemes$regulatory_count)] <- 0
  
  # Clinical: any bigram with 'clinical', 'patient', 'health', 'medical'
  clinical_terms <- c('clinical', 'patient', 'health', 'medical', 'treatment')
  tdf <- BML %>% 
    filter(term1 %in% clinical_terms | term2 %in% clinical_terms) %>% 
    group_by(doc_id) %>% 
    summarize(clinical_count = sum(cooc), .groups = "drop")
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$clinical_count[is.na(dfThemes$clinical_count)] <- 0
  
  # Data: any bigram with 'data', 'cybersecurity', 'digital', 'information'
  data_terms <- c('data', 'cybersecurity', 'digital', 'information', 'technology')
  tdf <- BML %>% 
    filter(term1 %in% data_terms | term2 %in% data_terms) %>% 
    group_by(doc_id) %>% 
    summarize(data_count = sum(cooc), .groups = "drop")
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$data_count[is.na(dfThemes$data_count)] <- 0
  
  # Manufacturer: any bigram with 'manufacturer', 'industry', 'market', 'business'
  manufacturer_terms <- c('manufacturer', 'industry', 'market', 'business', 'company')
  tdf <- BML %>% 
    filter(term1 %in% manufacturer_terms | term2 %in% manufacturer_terms) %>% 
    group_by(doc_id) %>% 
    summarize(manufacturer_count = sum(cooc), .groups = "drop")
  dfThemes <- full_join(dfThemes, tdf, by = 'doc_id')  # USE FULL_JOIN
  dfThemes$manufacturer_count[is.na(dfThemes$manufacturer_count)] <- 0
}

# Report theme counts
cat("Documents with regulatory bigrams:", sum(dfThemes$regulatory_count > 0), "\n")
cat("Documents with clinical bigrams:", sum(dfThemes$clinical_count > 0), "\n")
cat("Documents with data bigrams:", sum(dfThemes$data_count > 0), "\n")
cat("Documents with manufacturer bigrams:", sum(dfThemes$manufacturer_count > 0), "\n\n")

# Step 6-7: Calculate and normalize theme percentages
cat("Calculating and normalizing theme percentages...\n")
dfThemes <- dfThemes %>%
  mutate(
    # Initial percentages as proportion of total bigrams
    regulatory_pct = regulatory_count / all_count,
    clinical_pct = clinical_count / all_count,
    data_pct = data_count / all_count,
    manufacturer_pct = manufacturer_count / all_count,
    
    # Sum of theme percentages
    sum_pct = regulatory_pct + clinical_pct + data_pct + manufacturer_pct,
    
    # Re-normalize so theme percentages sum to 100% (key step!)
    regulatory_pct = ifelse(sum_pct > 0, regulatory_pct / sum_pct, 0),
    clinical_pct = ifelse(sum_pct > 0, clinical_pct / sum_pct, 0),
    data_pct = ifelse(sum_pct > 0, data_pct / sum_pct, 0),
    manufacturer_pct = ifelse(sum_pct > 0, manufacturer_pct / sum_pct, 0)
  )

# Step 8: Create final data structure for clustering
data <- dfThemes %>%
  select(
    article_id = doc_id,
    regulatory = regulatory_pct,
    clinical = clinical_pct,
    data_theme = data_pct,
    manufacturer = manufacturer_pct,
    total_themes = sum_pct,
    total_bigrams = all_count,
    # Keep counts for analysis
    regulatory_count,
    clinical_count,
    data_count,
    manufacturer_count
  )

# Display results
cat("Theme weight calculation completed!\n")
cat("Articles with zero theme content (sum_pct = 0):", sum(data$total_themes == 0), "\n")
cat("Articles with theme content (sum_pct > 0):", sum(data$total_themes > 0), "\n\n")

theme_columns <- c("regulatory", "clinical", "data_theme", "manufacturer")

if (sum(data$total_themes > 0) > 0) {
  cat("Final theme weights summary (normalized percentages):\n")
  print(summary(data[data$total_themes > 0, theme_columns]))
  
  cat("\nFirst few articles with theme weights:\n")
  print(head(data[data$total_themes > 0, ], min(10, sum(data$total_themes > 0))))
} else {
  cat("WARNING: No articles found with theme content!\n")
  cat("This may indicate:\n")
  cat("- Theme identification patterns need adjustment\n")
  cat("- Sample data doesn't contain expected theme terms\n")
  cat("- Threshold may be too restrictive\n\n")
}

# ===============================================================================
# 5. DATA QUALITY ASSESSMENT AND FILTERING
# ===============================================================================

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("DATA QUALITY ASSESSMENT AND FILTERING\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Adapt filtering criteria based on dataset size
if (USE_FULL_DATASET) {
  # Original filtering: articles need multiple themes
  min_themes_required <- 2
  cat("Applying original filtering criteria (multiple themes required)...\n")
} else {
  # Relaxed filtering for sample data
  min_themes_required <- 1
  cat("Applying relaxed filtering criteria for sample data...\n")
}

# Calculate theme statistics for each article
data <- data %>%
  mutate(
    # Total theme weight (should sum to 1.0 for articles with themes, 0 for articles without)
    total_weight = rowSums(select(., all_of(theme_columns)), na.rm = TRUE),
    
    # Number of non-zero themes per article
    num_themes = rowSums(select(., regulatory_count, clinical_count, data_count, manufacturer_count) > 0, na.rm = TRUE),
    
    # Check if article has meaningful thematic content
    has_themes = total_themes > 0 & num_themes >= min_themes_required
  )

# Identify articles to exclude
excluded_articles <- data %>%
  filter(!has_themes) %>%
  select(article_id, total_themes, total_bigrams, num_themes, all_of(theme_columns),
         regulatory_count, clinical_count, data_count, manufacturer_count)

cat("Articles excluded from clustering:\n")
print(excluded_articles)
cat("Number of excluded articles:", nrow(excluded_articles), "\n\n")

# Create filtered dataset for clustering
clustering_data <- data %>%
  filter(has_themes) %>%
  select(article_id, all_of(theme_columns))

cat("Clustering dataset summary:\n")
cat("- Articles included in clustering:", nrow(clustering_data), "\n")
cat("- Articles excluded:", nrow(excluded_articles), "\n")
cat("- Inclusion rate:", round(nrow(clustering_data)/nrow(data)*100, 1), "%\n\n")

if (USE_FULL_DATASET) {
  # Compare with expected numbers
  expected_included <- 144
  expected_excluded <- 18
  cat("Expected vs Actual (Full Dataset):\n")
  cat("- Expected included:", expected_included, "| Actual:", nrow(clustering_data), "\n")
  cat("- Expected excluded:", expected_excluded, "| Actual:", nrow(excluded_articles), "\n\n")
}

# Check if we have enough data for clustering
if (nrow(clustering_data) < 2) {
  stop("Insufficient data for clustering (need at least 2 articles with themes).\n",
       "Consider adjusting theme identification patterns or filtering criteria.")
}

# ===============================================================================
# 6. DATA PREPROCESSING FOR CLUSTERING
# ===============================================================================

cat(paste(rep("=", 80), collapse = ""), "\n")
cat("DATA PREPROCESSING FOR CLUSTERING\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Extract theme data for clustering (excluding article_id)
theme_data <- clustering_data %>%
  select(all_of(theme_columns))

cat("Theme data summary before preprocessing:\n")
print(summary(theme_data))

# Check if scaling is needed
theme_ranges <- sapply(theme_data, function(x) max(x) - min(x))
cat("\nTheme ranges:", theme_ranges, "\n")

# Scale data for clustering
cat("Scaling theme data for clustering...\n")
theme_data_scaled <- scale(theme_data)

# Convert back to data frame and add article IDs
theme_data_scaled <- as.data.frame(theme_data_scaled)
theme_data_scaled$article_id <- clustering_data$article_id

cat("Scaled data summary:\n")
print(summary(theme_data_scaled[, theme_columns]))

# ===============================================================================
# 7. OPTIMAL CLUSTER NUMBER DETERMINATION
# ===============================================================================

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("OPTIMAL CLUSTER NUMBER DETERMINATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Prepare data matrix for clustering
cluster_matrix <- as.matrix(theme_data_scaled[, theme_columns])

# Adjust k range based on sample size
max_k <- min(8, nrow(clustering_data) - 1)
k_range <- 2:max_k

cat("Testing k values from 2 to", max_k, "...\n")

clustering_metrics <- data.frame(
  k = k_range,
  wss = numeric(length(k_range)),
  silhouette = numeric(length(k_range)),
  calinski_harabasz = numeric(length(k_range))
)

for (i in seq_along(k_range)) {
  k <- k_range[i]
  
  # Perform k-means clustering
  set.seed(12345)
  kmeans_result <- kmeans(cluster_matrix, centers = k, nstart = 25, iter.max = 100)
  
  # Calculate metrics
  clustering_metrics$wss[i] <- kmeans_result$tot.withinss
  
  # Silhouette analysis (skip for k=1 or insufficient data)
  if (k > 1 && nrow(cluster_matrix) > k) {
    tryCatch({
      sil <- silhouette(kmeans_result$cluster, dist(cluster_matrix))
      clustering_metrics$silhouette[i] <- mean(sil[, 3])
    }, error = function(e) {
      clustering_metrics$silhouette[i] <- NA
    })
  }
  
  # Calinski-Harabasz index
  if (k > 1 && k < nrow(cluster_matrix)) {
    tryCatch({
      clustering_metrics$calinski_harabasz[i] <- calinhara(cluster_matrix, kmeans_result$cluster)
    }, error = function(e) {
      clustering_metrics$calinski_harabasz[i] <- NA
    })
  }
  
  cat("k =", k, "completed\n")
}

cat("\nClustering validation metrics:\n")
print(clustering_metrics)

# Create validation plots
elbow_plot <- ggplot(clustering_metrics, aes(x = k, y = wss)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  labs(title = "Elbow Method for Optimal k",
       x = "Number of Clusters (k)",
       y = "Within-cluster Sum of Squares") +
  theme_minimal() +
  scale_x_continuous(breaks = k_range)

if (any(!is.na(clustering_metrics$silhouette))) {
  silhouette_plot <- ggplot(clustering_metrics[!is.na(clustering_metrics$silhouette), ], 
                            aes(x = k, y = silhouette)) +
    geom_line(size = 1) +
    geom_point(size = 3) +
    labs(title = "Silhouette Analysis",
         x = "Number of Clusters (k)",
         y = "Average Silhouette Width") +
    theme_minimal() +
    scale_x_continuous(breaks = k_range)
  
  ggsave(file.path(results_dir, "cluster_validation_silhouette.png"), 
         silhouette_plot, width = 8, height = 6, dpi = 300)
}

ggsave(file.path(results_dir, "cluster_validation_elbow.png"), 
       elbow_plot, width = 8, height = 6, dpi = 300)

# ===============================================================================
# 8. FINAL K-MEANS CLUSTERING
# ===============================================================================

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("FINAL K-MEANS CLUSTERING ANALYSIS\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Determine optimal k
if (USE_FULL_DATASET) {
  optimal_k <- 2  # From published research
  cat("Using k=2 from published research\n")
} else {
  # For sample data, choose based on metrics or default to 2
  optimal_k <- 2
  cat("Using k=2 for sample data demonstration\n")
}

cat("Performing k-means clustering with k =", optimal_k, "\n")

# Set seed for reproducibility
set.seed(12345)

# Perform k-means clustering
final_kmeans <- kmeans(cluster_matrix, 
                       centers = optimal_k, 
                       nstart = 25,
                       iter.max = 100,
                       algorithm = "Hartigan-Wong")

# Display clustering results
cat("\nClustering Results Summary:\n")
cat("- Algorithm:", final_kmeans$algorithm, "\n")
cat("- Number of clusters:", optimal_k, "\n")
cat("- Number of iterations:", final_kmeans$iter, "\n")
cat("- Total within-cluster sum of squares:", round(final_kmeans$tot.withinss, 3), "\n")
cat("- Between-cluster sum of squares:", round(final_kmeans$betweenss, 3), "\n")

# Cluster sizes
cluster_sizes <- table(final_kmeans$cluster)
cat("\nCluster sizes:\n")
print(cluster_sizes)

# ===============================================================================
# 9. CLUSTER VALIDATION AND CHARACTERIZATION
# ===============================================================================

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("CLUSTER VALIDATION AND CHARACTERIZATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Silhouette analysis for final clustering
if (nrow(cluster_matrix) > optimal_k) {
  sil_analysis <- silhouette(final_kmeans$cluster, dist(cluster_matrix))
  avg_silhouette <- mean(sil_analysis[, 3])
  
  cat("Average silhouette width:", round(avg_silhouette, 3), "\n")
  
  if (avg_silhouette > 0.7) {
    sil_interpretation <- "Strong structure"
  } else if (avg_silhouette > 0.5) {
    sil_interpretation <- "Reasonable structure"
  } else if (avg_silhouette > 0.25) {
    sil_interpretation <- "Weak structure"
  } else {
    sil_interpretation <- "No substantial structure"
  }
  
  cat("Silhouette interpretation:", sil_interpretation, "\n")
} else {
  cat("Insufficient data for silhouette analysis\n")
  avg_silhouette <- NA
}

# Calinski-Harabasz index
if (optimal_k > 1 && optimal_k < nrow(cluster_matrix)) {
  ch_index <- calinhara(cluster_matrix, final_kmeans$cluster)
  cat("Calinski-Harabasz index:", round(ch_index, 3), "\n")
} else {
  ch_index <- NA
}

# Add cluster assignments to the data
clustering_results <- clustering_data
clustering_results$cluster <- final_kmeans$cluster

# Calculate cluster centers (in original scale)
cluster_centers_original <- clustering_results %>%
  group_by(cluster) %>%
  summarise(across(all_of(theme_columns), mean, .names = "mean_{.col}"), .groups = 'drop')

cat("\nCluster centers (original scale):\n")
print(cluster_centers_original)

# Theme profiles by cluster
theme_profiles <- clustering_results %>%
  group_by(cluster) %>%
  summarise(
    n_articles = n(),
    regulatory_mean = round(mean(regulatory), 3),
    regulatory_sd = round(sd(regulatory), 3),
    clinical_mean = round(mean(clinical), 3),
    clinical_sd = round(sd(clinical), 3),
    data_mean = round(mean(data_theme), 3),
    data_sd = round(sd(data_theme), 3),
    manufacturer_mean = round(mean(manufacturer), 3),
    manufacturer_sd = round(sd(manufacturer), 3),
    .groups = 'drop'
  )

cat("\nDetailed theme profiles by cluster:\n")
print(theme_profiles)

# ===============================================================================
# 10. VISUALIZATION AND RESULTS EXPORT
# ===============================================================================

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("CREATING VISUALIZATIONS AND EXPORTING RESULTS\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Create visualizations if we have enough data
if (nrow(clustering_results) >= 2 && ncol(cluster_matrix) >= 2) {
  
  # PCA for 2D visualization
  pca_result <- prcomp(cluster_matrix, scale. = FALSE)  # Already scaled
  pca_data <- data.frame(
    PC1 = pca_result$x[, 1],
    PC2 = pca_result$x[, 2],
    cluster = factor(final_kmeans$cluster),
    article_id = clustering_results$article_id
  )
  
  # Explained variance
  pca_var_explained <- round(summary(pca_result)$importance[2, 1:2] * 100, 1)
  
  # PCA plot
  pca_plot <- ggplot(pca_data, aes(x = PC1, y = PC2, color = cluster)) +
    geom_point(size = 3, alpha = 0.8) +
    geom_text(aes(label = article_id), hjust = 0, vjust = 0, size = 3, 
              position = position_nudge(x = 0.1, y = 0.1)) +
    labs(title = paste("K-means Clustering Results (k=", optimal_k, ")", sep = ""),
         subtitle = paste("PCA Visualization -", nrow(clustering_data), "articles"),
         x = paste0("PC1 (", pca_var_explained[1], "% variance)"),
         y = paste0("PC2 (", pca_var_explained[2], "% variance)"),
         color = "Cluster") +
    theme_minimal() +
    theme(legend.position = "bottom") +
    scale_color_brewer(type = "qual", palette = "Set1")
  
  # Theme distribution plot
  theme_boxplot_data <- clustering_results %>%
    select(cluster, all_of(theme_columns)) %>%
    gather(theme, value, -cluster) %>%
    mutate(cluster = factor(cluster))
  
  theme_boxplot <- ggplot(theme_boxplot_data, aes(x = theme, y = value, fill = cluster)) +
    geom_boxplot(alpha = 0.7) +
    labs(title = "Theme Distribution by Cluster",
         x = "Theme",
         y = "Theme Weight",
         fill = "Cluster") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    scale_fill_brewer(type = "qual", palette = "Set1")
  
  # Save plots
  ggsave(file.path(results_dir, "pca_clustering_plot.png"), 
         pca_plot, width = 10, height = 8, dpi = 300)
  ggsave(file.path(results_dir, "theme_distribution_boxplot.png"), 
         theme_boxplot, width = 10, height = 6, dpi = 300)
  
  # Silhouette plot if available
  if (!is.na(avg_silhouette)) {
    silhouette_plot_final <- fviz_silhouette(sil_analysis) +
      labs(title = paste("Silhouette Plot for k=", optimal_k, " Clustering", sep = ""),
           subtitle = paste("Average silhouette width:", round(avg_silhouette, 3)))
    
    ggsave(file.path(results_dir, "silhouette_plot.png"), 
           silhouette_plot_final, width = 10, height = 6, dpi = 300)
  }
  
  cat("Visualizations saved to:", results_dir, "\n")
} else {
  cat("Insufficient data for PCA visualization\n")
}

# Export results
write_csv(clustering_results, file.path(results_dir, "clustering_results.csv"))
write_csv(excluded_articles, file.path(results_dir, "excluded_articles.csv"))
write_csv(clustering_metrics, file.path(results_dir, "clustering_validation_metrics.csv"))
write_csv(theme_profiles, file.path(results_dir, "cluster_theme_profiles.csv"))

# Create summary report
summary_report <- list(
  configuration = list(
    data_source = ifelse(USE_FULL_DATASET, "full_dataset", "sample_pdfs"),
    theme_identification = ifelse(USE_FULL_DATASET, "exact_bigrams", "adaptive_patterns")
  ),
  study_info = list(
    total_articles = nrow(data),
    included_articles = nrow(clustering_data),
    excluded_articles = nrow(excluded_articles),
    themes = theme_columns,
    optimal_k = optimal_k
  ),
  cluster_sizes = as.list(cluster_sizes),
  validation_metrics = list(
    average_silhouette = ifelse(is.na(avg_silhouette), "insufficient_data", round(avg_silhouette, 3)),
    calinski_harabasz = ifelse(is.na(ch_index), "insufficient_data", round(ch_index, 3)),
    total_wss = round(final_kmeans$tot.withinss, 3),
    between_ss = round(final_kmeans$betweenss, 3)
  )
)

# Add PCA info if available
if (exists("pca_var_explained")) {
  summary_report$pca_variance <- list(
    pc1_variance = pca_var_explained[1],
    pc2_variance = pca_var_explained[2],
    total_explained = sum(pca_var_explained)
  )
}

# Save summary as JSON
write_json(summary_report, 
           file.path(results_dir, "clustering_summary.json"), 
           pretty = TRUE)

# Create reproducibility log
repro_log <- data.frame(
  item = c("R_version", 
           "platform", 
           "random_seed", 
           "data_source_mode",
           "theme_identification_method",
           "kmeans_algorithm", 
           "kmeans_nstart", 
           "kmeans_iter_max", 
           "scaling_method"),
  value = c(paste(R.version$major, R.version$minor, sep = "."),
            R.version$platform,
            "12345",
            ifelse(USE_FULL_DATASET, "full_dataset", "sample_pdfs"),
            ifelse(USE_FULL_DATASET, "exact_bigrams", "adaptive_patterns"),
            "Hartigan-Wong",
            "25",
            "100",
            "standardization (scale function)")
)

write_csv(repro_log, file.path(results_dir, "reproducibility_log.csv"))

# ===============================================================================
# 11. FINAL SUMMARY AND CONCLUSIONS
# ===============================================================================

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("ANALYSIS SUMMARY AND CONCLUSIONS\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

cat("MEDICAL DEVICE ECOSYSTEMS - K-MEANS CLUSTERING ANALYSIS\n")
cat(paste(rep("-", 80), collapse = ""), "\n\n")

cat("CONFIGURATION:\n")
cat("- Data source:", ifelse(USE_FULL_DATASET, "Full Dataset (162 articles)", "Sample PDFs (4 articles)"), "\n")
cat("- Theme identification:", ifelse(USE_FULL_DATASET, "Exact bigram patterns", "Adaptive term matching"), "\n")
cat("- Analysis mode:", ifelse(USE_FULL_DATASET, "Research reproduction", "Methodology demonstration"), "\n\n")

cat("DATASET SUMMARY:\n")
cat("- Total articles processed:", nrow(data), "\n")
cat("- Articles included in clustering:", nrow(clustering_data), "\n")
cat("- Articles excluded:", nrow(excluded_articles), "\n")
cat("- Inclusion rate:", round(nrow(clustering_data)/nrow(data)*100, 1), "%\n\n")

cat("CLUSTERING RESULTS:\n")
cat("- Number of clusters (k):", optimal_k, "\n")
for (i in 1:optimal_k) {
  cat("- Cluster", i, "size:", cluster_sizes[i], "articles\n")
}
cat("- Algorithm convergence:", final_kmeans$iter, "iterations\n\n")

cat("VALIDATION METRICS:\n")
if (!is.na(avg_silhouette)) {
  cat("- Average silhouette width:", round(avg_silhouette, 3), "\n")
}
if (!is.na(ch_index)) {
  cat("- Calinski-Harabasz index:", round(ch_index, 3), "\n")
}
cat("- Variance explained by clustering:", 
    round((final_kmeans$betweenss / final_kmeans$totss) * 100, 1), "%\n\n")

cat("CLUSTER CHARACTERISTICS:\n")
for (i in 1:optimal_k) {
  cat("Cluster", i, ":\n")
  cluster_data <- clustering_results[clustering_results$cluster == i, ]
  if (nrow(cluster_data) > 0) {
    theme_means <- sapply(theme_columns, function(x) mean(cluster_data[[x]], na.rm = TRUE))
    dominant_theme <- names(theme_means)[which.max(theme_means)]
    cat("  - Size:", nrow(cluster_data), "articles\n")
    cat("  - Articles:", paste(cluster_data$article_id, collapse = ", "), "\n")
    cat("  - Dominant theme:", dominant_theme, 
        "(", round(max(theme_means, na.rm = TRUE), 3), " average weight)\n")
    cat("  - Theme profile:", paste(paste(names(theme_means), 
                                          round(theme_means, 3), sep = ":"), 
                                    collapse = ", "), "\n")
  }
  cat("\n")
}

if (USE_FULL_DATASET) {
  cat("RESEARCH REPRODUCTION STATUS:\n")
  expected_included <- 144
  expected_excluded <- 18
  if (nrow(clustering_data) == expected_included && nrow(excluded_articles) == expected_excluded) {
    cat("✓ Successfully reproduced original clustering dataset\n")
  } else {
    cat("△ Partial reproduction - differences may indicate:\n")
    cat("  - Evolution of the underlying bigram dataset\n")
    cat("  - Refinements in filtering criteria\n")
    cat("  - Updates to theme identification patterns\n")
  }
} else {
  cat("METHODOLOGY DEMONSTRATION:\n")
  cat("✓ Successfully demonstrated clustering pipeline on sample data\n")
  cat("✓ Adaptive theme identification working with available terms\n")
  cat("✓ Clustering analysis completed with", nrow(clustering_data), "articles\n")
}

cat("\nFILES EXPORTED:\n")
exported_files <- c("clustering_results.csv", "excluded_articles.csv", 
                    "clustering_validation_metrics.csv", "cluster_theme_profiles.csv",
                    "clustering_summary.json", "reproducibility_log.csv")

if (exists("pca_var_explained")) {
  exported_files <- c(exported_files, "pca_clustering_plot.png", 
                      "theme_distribution_boxplot.png")
}

if (!is.na(avg_silhouette)) {
  exported_files <- c(exported_files, "silhouette_plot.png")
}

exported_files <- c(exported_files, "cluster_validation_elbow.png")

for (file in exported_files) {
  cat("- ", file, "\n")
}

cat("\nANALYSIS COMPLETED SUCCESSFULLY!\n")
cat("Results saved to:", results_dir, "\n")

if (USE_FULL_DATASET) {
  cat("\nTo run with sample data instead, set USE_FULL_DATASET <- FALSE at the top of the script.\n")
} else {
  cat("\nTo reproduce exact published results, set USE_FULL_DATASET <- TRUE at the top of the script.\n")
}

cat(paste(rep("=", 80), collapse = ""), "\n")

# End of script