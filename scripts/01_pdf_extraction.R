# ===============================================================================
# SYSTEMATIC LITERATURE REVIEW: PDF TEXT EXTRACTION AND BIGRAM ANALYSIS
# Medical Device Ecosystems - Academic Literature Processing
# ===============================================================================
# 
# Purpose: Extract text from academic PDF documents and generate bigram 
#          co-occurrence data for systematic literature review analysis
# 
# Author: Peter Coronado
# Date: August 8, 2025
# Version: 1.0
# 
# Methodology:
# - Processes academic PDFs that have been manually prepared using k2pdfopt
# - Extracts text and performs NLP preprocessing (cleaning, lemmatization)
# - Focuses on nouns and adjectives for semantic content analysis
# - Generates bigram co-occurrence networks for thematic clustering
# 
# Input Requirements:
# - PDFs manually processed with k2pdfopt (single-column format)
# - Manual redaction of headers, footers, advertisements, references
# - Quality control to ensure >80% content extraction
# 
# Expected Outputs:
# - Bigram master list (BML) with term pairs and co-occurrence frequencies
# - Document traceability through systematic ID extraction
# - Processing statistics and quality metrics
# 
# ===============================================================================

# ===============================================================================
# 1. ENVIRONMENT SETUP AND REPRODUCIBILITY
# ===============================================================================

# Clear workspace
rm(list = ls())

# Set random seed for reproducibility (used in udpipe model loading)
set.seed(12345)

# Load required packages
required_packages <- c(
  "tidyverse",      # Data manipulation and visualization
  "pdftools",       # PDF text extraction
  "udpipe",         # NLP processing and lemmatization
  "tools"           # File path utilities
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
# 2. DIRECTORY SETUP AND VALIDATION
# ===============================================================================

cat("DIRECTORY SETUP AND VALIDATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Define directories based on new repository structure
input_dir <- "data/sample_pdfs"
output_dir <- "output/intermediate"
results_dir <- "output/results"

# Create output directories if they don't exist
dirs_to_create <- c(output_dir, results_dir)
for (dir in dirs_to_create) {
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE)
    cat("Created directory:", dir, "\n")
  }
}

# Validate input directory exists
if (!dir.exists(input_dir)) {
  stop("Input directory not found: ", input_dir, 
       "\nPlease ensure sample PDFs are in the correct location.")
}

cat("Directory validation completed successfully\n")
cat("Input directory:", input_dir, "\n")
cat("Output directory:", output_dir, "\n")
cat("Results directory:", results_dir, "\n\n")

# ===============================================================================
# 3. TEXT CLEANING AND PREPROCESSING FUNCTIONS
# ===============================================================================

cat("DEFINING TEXT PROCESSING FUNCTIONS\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Define comprehensive text cleaning function
clean_text <- function(text) {
  # Purpose: Clean extracted PDF text for NLP processing
  # Removes non-ASCII characters, numbers, excess whitespace
  # Optimized for academic literature preprocessing
  
  # Remove non-ASCII characters (handles encoding issues from PDF extraction)
  pattern <- "[^\u0001-\u007F]"
  text <- gsub(pattern, "", text)
  
  # Remove hyphen before the first letter of a word (optional - uncomment if needed)
  # This handles word breaks from PDF formatting
  # text <- gsub("\\b-([A-Za-z])", "\\1", text) 
  
  # Remove number sequences (focuses analysis on semantic content)
  # Academic papers contain many numbers that don't contribute to themes
  text <- gsub("[0-9]+", " ", text)
  
  # Normalize whitespace
  text <- gsub("\\s+", " ", text)           # Replace multiple spaces with single space
  text <- gsub("^\\s+|\\s+$", "", text)     # Trim leading and trailing spaces
  
  # Convert to lowercase for consistency
  text <- tolower(text)
  
  return(text)
}

# Function to extract document ID from filename
extract_doc_id <- function(filename) {
  # Purpose: Extract systematic document ID from PDF filename
  # Expected pattern: SOURCE_CODE + NUMBER (e.g., AC01, GS15, SC22, SD008)
  # Falls back to filename if pattern not found
  
  # Extract just the basename without path
  base_name <- basename(filename)
  
  # Look for pattern: two letters followed by 2-3 digits
  # Modify this pattern to match your naming convention
  docID_match <- regexpr('(AC|GS|SC|SD)\\d{2,3}', base_name)
  
  if(docID_match > 0) {
    # Extract the matched document ID
    docID <- substr(base_name, docID_match, 
                    docID_match + attr(docID_match, "match.length") - 1)
  } else {
    # Fallback: use filename without extension if pattern not found
    docID <- tools::file_path_sans_ext(base_name)
    warning(paste("Could not extract standard doc ID from", base_name, 
                  "- using filename. Consider renaming to SOURCE## format."))
  }
  
  return(docID)
}

cat("Text processing functions defined successfully\n\n")

# ===============================================================================
# 4. UDPIPE MODEL SETUP AND VALIDATION
# ===============================================================================

cat("UDPIPE MODEL SETUP\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Load English language model for lemmatization and POS tagging
cat("Loading English language model for udpipe...\n")

# Check if model already exists locally
model_path <- "data/english-ewt-ud-2.5-191206.udpipe"

if (file.exists(model_path)) {
  cat("Using existing udpipe model:", model_path, "\n")
  ud_model <- udpipe_load_model(model_path)
} else {
  cat("Downloading udpipe English model (this may take a few minutes)...\n")
  ud_model_info <- udpipe_download_model(language = "english", model_dir = "data")
  ud_model <- udpipe_load_model(ud_model_info$file_model)
  cat("Model downloaded and loaded successfully\n")
}

cat("udpipe model loaded and ready for processing\n\n")

# ===============================================================================
# 5. INPUT FILE DISCOVERY AND VALIDATION
# ===============================================================================

cat("INPUT FILE DISCOVERY AND VALIDATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Gather list of PDF files in the input directory
pdf_files <- Sys.glob(file.path(input_dir, "*.pdf"))

# Validate that PDFs were found
if(length(pdf_files) == 0) {
  stop("No PDF files found in: ", input_dir, 
       "\nPlease add sample PDF files to process.")
}

cat("PDF file discovery completed\n")
cat("Found", length(pdf_files), "PDF files to process:\n")

# Display file list with size information
for(i in seq_along(pdf_files)) {
  file_size <- file.size(pdf_files[i])
  file_size_mb <- round(file_size / (1024^2), 2)
  cat("  ", i, ". ", basename(pdf_files[i]), " (", file_size_mb, " MB)\n", sep = "")
}

cat("\nFile validation completed successfully\n\n")

# ===============================================================================
# 6. PDF PROCESSING AND TEXT EXTRACTION
# ===============================================================================

cat("PDF PROCESSING AND TEXT EXTRACTION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Initialize processing variables
start_time <- Sys.time()
processing_stats <- data.frame(
  doc_id = character(),
  filename = character(),
  text_length_raw = integer(),
  text_length_cleaned = integer(),
  processing_status = character(),
  stringsAsFactors = FALSE
)

# Initialize bigram master list (BML) data frame
BML <- data.frame(
  term1 = character(), 
  term2 = character(), 
  cooc = integer(), 
  doc_id = character(),
  stringsAsFactors = FALSE
)

cat("Processing", length(pdf_files), "PDF files...\n")
cat("Progress: ")

# Process each PDF file
for(i in seq_along(pdf_files)) {
  current_file <- pdf_files[i]
  cat(".")  # Progress indicator
  
  # Extract document ID from filename
  doc_id <- extract_doc_id(current_file)
  
  # Initialize processing stats for this document
  current_stats <- data.frame(
    doc_id = doc_id,
    filename = basename(current_file),
    text_length_raw = 0,
    text_length_cleaned = 0,
    processing_status = "failed",
    stringsAsFactors = FALSE
  )
  
  # Extract text from PDF with error handling
  tryCatch({
    # Read PDF text
    raw_text <- pdf_text(current_file)
    raw_text <- paste(raw_text, collapse = " ")
    current_stats$text_length_raw <- nchar(raw_text)
    
    # Clean the text
    cleaned_text <- clean_text(raw_text)
    current_stats$text_length_cleaned <- nchar(cleaned_text)
    
    # Quality control: skip if text is too short after cleaning
    if(nchar(cleaned_text) < 100) {
      current_stats$processing_status <- "too_short"
      warning(paste("Very short text extracted from", basename(current_file), 
                    "- skipping (", nchar(cleaned_text), " characters)"))
    } else {
      # Process with udpipe for tokenization and lemmatization
      anno_result <- udpipe_annotate(ud_model, x = cleaned_text)
      anno_df <- as.data.frame(anno_result)
      
      # Filter to keep only nouns and adjectives
      # These parts of speech carry the most semantic meaning for thematic analysis
      semantic_tokens <- anno_df %>% 
        filter(upos %in% c("NOUN", "ADJ"))
      
      # Generate co-occurrence bigrams with skipgram window of 2
      # This captures both adjacent and near-adjacent term relationships
      cooc_result <- cooccurrence(
        x = semantic_tokens$lemma, 
        relevant = semantic_tokens$upos %in% c("NOUN", "ADJ"), 
        skipgram = 2
      )
      
      # Convert to data frame and add document ID
      doc_bigrams <- data.frame(cooc_result) %>%
        select(term1, term2, cooc) %>%
        mutate(doc_id = doc_id) %>%
        # Filter out terms shorter than 3 characters (removes articles, short words)
        filter(nchar(term1) > 2 & nchar(term2) > 2) %>%
        # Remove any remaining empty terms
        filter(term1 != "" & term2 != "" & !is.na(term1) & !is.na(term2))
      
      # Add to master bigram list
      BML <- bind_rows(BML, doc_bigrams)
      
      current_stats$processing_status <- "success"
    }
    
  }, error = function(e) {
    current_stats$processing_status <- paste("error:", e$message)
    warning(paste("Could not process PDF:", basename(current_file), "-", e$message))
  })
  
  # Add current document stats to processing log
  processing_stats <- bind_rows(processing_stats, current_stats)
}

cat("\n")  # New line after progress dots

# ===============================================================================
# 7. POST-PROCESSING AND DATA CLEANING
# ===============================================================================

cat("\nPOST-PROCESSING AND DATA CLEANING\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Clean up any remaining formatting artifacts
cat("Cleaning bigram terms...\n")

# Remove leading hyphens that might remain from PDF formatting
BML$term1 <- gsub("^-+", "", BML$term1)
BML$term2 <- gsub("^-+", "", BML$term2)

# Remove trailing hyphens
BML$term1 <- gsub("-+$", "", BML$term1)
BML$term2 <- gsub("-+$", "", BML$term2)

# Final aggregation of bigrams per document
# This ensures no duplicate bigrams exist for the same document
cat("Aggregating bigram co-occurrences...\n")
BML <- BML %>%
  group_by(term1, term2, doc_id) %>%
  summarise(cooc = sum(cooc, na.rm = TRUE), .groups = "drop") %>%
  # Final filtering to remove any empty terms that might have resulted from cleaning
  filter(term1 != "" & term2 != "" & !is.na(term1) & !is.na(term2)) %>%
  # Remove bigrams with zero co-occurrence (shouldn't happen, but safety check)
  filter(cooc > 0)

cat("Post-processing completed successfully\n\n")

# ===============================================================================
# 8. RESULTS EXPORT AND DOCUMENTATION
# ===============================================================================

cat("RESULTS EXPORT AND DOCUMENTATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# Calculate processing time
elapsed_time <- Sys.time() - start_time

# Export bigram master list
output_file <- file.path(results_dir, "bigram_master_list.csv")
write_csv(BML, output_file)

# Export processing statistics
stats_file <- file.path(output_dir, "processing_statistics.csv")
write_csv(processing_stats, stats_file)

# Create processing summary
processing_summary <- processing_stats %>%
  count(processing_status, name = "count") %>%
  mutate(percentage = round(count / nrow(processing_stats) * 100, 1))

summary_file <- file.path(output_dir, "processing_summary.csv")
write_csv(processing_summary, summary_file)

cat("Results exported successfully:\n")
cat("=> Bigram master list:", output_file, "\n")
cat("=> Processing statistics:", stats_file, "\n")
cat("=> Processing summary:", summary_file, "\n\n")

# ===============================================================================
# 9. PROCESSING SUMMARY AND VALIDATION
# ===============================================================================

cat("PROCESSING SUMMARY AND VALIDATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

cat("PDF TEXT EXTRACTION AND BIGRAM ANALYSIS - SUMMARY\n")
cat(paste(rep("-", 80), collapse = ""), "\n\n")

cat("INPUT SUMMARY:\n")
cat("=> Total PDF files found:", length(pdf_files), "\n")
cat("=> Input directory:", input_dir, "\n\n")

cat("PROCESSING RESULTS:\n")
successful_docs <- sum(processing_stats$processing_status == "success")
cat("=> Successfully processed documents:", successful_docs, "\n")
cat("=> Failed processing:", sum(processing_stats$processing_status != "success"), "\n")
cat("=> Success rate:", round(successful_docs / nrow(processing_stats) * 100, 1), "%\n\n")

if (nrow(processing_summary) > 0) {
  cat("PROCESSING STATUS BREAKDOWN:\n")
  for (i in 1:nrow(processing_summary)) {
    cat("=> ", processing_summary$processing_status[i], ": ", 
        processing_summary$count[i], " (", processing_summary$percentage[i], "%)\n", sep = "")
  }
  cat("\n")
}

cat("BIGRAM ANALYSIS RESULTS:\n")
cat("=> Total bigrams extracted:", nrow(BML), "\n")
cat("=> Unique documents with bigrams:", length(unique(BML$doc_id)), "\n")
cat("=> Unique term pairs:", length(unique(paste(BML$term1, BML$term2))), "\n")
cat("=> Average bigrams per document:", 
    ifelse(length(unique(BML$doc_id)) > 0, 
           round(nrow(BML) / length(unique(BML$doc_id)), 1), 0), "\n\n")

cat("PERFORMANCE METRICS:\n")
cat("=> Total processing time:", round(elapsed_time, 2), attr(elapsed_time, "units"), "\n")
cat("=> Average time per document:", 
    round(as.numeric(elapsed_time) / length(pdf_files), 2), 
    attr(elapsed_time, "units"), "\n\n")

# Display sample of results if available
if(nrow(BML) > 0) {
  cat("RANDOM SAMPLE OF BIGRAMS:\n")
  set.seed(12345)  # For reproducibility
  sample_bigrams <- BML %>% 
    sample_n(min(10, nrow(BML))) %>%
    arrange(desc(cooc))
  print(sample_bigrams)
  cat("\n")
  
  # Show most frequent bigrams
  frequent_bigrams <- BML %>%
    group_by(term1, term2) %>%
    summarise(total_cooc = sum(cooc), docs = n(), .groups = "drop") %>%
    arrange(desc(total_cooc)) %>%
    head(5)
  
  cat("MOST FREQUENT BIGRAMS:\n")
  print(frequent_bigrams)
} else {
  cat("WARNING: No bigrams were successfully extracted!\n")
  cat("Check input PDFs and processing logs for issues.\n")
}

cat("\n", paste(rep("=", 80), collapse = ""), "\n")
cat("PDF EXTRACTION AND BIGRAM ANALYSIS COMPLETED SUCCESSFULLY!\n")
cat("Output files saved to:", dirname(output_file), "\n")
cat(paste(rep("=", 80), collapse = ""), "\n")

# End of script