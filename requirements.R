# Required packages for medical device ecosystem analysis
# Install missing packages with: source("requirements.R")

required_packages <- c(
  "udpipe",        # NLP processing
  "dplyr",         # data manipulation
  "readr",         # reading CSV files
  "pdftools",      # PDF text extraction (if used)
  "cluster",       # clustering analysis
  "factoextra",    # clustering visualization
  "ggplot2",       # plotting
  "stringr",       # text processing
  "tidytext"       # text mining
  # Add others as needed from your scripts
)

# Check and install missing packages
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

# Load all packages
lapply(required_packages, library, character.only = TRUE)