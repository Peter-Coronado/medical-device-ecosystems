# Medical Device Ecosystems: Systematic Literature Review
## Text Mining and Clustering Analysis Pipeline

[![R](https://img.shields.io/badge/R-4.0%2B-blue.svg)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

> **Academic reproducibility code supporting peer review and research validation**  
> Under review at IEEE Access - Systematic Literature Review of Medical Device Ecosystems

## 📋 Overview

This repository contains a complete reproducible analysis pipeline for systematic literature review of medical device ecosystems. The methodology combines traditional text mining with k-means clustering to identify thematic patterns across academic literature.

### Key Features
- **Dual-mode analysis**: Full dataset reproduction + sample data demonstration
- **Manual preprocessing workflow**: PDF optimization and content redaction
- **Statistical clustering validation**: Multiple metrics and optimal cluster determination
- **Publication-ready visualizations**: PCA plots, silhouette analysis, theme heatmaps
- **Complete reproducibility**: Seeded analysis with comprehensive documentation

## 🔬 Methodology Overview

### Text Processing Pipeline
1. **Manual PDF preprocessing** using k2pdfopt for single-column formatting
2. **Content redaction** to remove headers, footers, advertisements, references
3. **NLP extraction** focusing on nouns and adjectives for semantic analysis
4. **Bigram co-occurrence networks** with 50% prevalence threshold for theme identification

### Clustering Analysis
- **Theme identification**: Regulatory, clinical, data, manufacturer domains
- **Statistical validation**: Elbow method, silhouette analysis, Calinski-Harabasz index
- **Optimal solution**: k=3 clusters with superior interpretability and validation metrics
- **Multiple algorithms**: k-means, hierarchical, and hybrid approaches

## 📁 Repository Structure

```
Medical-Device-Ecosystems/
├── README.md                     # This file - complete usage guide
├── requirements.R                # R package dependencies
├── scripts/
│   ├── 01_pdf_extraction.R       # PDF processing & bigram extraction
│   ├── 02_kmeans_analysis.R      # Dual-mode k=2 clustering analysis
│   └── 03_cluster_analysis.R     # Advanced k=3 optimal clustering
├── data/
│   ├── sample_pdfs/              # 4 representative papers (open-access)
│   │   ├── *.pdf                 # Processed PDFs (redacted, k2pdfopt)
│   │   └── unredacted/           # Original PDFs (methodology reference)
│   └── sample_bigrams.csv        # Complete bigram dataset (162 articles)
├── output/
│   ├── intermediate/             # Processing logs and statistics
│   └── results/                  # Final analysis results
│       ├── clustering_full/      # Full dataset clustering (162 articles)
│       ├── clustering_sample/    # Sample data clustering (4 articles)
│       └── cluster_analysis/     # Advanced k=3 clustering analysis
└── documentation/
    └── workflow_notes.md         # Detailed methodology documentation
```

## ⚡ Quick Start

### 1. Installation

```r
# Install required packages
source("requirements.R")
```

**System Requirements:**
- R 4.0 or higher
- ~100MB disk space for model downloads
- Internet connection for first run (udpipe model download)

### 2. Run Complete Analysis

```r
# Execute complete pipeline
source("scripts/01_pdf_extraction.R")    # ~2 minutes
source("scripts/02_kmeans_analysis.R")   # ~3 minutes  
source("scripts/03_cluster_analysis.R")  # ~2 minutes
```

### 3. View Results

```r
# Main clustering results
results <- read.csv("output/results/cluster_analysis/optimal_3cluster_results.csv")

# Cluster characteristics
characteristics <- read.csv("output/results/cluster_analysis/cluster_characteristics.csv")
```

## 🔄 Analysis Modes

### Full Dataset Mode (Research Reproduction)
```r
# In 02_kmeans_analysis.R, set:
USE_FULL_DATASET <- TRUE
```
- Uses complete bigram dataset (`data/sample_bigrams.csv`)
- Reproduces exact published results (144/18 split)
- Processes 162 articles with established thematic patterns

### Sample Mode (Methodology Demonstration)  
```r
# In 02_kmeans_analysis.R, set:
USE_FULL_DATASET <- FALSE
```
- Uses fresh PDF extraction from sample papers
- Demonstrates methodology on 4 representative articles
- Adaptive theme identification for smaller datasets

## 📊 Expected Results

### Sample Data Output (4 articles)
- **Bigrams extracted**: ~21,000 term pairs
- **Processing time**: 2-3 minutes total
- **Clusters identified**: 2-3 thematic groups
- **Validation metrics**: Silhouette scores, elbow analysis

### Full Dataset Output (162 articles)
- **Articles clustered**: 144 (after filtering)
- **Excluded articles**: 18 (insufficient thematic content)
- **Optimal clusters**: k=3 with 0.411 average silhouette score
- **Themes**: Regulatory-Clinical, Data-Dominant, Manufacturer-Oriented

## 📈 Key Outputs

### Visualizations
- `pca_clustering_plot.png` - Principal component analysis with cluster assignments
- `cluster_validation_analysis.png` - Elbow method and silhouette analysis
- `comprehensive_3cluster_analysis.png` - Publication-ready 4-panel figure
- `optimal_3cluster_heatmap.png` - Cluster theme profile heatmap

### Data Files
- `optimal_3cluster_results.csv` - Final cluster assignments and theme weights
- `cluster_characteristics.csv` - Detailed cluster profiles and statistics  
- `clustering_validation_metrics.csv` - Statistical validation results
- `analysis_summary.json` - Comprehensive metadata and parameters

## 🔧 Customization

### Adjusting Theme Identification
Edit theme patterns in `02_kmeans_analysis.R`:
```r
# Full dataset mode - exact bigrams
regulatory_bigrams <- c("food-administration", "drug-administration")
clinical_bigrams <- c("device-clinical", "device-health", "device-patient")

# Sample mode - adaptive patterns  
regulatory_terms <- c('regulation', 'regulatory', 'compliance', 'approval')
```

### Modifying Cluster Analysis
Configure clustering parameters in `03_cluster_analysis.R`:
```r
# Test different k ranges
k_values <- 2:8

# Adjust clustering algorithms
kmeans(..., algorithm = "Lloyd", nstart = 50)
```

## 📝 Sample Data Details

The repository includes 4 carefully selected open-access papers representing different thematic areas:

1. **GS027_Ludvigsen2023** - Cybersecurity focus (data/technology themes)
2. **GS162_Dai2024** - Manufacturer perspective (industry/business themes)  
3. **GS174_Banerjee2019** - Clinical applications (patient/health themes)
4. **GS200_Quigley2023** - Regulatory framework (policy/compliance themes)

**Preprocessing:** Each PDF has been processed with k2pdfopt and manually redacted to remove non-content elements while preserving semantic meaning.

## 🚨 Troubleshooting

### Common Issues

**Long processing time on first run:**
- udpipe model download (~16MB) occurs automatically
- Model is cached for subsequent runs

**Memory issues with large datasets:**
- Reduce sample size in theme identification
- Consider running analysis in chunks

**Theme identification returns no results:**
- Check if sample data contains expected terms
- Adjust theme patterns in adaptive mode
- Verify bigram extraction completed successfully

**Clustering produces poor silhouette scores:**
- Normal for very small sample sizes (n < 10)
- Consider increasing theme prevalence threshold
- Review PCA plots for visual cluster separation

### Support
For technical issues or methodology questions:
1. Check `documentation/workflow_notes.md` for detailed procedures
2. Review processing logs in `output/intermediate/`
3. Examine sample outputs in `output/results/`

## 📖 Citation

If you use this code in your research, please cite:

```bibtex
@article{coronado2025medical,
  title={Medical Device Ecosystems: A Systematic Literature Review},
  author={Coronado, Peter},
  journal={IEEE Access},
  note={Under review},
  year={2025}
}
```

## 📄 License

MIT License - see [LICENSE](LICENSE) file for details.

## 🤝 Contributing

This repository supports academic reproducibility. For methodology improvements or extensions:

1. Fork the repository
2. Create a feature branch (`git checkout -b feature/improvement`)
3. Commit changes (`git commit -am 'Add methodology enhancement'`)
4. Push to branch (`git push origin feature/improvement`) 
5. Create a Pull Request

## 📚 Related Resources

- **k2pdfopt**: PDF preprocessing utility for academic papers
- **udpipe**: Natural language processing for R
- **Systematic Reviews**: PRISMA guidelines for literature analysis
- **Text Mining**: Quantitative analysis of textual data

---

**Repository Status**: ✅ Publication-ready | ✅ Under peer review | ✅ Reproducible

*Last updated: August 8, 2025*