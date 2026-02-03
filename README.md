# Computational Analysis of the Thistlewood Diaries

This repository contains the data and code for a technical audit and historiographic reconstruction of the Thomas Thistlewood Papers (1748–1786). The project leverages Digital Humanities and Digital Archaeology methodologies to interrogate archival records of slavery and resistance in 18th-century Jamaica.

## Project Overview

The primary output of this repository is a **Research Monograph** that synthesizes multiple computational analyses of the Thistlewood diaries, including:

- **Technical Methodology**: Documenting the transition from archival surrogates to machine-readable data.
- **Corpus Visualizations**: Mapping the temporal and thematic distribution of the diary entries.
- **Social Network Analysis**: Identifying the intersections of institutional power and the "internal economy" of the enslaved.
- **Structural Topic Modeling (STM)**: Uncovering hidden transcripts through high-dimensional data analysis.
- **Opposition Metrics**: Quantifying resistance and the mechanics of coercive management.

## Getting Started

### Prerequisites

To reproduce the analysis and render the monograph, you will need:

- **R** (v4.0 or higher)
- **RStudio** (recommended)
- **Pandoc** (included with RStudio or available separately via Quarto)
- **TinyTeX** (for PDF rendering)

### Installation

1. Clone this repository.
2. Ensure the following R packages are installed:
   ```r
   install.packages(c("rmarkdown", "dplyr", "ggplot2", "scales", "knitr", "kableExtra", "tm", "wordcloud", "topicmodels"))
   ```

### Rendering the Monograph

To generate the final PDF report, run the following command in R:

```r
# Render the primary monograph
source("render_pdf.R")

# Render creative thematic visualizations
source("render_creative.R")
```

Or render the R Markdown files directly:

```r
rmarkdown::render("Research_Monograph.Rmd")
rmarkdown::render("Thematic_Analyses.Rmd")
```

## Repository Structure

- `Research_Monograph.Rmd`: The primary R Markdown source for the monograph.
- `Thematic_Analyses.Rmd`: Advanced visualizations (Timeline, Sankey, Chord diagrams).
- `render_pdf.R`: Utility script for rendering the monograph PDF.
- `render_creative.R`: Utility script for rendering the thematic HTML report.
- `Thistlewood_Tidy_Master_Dataset.csv`: The definitive, tidy dataframe containing all entries and metadata.
- `thistlewood_MASTER_DATASET_FINAL.csv`: Unified dataset used for internal analyses.
- `transcriptions/`: Directory containing verbatim transcriptions of the manuscripts.
- `legacy/`: Archive of intermediate scripts and trial analysis versions.

## Citation

If you use this data or methodology in your research, please cite this project as:

*Digital Humanities Project, "Computational Analysis of the Thistlewood Diaries: Technical Audit and Historiographic Reconstruction" (2026).*

## License

This project is licensed under the Creative Commons Attribution 4.0 International (CC BY 4.0) license.
