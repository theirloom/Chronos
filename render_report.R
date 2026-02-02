# --- CONFIGURATION: FIND PANDOC ---
# Common locations for Pandoc if not in PATH
potential_pandoc_dirs <- c(
  "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
  "C:/Program Files/RStudio/bin/tools",
  "C:/Program Files/Quarto/bin"
)

pandoc_dir <- ""
for (d in potential_pandoc_dirs) {
  if (dir.exists(d)) {
    pandoc_dir <- d
    break
  }
}

if (pandoc_dir != "") {
  Sys.setenv(RSTUDIO_PANDOC = pandoc_dir)
  cat("--- Pandoc initialized from:", pandoc_dir, "---\n")
} else {
  cat("--- WARNING: Pandoc folder not found. Rendering may fail. ---\n")
}

# --- DEPENDENCY MANAGEMENT ---
# Using a Posit Package Manager snapshot from Oct 2023 to ensure compatibility with R 4.1
snapshot_repo <- "https://packagemanager.posit.co/cran/2023-10-31"

required_packages <- c(
  "yaml", "Matrix", "Rcpp", "RcppParallel", "digest", "readr", "dplyr", "quanteda", "ggplot2", "ggraph", "igraph", 
  "tidytext", "stm", "stringr", "lubridate", "text2vec", "rmarkdown", "tidyr", "knitr"
)

cat("--- Checking R dependencies (R 4.1 Compatibility Mode) ---\n")
installed <- installed.packages()[,"Package"]

# Check for yaml/Matrix version issues or specific version requirements
# If yaml.dll is locked, this might fail, so we warn the user.
tryCatch({
  new_packages <- required_packages[!(required_packages %in% installed)]
  
  # Always attempt to update Matrix if version is low
  if ("Matrix" %in% installed) {
    if (packageVersion("Matrix") < "1.5.0") {
      new_packages <- c(new_packages, "Matrix")
    }
  }
  
  if(length(new_packages)) {
    cat("--- Installing/Updating packages:", paste(new_packages, collapse=", "), "---\n")
    install.packages(new_packages, repos=snapshot_repo, dependencies=TRUE, type="win.binary")
  }
}, error = function(e) {
  cat("\n!!! INSTALLATION ERROR: ", e$message, "\n")
  cat("!!! TIP: Close any open 'R Interactive' terminals and try again to release locked files (like yaml.dll).\n")
})

# --- RENDER REPORT ---
library(rmarkdown)
cat("--- Rendering Master_Analysis_Report.Rmd ---\n")
render("Master_Analysis_Report.Rmd")
cat("--- Rendering Complete! ---\n")
