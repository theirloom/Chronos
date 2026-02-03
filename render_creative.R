# Set Pandoc path
potential_pandoc_dirs <- c(
  "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
  "C:/Program Files/RStudio/bin/tools",
  "C:/Program Files/Quarto/bin"
)
for (d in potential_pandoc_dirs) {
  if (dir.exists(d)) {
    Sys.setenv(RSTUDIO_PANDOC = d)
    break
  }
}

# Ensure directories exist
if (!dir.exists("outputs")) dir.create("outputs")

# Attempt to install missing packages
required_packages <- c("ggplot2", "dplyr", "tidyr", "networkD3", "circlize", "ggridges", "htmlwidgets", "rmarkdown")
installed <- installed.packages()[,"Package"]
missing <- required_packages[!(required_packages %in% installed)]

if (length(missing) > 0) {
  cat("--- Installing missing packages:", paste(missing, collapse=", "), "---\n")
  install.packages(missing, repos='https://cloud.r-project.org/')
}

library(rmarkdown)
cat("--- Rendering Thematic_Analyses.Rmd to HTML ---\n")

tryCatch({
  render("Thematic_Analyses.Rmd", output_format = "html_document", output_file = "outputs/Thematic_Analyses.html")
  cat("--- Rendering Complete! See outputs/Thematic_Analyses.html ---\n")
}, error = function(e) {
  cat("--- RENDERING ERROR ---\n")
  print(e)
})
