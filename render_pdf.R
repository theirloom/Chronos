# Set Pandoc path if needed (using existing logic from render_report.R)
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

library(rmarkdown)
cat("--- Rendering Master_Analysis_Report.Rmd to PDF ---\n")

tryCatch({
  render("Research_Monograph.Rmd", output_format = "pdf_document", output_file = "Research_Monograph_Fixed.pdf", clean = FALSE)
  cat("--- PDF Rendering Complete! ---\n")
}, error = function(e) {
  cat("--- RENDERING ERROR ---\n")
  print(e)
  writeLines(as.character(e), "render_error.log")
  stop(e)
})
