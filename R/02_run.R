# Code to run the analysis script for the accelerated NDRS cancer registration manuscript

# Load the here package
library(here)

# Setup to load packages and parameters
source(here("./R/00_setup.R"))

# Find max version if files already exist for today's date
files <- list.files(
  path = html_filepath,
  pattern = paste0(Sys.Date(), "_v")
)

if (length(files) == 0) {
  version <- "0.0"
} else {
  version <- as.numeric(max(str_extract(files, "(\\d+\\.\\d+)"))) + 0.1
}

# Knit
rmarkdown::render(here("./R/01_analysis.Rmd"),
  output_file = paste0(html_filepath, html_filename, "_", Sys.Date(), "_v", version, ".html")
)
