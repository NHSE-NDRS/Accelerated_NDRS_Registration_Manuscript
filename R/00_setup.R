# This script contains the setup tasks for the accelerated NDRS cancer registration manuscript

# Load packages ---------------------------------------------------------------

# The pacman package detects if a package is available and automatically downloads it if not
# install.packages("pacman")
library(pacman)

p_load(
  knitr,
  dplyr,
  ggplot2,
  NDRSAfunctions,
  zoo,
  lubridate,
  DT,
  htmlwidgets,
  htmltools,
  here,
  tidyr,
  plotly,
  NHSRtheme,
  stringr,
  data.table,
  tibble,
  gridExtra,
  grid,
  gtable,
  update = F
)

# Set parameters ---------------------------------------------------------------

# Load CAS username
CAS_username <- Sys.getenv("CAS_username")

# Set the filepath for the data
data_extract_filepath <- r"(N:\INFO\_LIVE\NCIN\GRAIL\Data extracts\)"

# Set the filepath for the plots
plots_filepath <- r"(N:\INFO\_LIVE\NCIN\GRAIL\Pre-final analysis\Accelerated NDRS registration process manuscript\Plots\)"

# Set the filepath for the html report
html_filepath <- r"(N:\INFO\_LIVE\NCIN\GRAIL\Pre-final analysis\Accelerated NDRS registration process manuscript\Analysis\)"

# Set the filename for the html report
html_filename <- "NHSGalleri_accelerated_registration_analysis"

# Set the snapshot for the CAS connection
snapshot <- Sys.getenv("EOY_2023_snapshot")

# Load the file containing the snapshot and extract dates for NHS-Galleri data extracts 
# and save prev_snapshots and prev_Galleri_date
data_extracts <- read.csv(paste0(html_filepath, "NHS_Galleri_data_extracts.csv"))
prev_snapshots <- data_extracts$snapshots
prev_Galleri_date <- data_extracts$galleri_extract_date

# Set the snapshots to produce outputs for:

## Use the max diagnosis date to find the 6, 11 and 19 month snapshots
## Using 6, 11, 19 minus 1 month for all inclusive months counting back

max_diagnosis <- as.Date("2023-07-31", "%Y-%m-%d")

expedited_core_snapshot <- paste0(
  "CAS",
  substr(year(max_diagnosis %m+% months(5)), 3, 4),
  sprintf("%02d", month(max_diagnosis %m+% months(5)))
)

expedited_comprehensive_snapshot <- paste0(
  "CAS",
  substr(year(max_diagnosis %m+% months(10)), 3, 4),
  sprintf("%02d", month(max_diagnosis %m+% months(10)))
)

routine_snapshot <- paste0(
  "CAS",
  substr(year(max_diagnosis %m+% months(18)), 3, 4),
  sprintf("%02d", month(max_diagnosis %m+% months(18)))
)

base_snapshot <- expedited_core_snapshot
sankey_snapshots <- c(expedited_core_snapshot, 
                      expedited_comprehensive_snapshot, 
                      routine_snapshot)

# Start table numbers at 0
n_table <- 0

# Set colours ---------------------------------------------------------------

## Get NHS colours, which must be used in this order.
nhs_colours <- c(
  "#005EB8",
  "#41B6E6",
  "#4C6272",
  "#FFB81C",
  "#AE2573",
  "#00A499",
  "#E317AA",
  "#007F3B",
  "#9A6324",
  "#78BE20",
  "#ED4F00",
  "#880FB8"
)

# Set Provisional, Expedited Core and Expedited Comprehensive colours to use throughout
registration_type_colours <- c(
  "Provisional" = "#005EB8",
  "Expedited Core" = "#41B6E6",
  "Expedited Comprehensive" = "#4C6272"
)
