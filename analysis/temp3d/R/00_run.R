library(coldpool) # afsc-gap-products/coldpool
library(navmaps) # afsc-gap-products/navmaps - replace this with navmaps::st_line_midpoints() function
library(akgfmaps)
library(tidyterra)
library(spmodel)
library(cowplot)
library(patchwork)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)
library(ggdendro)
library(ragg)

# Get data (internal connection) ----
# source("./R/01_get_akfin_data.R")


#---------------------------------------------------------------------------------------------------
# Region-specific scripts (start here if data files exist)
#---------------------------------------------------------------------------------------------------

# Create GOA layers - This takes ~16 hours
survey_definition_id <- 47
source("./R/02_compare_models.R")
source("./R/03_model_selection_prediction.R")

# Create AI layers - This takes 8 hours
survey_definition_id <- 52
source("./R/02_compare_models.R")
source("./R/03_model_selection_prediction.R")

#---------------------------------------------------------------------------------------------------
# Combined scripts
#---------------------------------------------------------------------------------------------------
source("./R/04_evaluate_performance.R")
source("./R/05_temperature_maps.R")
source("./R/06_temperature_trends.R")
source("./R/07_temperature_correlation.R")
source("./R/08_temperature_eof.R")
source("./R/09_temperature_cluster_with_maps.R")

source("./R/90_sample_size_table.R")
source("./R/91_circulation_maps.R")