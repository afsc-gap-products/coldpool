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

# Create GOA layers - This takes ~10 hours
survey_definition_id <- 47
source("./R/02_compare_models.R")

# Create AI layers - This takes ~8 hours
survey_definition_id <- 52
source("./R/02_compare_models.R")

# Evaluate model fit
source("./R/03_model_fit_tables.R")
source("./R/04_evaluate_performance.R")


# Create GOA layers - This takes ~12 hours
survey_definition_id <- 47
source("./R/05_prediction_best_models.R")

# Create AI layers - This takes ~6 hours
survey_definition_id <- 52
source("./R/05_prediction_best_models.R")



#---------------------------------------------------------------------------------------------------
# Combined scripts
#---------------------------------------------------------------------------------------------------


source("./R/06_temperature_maps.R")
source("./R/07_temperature_trends.R")
source("./R/08_temperature_correlation.R")
source("./R/09_temperature_eof.R")
source("./R/10_temperature_cluster_with_maps.R")

source("./R/90_sample_size_table.R")
source("./R/91_circulation_maps.R")
