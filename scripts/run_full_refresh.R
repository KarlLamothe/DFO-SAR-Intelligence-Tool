################################################################################
# Canadian Species at Risk Explorer
# Full Data Refresh Pipeline
#
# Purpose:
# Executes all data acquisition, processing, publication integration,
# image download, and application data preparation
# scripts required to update the Canadian Species at Risk Explorer.
#
# RUN       From the project root:  source("refresh_data.R")
#           (or via the biweekly GitHub Actions workflow, refresh.yml)
# NEEDS     SAR_API_KEY, SAR_ENDPOINT, SAR_DOCUMENT_ENDPOINT (see 00_setup.R)
# ORDER     Scripts depend on each other's output files, so the order below
#           matters: 02 needs 01, 08 needs everything before it. 09 checks the 
#           output of 08
################################################################################

message("Starting full data refresh...")

################################################################################
# PROJECT SETUP
################################################################################
source("scripts/00_setup.R")

################################################################################
# SPECIES DATA
################################################################################
source("scripts/01_build_species_master.R")
source("scripts/02_clean_species_master.R")

################################################################################
# CSAS PUBLICATIONS
################################################################################
source("scripts/03_build_CSAS_publications.R")

################################################################################
# SCIENTIFIC PUBLICATIONS
################################################################################
source("scripts/04_build_scientific_publications.R")

################################################################################
# SPECIES PROFILES
################################################################################
source("scripts/05_build_species_profiles.R")

################################################################################
# DOCUMENT INVENTORY
################################################################################
source("scripts/06_build_document_inventory.R")

################################################################################
# SPECIES IMAGES
################################################################################
source("scripts/07_download_images.R")

################################################################################
# PREPARE SHINY APPLICATION DATA
################################################################################
source("scripts/08_prepare_shiny_data.R")

################################################################################
# CHECK THE REFRESH
# Stops the run if any dataset shrank sharply, so bad data isn't committed
################################################################################
source("scripts/09_check_refresh.R")

message("Data refresh complete.")
message("Data refresh complete.")

