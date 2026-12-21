################################################################################
# 08_prepare_shiny_data.R
#
# PURPOSE
#   Final step. Checks the upstream outputs look sane, adds a few display
#   fields, and copies everything the app needs into app/data/.
#
# READS    data_processed/all_species_master.rds                      (02)
#          data_processed/all_species_profiles.csv                    (05)
#          data_processed/all_species_documents.csv                   (06)
#          data_processed/csas_publications.csv, csas_species_links.csv  (03)
#          data_processed/all_science_publications.csv, all_species_links.rds  (04)
# WRITES   app/data/species_master.rds, species_profiles.rds,
#          species_documents.rds, csas_publications.rds,
#          csas_species_links.rds, all_science_publications.rds,
#          all_species_links.rds
# NEEDS    00_setup.R
# NOTES    The app reads only app/data/. Nothing changes in the app until
#          this script has run.
################################################################################

source("scripts/00_setup.R")

# revise photo copyrights before saving
species_master <- readRDS("data_processed/all_species_master.rds")

# Shorten the long government copyright line shown under photos
species_master <- species_master %>%
  mutate(photoCopyright = ifelse(
    photoCopyright ==
    "© His Majesty The King in Right of Canada; photo: Fisheries and Oceans Canada",
    "© Fisheries and Oceans Canada", photoCopyright))

# Hand-maintained list of freshwater/aquatic bivalves, used to split "Molluscs"
# into Bivalves and Non-Bivalves for the app's taxonomy filter. A new bivalve
# added to the registry will appear under Non-Bivalves until it is added here.
aquatic_molluscs <- c("Kidneyshell", "Mapleleaf", "Threehorn Wartyback", "Round Hickorynut",
                      "Eastern Pondmussel", "Brook Floater", "Northern Abalone", "Lilliput",
                      "Olympia Oyster", "Purple Wartyback", "Atlantic Mud-piddock",
                      "Yellow Lampmussel", "Hickorynut", "Snuffbox", "Salamander Mussel",
                      "Rocky Mountain Ridged Mussel", "Rainbow", "Rayed Bean", "Northern Riffleshell",
                      "Round Pigtoe", "Wavy-rayed Lampmussel", "Dwarf Wedge Mussel", "Fawnsfoot")

# Display group for the taxonomy filter; non-mollusc species keep the registry's group
species_master <- species_master %>%
  mutate(taxonomy_display = case_when(
    taxonomyId == "Molluscs" & common_name %in% aquatic_molluscs ~ "Molluscs (Bivalves)",
      taxonomyId == "Molluscs" ~"Molluscs (Non-Bivalves)",
      TRUE ~ taxonomyId))

# Load the outputs of the earlier steps
species_profiles <- read.csv("data_processed/all_species_profiles.csv")
species_documents <- read.csv("data_processed/all_species_documents.csv")
csas_publications <- read.csv("data_processed/csas_publications.csv",stringsAsFactors = FALSE)
csas_species_links <- read.csv("data_processed/csas_species_links.csv", stringsAsFactors = FALSE)
all_species_links <- readRDS("data_processed/all_species_links.rds")
all_science_publications <- read.csv("data_processed/all_science_publications.csv", stringsAsFactors = FALSE)

# Guard against duplicate publication ids
csas_publications <- csas_publications %>%
  distinct(publication_id, .keep_all = TRUE)

# sanity checks: The row-count thresholds are floors, not exact expectations. 
# Raise them if the data grows a lot, so a partial run is still caught
stopifnot(
  nrow(species_master) > 1000,
  nrow(species_profiles) > 1000,
  nrow(species_documents) > 10000,
  nrow(csas_publications) > 1000,
  nrow(all_science_publications) > 1000,
  nrow(all_species_links) > 5000,
  !anyDuplicated(species_master$id),
  all(all_species_links$species_id %in% species_master$id),
  all(csas_species_links$species_id %in% species_master$id))

# species_master is saved with the scrape date so the app can show when the data was last refreshed.
saveRDS(list(data = species_master, scrape_date = Sys.Date()), "app/data/species_master.rds")
saveRDS(species_profiles, "app/data/species_profiles.rds")
saveRDS(species_documents, "app/data/species_documents.rds")
saveRDS(csas_publications, "app/data/csas_publications.rds")
saveRDS(csas_species_links, "app/data/csas_species_links.rds")
saveRDS(all_science_publications, "app/data/all_science_publications.rds")
saveRDS(all_species_links, "app/data/all_species_links.rds")

