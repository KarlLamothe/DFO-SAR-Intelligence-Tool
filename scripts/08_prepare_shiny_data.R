source("scripts/00_setup.R")

# revise photo copyrights before saving
species_master <- readRDS("data_processed/all_species_master.rds")

species_master <- species_master %>%
  mutate(photoCopyright = ifelse(
    photoCopyright ==
    "© His Majesty The King in Right of Canada; photo: Fisheries and Oceans Canada",
    "© Fisheries and Oceans Canada", photoCopyright))

aquatic_molluscs <- c("Kidneyshell", "Mapleleaf", "Threehorn Wartyback", "Round Hickorynut",
                      "Eastern Pondmussel", "Brook Floater", "Northern Abalone", "Lilliput",
                      "Olympia Oyster", "Purple Wartyback", "Atlantic Mud-piddock",
                      "Yellow Lampmussel", "Hickorynut", "Snuffbox", "Salamander Mussel",
                      "Rocky Mountain Ridged Mussel", "Rainbow", "Rayed Bean", "Northern Riffleshell",
                      "Round Pigtoe", "Wavy-rayed Lampmussel", "Dwarf Wedge Mussel", "Fawnsfoot")

species_master <- species_master %>%
  mutate(taxonomy_display = case_when(
    taxonomyId == "Molluscs" & common_name %in% aquatic_molluscs ~ "Molluscs (Bivalves)",
      taxonomyId == "Molluscs" ~"Molluscs (Non-Bivalves)",
      TRUE ~ taxonomyId))

species_profiles <- read.csv("data_processed/all_species_profiles.csv")
species_documents <- read.csv("data_processed/all_species_documents.csv")
csas_publications <- read.csv("data_processed/csas_publications.csv",stringsAsFactors = FALSE)
csas_species_links <- read.csv("data_processed/csas_species_links.csv", stringsAsFactors = FALSE)
all_species_links <- readRDS("data_processed/all_species_links.rds")
all_science_publications <- read.csv("data_processed/all_science_publications.csv", stringsAsFactors = FALSE)

csas_publications <- csas_publications %>%
  distinct(publication_id, .keep_all = TRUE)

# sanity checks: abort before overwriting app data if an upstream step failed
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

saveRDS(list(data = species_master, scrape_date = Sys.Date()), "app/data/species_master.rds")
saveRDS(species_profiles, "app/data/species_profiles.rds")
saveRDS(species_documents, "app/data/species_documents.rds")
saveRDS(csas_publications, "app/data/csas_publications.rds")
saveRDS(csas_species_links, "app/data/csas_species_links.rds")
saveRDS(all_science_publications, "app/data/all_science_publications.rds")
saveRDS(all_species_links, "app/data/all_species_links.rds")

