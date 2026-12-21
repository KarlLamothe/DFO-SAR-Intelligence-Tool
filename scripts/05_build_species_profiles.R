################################################################################
# 05_build_species_profiles.R
#
# PURPOSE
#   Extracts the descriptive text for each species (description, population,
#   habitat, biology, threats, other protection) from the registry profile
#   field and saves it as one cleaned table for the app's species pages.
#
# READS    data_processed/all_species_master.rds    (from 02)
#          data_processed/all_species_raw.rds       (from 01; has the profiles)
# WRITES   data_processed/all_species_profiles.csv
# NEEDS    00_setup.R (extract_profile, clean_html)
################################################################################

source("scripts/00_setup.R")

species_master <- readRDS("data_processed/all_species_master.rds")
raw_species    <- readRDS("data_processed/all_species_raw.rds")

# One row per species. extract_profile() parses each profile's JSON; species 
# with no or unreadable profile still get a row of NAs.
species_profiles <- purrr::map2_dfr(raw_species$id, raw_species$profiles, extract_profile)

# # Strip HTML tags and entities from the text fields
species_profiles_clean <- species_profiles %>%
  mutate(across(c(description, population, habitat, biology, threats,
                  other_protection, critical_habitat, federal_protection),
                clean_html))

# Attach the names and statuses from the master table so the file is readable on its own
species_profiles_clean <- species_profiles_clean %>%
  left_join(species_master %>%
              select(id, record_name, common_name, scientific_name, 
                     sara_status, cosewic_status), by = "id")

# remove fields without entries across all species
species_profiles_clean <- species_profiles_clean %>%
  select(-critical_habitat, -federal_protection)

species_profiles_clean <- species_profiles_clean %>%
  # Put the identifying columns first
  relocate(id, record_name, common_name, scientific_name, sara_status, cosewic_status)

# save data
write.csv(species_profiles_clean, "data_processed/all_species_profiles.csv", row.names = FALSE)
