source("scripts/00_setup.R")

species_master <- readRDS("data_processed/all_species_master.rds")
raw_species    <- readRDS("data_processed/all_species_raw.rds")
species_profiles <- purrr::map2_dfr(raw_species$id, raw_species$profiles, extract_profile)

# clean this up
species_profiles_clean <- species_profiles %>%
  mutate(across(c(description, population, habitat, biology, threats,
                  other_protection, critical_habitat, federal_protection),
                clean_html))

# add species names
species_profiles_clean <- species_profiles_clean %>%
  left_join(species_master %>%
              select(id, record_name, common_name, scientific_name, 
                     sara_status, cosewic_status), by = "id")

# remove fields without entries across all species
species_profiles_clean <- species_profiles_clean %>%
  select(-critical_habitat, -federal_protection)

species_profiles_clean <- species_profiles_clean %>%
  relocate(id, record_name, common_name, scientific_name, sara_status, cosewic_status)

# save data
write.csv(species_profiles_clean, "data_processed/all_species_profiles.csv", row.names = FALSE)
