################################################################################
# 02_clean_species_master.R
#
# PURPOSE
#   Turns the raw registry table into the master species table the rest of the
#   pipeline and the app use: one tidy name per species, readable statuses,
#   and a photo file name for each record.
#
# READS    data_processed/all_species_raw.rds        (from 01)
# WRITES   data_processed/all_species_master.rds
# NEEDS    00_setup.R
################################################################################

source("scripts/00_setup.R")

# read in raw data
raw_species <- readRDS("data_processed/all_species_raw.rds")

# Create master species table
# Picks one name per species: the legal (SARA) name when the species is listed,
# otherwise the COSEWIC name. Curly apostrophes are replaced with plain ones so
# searching and matching work. Previous names are HTML-escaped because the app
# shows them inside HTML.
# record_name rebuilds the "Common name - Population" label from the cleaned
# name. `status` is the SARA status if listed, otherwise the COSEWIC status.
species_master <- raw_species %>%
  mutate(common_name = gsub("\u2019", "'",
                            coalesce(legalCommonName, cosewicCommonName)),
    scientific_name = gsub("\u2019", "'",
                           coalesce(legalScientificName, cosewicScientificName)),
    previous_common_name = gsub("\u2019", "'",
                                htmlEscape(prevCosewicCommonName, attribute = FALSE)),
    previous_scientific_name = gsub("\u2019", "'",
                                    htmlEscape(prevCosewicScientificName, attribute = FALSE))) %>%
  
  mutate(record_name = case_when(
    !is.na(cosewicPopulation) & cosewicPopulation != "" ~
        paste(common_name, "-", cosewicPopulation), TRUE ~ common_name),
    
    sara_status = legalStatusId,
    cosewic_status = cosewicStatusId,
    status = coalesce(legalStatusId, cosewicStatusId),
    schedule = legalScheduleId)

# Format status fields
# Moves the key columns to the front; the other columns follow in their original order
species_master <- species_master %>%
  relocate(id, common_name, scientific_name, previous_common_name, previous_scientific_name,
           sara_status, cosewic_status, record_name, schedule, taxonomyId, range_text)

# change to title case rather than all caps
# Statuses arrive as UPPER_SNAKE_CASE (e.g. NOT_AT_RISK); show them as 
# "Not At Risk".
species_master <- species_master %>%
  mutate(across(c(sara_status, cosewic_status, schedule, cosewicStatusId, 
                  legalStatusId, legalScheduleId, statusChange, status), ~ .x %>%
        str_replace_all("_", " ") %>% str_to_title()))

# Create image paths
# Each record's photo is named <id>.jpg. Records without their own photo can
# borrow a sibling's (same common name) only when every photo and scientific
# name in the group is identical, so unrelated species never share an image.

species_master <- species_master %>%
  group_by(common_name) %>%
  mutate(
    sibling_image = if (n_distinct(imageFileName, na.rm = TRUE) == 1 &&
                        n_distinct(scientific_name) == 1)
      first(id[!is.na(imageFileName)]) else NA_character_,
    local_image_file = case_when(
      !is.na(imageFileName) ~ paste0(id, ".jpg"),
      !is.na(sibling_image) ~ paste0(sibling_image, ".jpg"),
      TRUE ~ NA_character_)) %>%
  ungroup() %>%
  select(-sibling_image)

# export
write_rds(species_master, "data_processed/all_species_master.rds")

# completion message
message(sprintf("Species master table created: %s species.", nrow(species_master)))

