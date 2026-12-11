# read in raw data
raw_species <- readRDS("data_processed/all_species_raw.rds")

# Create master species table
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
species_master <- species_master %>%
  relocate(id, common_name, scientific_name, previous_common_name, previous_scientific_name,
           sara_status, cosewic_status, record_name, schedule, taxonomyId, range_text)

# change to sentence case rather than all caps
species_master <- species_master %>%
  mutate(across(c(sara_status, cosewic_status, schedule, cosewicStatusId, 
                  legalStatusId, legalScheduleId, statusChange, status), ~ .x %>%
        str_replace_all("_", " ") %>% str_to_title()))

# Create image paths
image_base_url <- "https://ecprccsarstacct.z9.web.core.windows.net/files/photo/"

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

