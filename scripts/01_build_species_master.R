source('scripts/00_setup.R')

# Retrieve species records
get_species_page <- function(skip = 0, top = 100){
  payload <- list(count = TRUE, search = "*", searchMode = "all",
                  queryType = "full", skip = skip, top = top)
  http_post_json(endpoint, payload, headers = list(`api-key` = api_key))
}

first <- get_species_page(0)
total <- first[["@odata.count"]]

all_species <- purrr::map_dfr(
  seq(0, total - 1, by = 100),
  function(skip) get_species_page(skip)$value)

stopifnot(nrow(all_species) == total)

stopifnot("SAR_ENDPOINT returned the wrong data (no cosewicPopulation column)" =
            "cosewicPopulation" %in% names(all_species))

# Build record names
all_species <- all_species %>%
  mutate(recordName = case_when(
    !is.na(cosewicPopulation) & cosewicPopulation != "" ~
        paste(commonName, "-", cosewicPopulation), TRUE ~ commonName))

# Keep required fields
all_species <- all_species %>%
  select(id, prevCosewicCommonName,prevCosewicScientificName,
         commonName, taxonomyId, cosewicCommonName, cosewicScientificName,
         cosewicStatusCriteria, cosewicStatusHis, cosewicReasonDes,
         cosewicPopulation, cosewicLastAssessmentDate, emergencyAssessment,
         cosewicStatusId, legalCommonName, legalScientificName,
         legalStatusHistory, legalPopulation, legalDateListing,
         underConsiderationId, legalStatusId, legalScheduleId,azSpecies,
         profiles, ministerReceiptDate, statusChange, ranges, 
         imageFileName, lastGicDecisionDate, currentGicDecisionId, 
         hasRelatedSpeciesOnScheduleOne, photoCopyright, Id, recordName)

# Derived fields
all_species <- all_species %>%
  mutate(range_text = purrr::map_chr(ranges, ~ paste(.x, collapse = "; ")))

# Clean html text
text_cols <- c("commonName", "cosewicCommonName", "legalCommonName",
               "cosewicScientificName", "legalScientificName",
               "cosewicReasonDes", "cosewicStatusCriteria", "cosewicStatusHis",
               "legalStatusHistory", "photoCopyright", "recordName")

all_species <- all_species %>%
  mutate(across(any_of(text_cols) & where(is.character), clean_html))

# Export
saveRDS(all_species,"data_processed/all_species_raw.rds")

# completion message for when running full data refresh
message(sprintf("Species extraction complete: %s records saved.", nrow(all_species)))
