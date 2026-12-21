################################################################################
# 01_build_species_master.R
#
# PURPOSE
#   Downloads every record from the SAR Registry species search API and saves
#   them as one table. This is the raw species list that later steps clean up.
#
# SOURCE   SAR Registry search API (SAR_ENDPOINT, authenticated with SAR_API_KEY)
# READS    nothing local
# WRITES   data_processed/all_species_raw.rds
# NEEDS    00_setup.R / 00_helpers.R (http_post_json, clean_html)
################################################################################

source('scripts/00_setup.R')

# Fetches one page of 100 records. The API is an Azure-style search endpoint
# that takes a POST body; `skip` is the offset, `count = TRUE` makes it return
# the total number of records.
get_species_page <- function(skip = 0, top = 100){
  payload <- list(count = TRUE, search = "*", searchMode = "all",
                  queryType = "full", skip = skip, top = top)
  http_post_json(endpoint, payload, headers = list(`api-key` = api_key))
}

# The first page is only used to read the total record count
first <- get_species_page(0)
total <- first[["@odata.count"]]

# Pages through the whole list, 100 records per request.
all_species <- purrr::map_dfr(
  seq(0, total - 1, by = 100),
  function(skip) get_species_page(skip)$value)

# Fail if the number of rows downloaded doesn't match what the API reported
stopifnot(nrow(all_species) == total)

# Guard against the endpoint pointing at the wrong dataset (a different API 
# would lack this column)
stopifnot("SAR_ENDPOINT returned the wrong data (no cosewicPopulation column)" =
            "cosewicPopulation" %in% names(all_species))

# Build record names
# recordName is the unique display name. Species with a named population get 
# "Common name - Population", e.g. several Atlantic Salmon populations.
all_species <- all_species %>%
  mutate(recordName = case_when(
    !is.na(cosewicPopulation) & cosewicPopulation != "" ~
        paste(commonName, "-", cosewicPopulation), TRUE ~ commonName))

# Keep only the columns later steps use. Note: both id and Id are selected, 
# because the API returns both.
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

# ranges is a list column; flatten it to text so it can be filtered and displayed
all_species <- all_species %>%
  mutate(range_text = purrr::map_chr(ranges, ~ paste(.x, collapse = "; ")))

# These fields contain HTML tags/entities from the registry; clean_html() strips them.
text_cols <- c("commonName", "cosewicCommonName", "legalCommonName",
               "cosewicScientificName", "legalScientificName",
               "cosewicReasonDes", "cosewicStatusCriteria", "cosewicStatusHis",
               "legalStatusHistory", "photoCopyright", "recordName")

all_species <- all_species %>%
  mutate(across(any_of(text_cols) & where(is.character), clean_html))

# Export
# Raw output; 02 builds the master table from it
saveRDS(all_species,"data_processed/all_species_raw.rds")

# completion message for when running full data refresh
message(sprintf("Species extraction complete: %s records saved.", nrow(all_species)))
