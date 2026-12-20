################################################################################
# LOAD DATA
################################################################################
# These RDS files are generated during data processing and contain:
# species_master:
#   One record per species / designatable unit (DU).
#   Includes status, taxonomy, range, image metadata, etc.
# species_profiles:
#   Species profile text scraped from Registry species pages.
#   Includes description, habitat, biology, threats, population information.
# species_documents:
#   Recovery planning and registry documents associated with each DU.
################################################################################
species_data        <- readRDS("data/species_master.rds")
species_master      <- species_data$data
scrape_date         <- species_data$scrape_date
species_profiles    <- readRDS("data/species_profiles.rds")
species_documents   <- readRDS("data/species_documents.rds")
csas_publications   <- readRDS("data/csas_publications.rds")
csas_species_links  <- readRDS("data/csas_species_links.rds")
other_publications  <- readRDS("data/all_science_publications.rds")
other_species_links <- readRDS("data/all_species_links.rds")

################################################################################
# APPLICATION DATASETS
################################################################################
target_status <- c("Endangered", "Threatened", "Extirpated", "Special Concern")

species_master_app <- species_master %>%
  filter(sara_status %in% target_status | cosewic_status %in% target_status) %>%
  mutate(sara_status = case_when(sara_status %in% c("No Data", NA_character_) ~ "No Status",
                                 TRUE ~ sara_status),
         listing_status = case_when(sara_status %in% target_status ~ "SARA Listed",
                                    currentGicDecisionId == "Pending" ~ "Under Consideration",
                                    currentGicDecisionId == "Not to list" ~ "Not Listed",
                                    currentGicDecisionId == "Refer back" ~ "Referred Back",
                                    cosewic_status %in% target_status ~ "COSEWIC Assessed",
                                    TRUE ~ "Other"))

################################################################################
# IMAGE FILE REFERENCES
# Local species images are stored in: www/images/
# Image filenames follow: "Atlantic Whitefish" -> "atlantic_whitefish.jpg"
################################################################################
species_master_app <- species_master_app %>%
  mutate(image_file = paste0(common_name %>%
                               tolower() %>%
                               gsub(" ", "_", .),".jpg"))

################################################################################
# CSAS and SCIENCE SPECIES LOOKUP
################################################################################
csas_species_links <- csas_species_links %>%
  left_join(species_master %>%
              select(species_id = id,
                     common_name,
                     scientific_name),
            by = "species_id")

################################################################################
# RANGE, SARA STATUS, PANEL STYLE FILTER OPTIONS
################################################################################
range_choices <- c("All", sort(unique(
  unlist(strsplit(paste(species_master_app$range_text,
                        collapse = "; "),"; ")))))

taxa_choices <- c("Molluscs", unique(species_master_app$taxonomy_display))
taxa_choices <- c("All", sort(unique(taxa_choices)))

listing_status_levels <- c("SARA Listed", "Under Consideration", "COSEWIC Assessed", 
                           "Referred Back", "Not Listed")

sara_status_levels <- c("Extirpated", "Endangered", "Threatened",
                        "Special Concern", "No Status")

sara_choices <- c( "All", sara_status_levels)

listing_choices <- c("All", 
                     listing_status_levels[listing_status_levels %in%
                                             unique(species_master_app$listing_status)])