################################################################################
# 06_build_document_inventory.R
#
# PURPOSE
#   Builds the list of official SAR Registry documents (recovery strategies,
#   action plans, management plans, COSEWIC reports, etc.) for each species,
#   with a download link and a simplified planning-document type.
#
# SOURCE   SAR Registry document search API (SAR_DOCUMENT_ENDPOINT)
# READS    data_processed/all_species_master.rds     (from 02)
# WRITES   data_processed/all_species_documents.csv
# NEEDS    00_setup.R (http_post_json, parse_attachments, clean_html)
# NOTES    One document can list several species and several attachments, so
#          the output has one row per species x document x attachment.
################################################################################

source("scripts/00_setup.R")
species_master <- readRDS("data_processed/all_species_master.rds")

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# Helpers
# Download the document index and define the helper that picks one main type per document
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# Fetches one page of 100 documents (same API style as 01)
get_document_page <- function(skip = 0, top = 100){
  payload <- list(count = TRUE, search = "*", searchMode = "all",
                  queryType = "full", skip = skip, top = top)
  http_post_json(document_endpoint, payload,
                 headers = list(`api-key` = api_key))
}

# first request gives the total, so we don't guess the range
first <- get_document_page(0)
total <- first[["@odata.count"]]

# A document can have several types. Returns the most important one using the
# priority list below (planning documents first, consultation last), or NA.
get_primary_document_type <- function(x){
  priority <- c("RECOVERY_STRATEGY", "ACTION_PLAN", "MANAGEMENT_PLAN",
    "COSEWIC_ASSESSMENTS_AND_STATUS_REPORTS", "COSEWIC_ANNUAL_REPORTS",
    "RESPONSE_STATEMENTS", "CRITICAL_HABITAT_ORDERS", "RESIDENCE_DESCRIPTIONS",
    "CONSULTATION_DOCUMENTS")
  hit <- priority[
    priority %in% x
  ]
  if(length(hit) == 0){
    return(NA_character_)
  }
  hit[1]
}

# Download the whole index, then check the row count matches the total
documents_raw <- purrr::map_dfr(
  seq(0, total - 1, by = 100),
  function(skip) get_document_page(skip)$value)

stopifnot(nrow(documents_raw) == total)

# Each document has attachments stored as JSON strings (see parse_attachments).
# Flatten them to one row per attachment. Documents with no readable
# attachments keep one row of NAs so they aren't lost.
attachment_info <- purrr::map_dfr(
  seq_len(nrow(documents_raw)),
  function(i){
    attachments <- parse_attachments(
      documents_raw$attachments[[i]])
    if(is.null(attachments)){
      return(
        tibble(document_id = documents_raw$id[i],
               attachment_title = NA_character_,
               attachment_date = NA_character_,
               file = NA_character_,
               html = NA_character_))}
    attachments <- attachments %>%
      mutate(html = if(!"html" %in% names(.)) NA_character_ else html,
             file = if(!"file" %in% names(.)) NA_character_ else file)
    attachments %>%
      transmute(document_id = documents_raw$id[i],
                attachment_title = attachmentTitle,
                attachment_date = attachmentPublicationDate,file, html)})

# Attachment file names are relative; prepend the registry's file storage address
file_base <- "https://ecprccsarstacct.z9.web.core.windows.net/files/"
attachment_info <- attachment_info %>%
  mutate(document_url = paste0(file_base, file))

# Join documents to their attachments, expand so each species the document
# covers has its own row, keep only species in the master table, and add names,
# statuses and the main document type.
species_documents <- documents_raw %>%
  left_join(attachment_info, by = c("id" = "document_id")) %>%
  rename(document_id = id) %>%
  unnest_longer(species, values_to = "species_id") %>%
  filter(species_id %in% species_master$id) %>%
  left_join(species_master %>%
              select(id,record_name,common_name,scientific_name,
                     sara_status,cosewic_status), by = c("species_id" = "id")) %>%
  mutate(primary_document_type = 
           purrr::map_chr(documentTypeId, get_primary_document_type))

# Strip HTML from the text fields.
species_documents <- species_documents %>%
  mutate(across(c(documentTitle, documentDescription, attachment_title),
                clean_html))

# build document type summary|
# Diagnostic only; not saved or used later.
document_types <- species_documents %>%
  select(document_id, documentTypeId) %>%
  unnest_longer(documentTypeId)

# Count of documents per species. Only used by the commented-out export below
species_document_summary <- species_documents %>%
  distinct(species_id, document_id) %>%
  count(species_id, name = "n_documents") %>%
  left_join(species_master, by = c("species_id" = "id"))

# documentTypeId is a list column; flatten to "A; B" text so it can be written to CSV
species_documents <- species_documents %>%
  mutate(documentTypeId = purrr::map_chr(documentTypeId, ~ paste(.x, collapse = "; ")))

## export
species_documents_export <- species_documents %>%
  select(species_id,record_name,common_name,scientific_name,sara_status,
         cosewic_status,document_id,documentTypeId,primary_document_type,documentTitle,
         documentDescription,documentCreateDate,attachment_title,
         attachment_date,document_url)

## change to title case rather than all caps
species_documents_export <- species_documents_export %>%
  mutate(across(c(documentTypeId, primary_document_type), ~ .x %>%
      str_replace_all("_", " ") %>% str_to_title()))

# Simplifies the document into a planning category, mainly from its attachment
# title. Order matters: the first rule that matches wins, so "Recovery Strategy
# and Action Plan" is tested before plain "Recovery Strategy" or "Action Plan".
species_documents_export <- species_documents_export %>%
  mutate(planning_document_type = case_when(
      grepl(
        "Report on the Progress|Progress Towards the Implementation|Implementation Report",
        attachment_title, ignore.case = TRUE) ~ "Progress Report",
      
      primary_document_type == "Cosewic Assessments And Status Reports" ~
        "COSEWIC Assessment",
      
      grepl("Recovery Strategy and Action Plan", attachment_title,
            ignore.case = TRUE) ~ "Recovery Strategy & Action Plan",
      
      grepl("Recovery Strategy", attachment_title,
            ignore.case = TRUE) ~ "Recovery Strategy",
      
      grepl("Action Plan", attachment_title,
            ignore.case = TRUE) ~ "Action Plan",
      
      grepl("Management Plan", attachment_title,
            ignore.case = TRUE) ~ "Management Plan",
      
      TRUE ~ NA_character_))

# Drops "proposed" planning documents when a final version of the same type exists for the species.
species_documents_export <- species_documents_export %>%
  mutate(is_proposed = grepl("proposed", attachment_title, ignore.case = TRUE)) %>%
  group_by(record_name, planning_document_type) %>%
  filter(!(is_proposed & any(!is_proposed))) %>%
  ungroup() %>%
  select(-is_proposed)

write_csv(species_documents_export, "data_processed/all_species_documents.csv")
#write_csv(species_document_summary, "data_processed/all_species_document_summary.csv")

message(
  paste0(
    "Document extraction complete.\n",
    "- Species with documents: ", n_distinct(species_documents_export$species_id), "\n",
    "- File written: all_species_documents.csv"))
