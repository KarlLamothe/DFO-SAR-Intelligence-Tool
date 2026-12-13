#===============================================================================
# CSAS Publications Extraction and SAR Species Matching
#
# Purpose:
#   1. Download all CSAS publications from the CSAS API
#   2. Build a searchable publication database
#   3. Create species aliases from SAR Registry species records
#   4. Match CSAS publications to SAR species
#   5. Flag SAR-related CSAS publications (RPA, critical habitat, etc.)
#
# Outputs:
#   csas_publications
#   species_aliases
#   matches

source('scripts/00_setup.R')

#===============================================================================
# Helper Functions
#===============================================================================
# Download a single page of CSAS publications
get_csas_page <- function(page_index = i) {
  url <- paste0("https://csas-scas-api.dfo-mpo.gc.ca/api/publication?",
                "pageIndex=", page_index, "&pageSize=100&language=En")
  http_get_json(url)$items
}

# Helper to get URLS
get_csas_details <- function(publication_id) {
  url <- paste0("https://csas-scas-api.dfo-mpo.gc.ca/api/publication/",
    publication_id)
  tryCatch(fromJSON(url), error = function(e) NULL)
}

# normalize the text
normalize_text <- function(x) {
  x %>%
    stringi::stri_trans_nfkc() %>%   # normalize unicode
    stringr::str_replace_all("\\u00A0", " ") %>%   # non-breaking spaces
    stringr::str_squish()            # collapse whitespace
}

#===============================================================================
# Download All CSAS Publications
#===============================================================================

first <- http_get_json(
  "https://csas-scas-api.dfo-mpo.gc.ca/api/publication?pageIndex=0&pageSize=100&language=En")
page_count  <- first$paginationInfo$pageCount
total_count <- first$paginationInfo$totalCount

message("Downloading CSAS publications...")

all_csas <- map_dfr(0:(page_count - 1), function(i){
  Sys.sleep(0.5)
  expected_full <- i < (page_count - 1)
  fetch_valid_page(
    fetch    = function() get_csas_page(page_index = i),
    is_valid = function(p) is.data.frame(p) && nrow(p) > 0 &&
      (!expected_full || nrow(p) == 100),
    label    = sprintf("CSAS page %s/%s", i + 1, page_count))
})

n_before <- nrow(all_csas)
all_csas <- distinct(all_csas, id, .keep_all = TRUE)
message(sprintf("CSAS: dropped %s duplicate rows returned by the API.",
                n_before - nrow(all_csas)))
stopifnot(n_before == total_count)   # every listed row was fetched

message(sprintf("Downloaded %s publications.", nrow(all_csas)))

#===============================================================================
# Extract Meeting Titles (all meetings, English and French)
#===============================================================================

collapse_titles <- function(info, field) {
  map_chr(info, function(x) {
    if (length(x) == 0) return(NA_character_)
    v <- unique(na.omit(x$meetingTitle[[field]]))
    if (length(v) == 0) NA_character_ else paste(v, collapse = " | ")
  })
}

meeting_titles    <- collapse_titles(all_csas$associatedMeetingInfo, "english")
meeting_titles_fr <- collapse_titles(all_csas$associatedMeetingInfo, "french")

title_fr <- normalize_text(clean_html(all_csas$title$french))

#===============================================================================
# Build Publication Database
#===============================================================================

csas_publications <- tibble(
  publication_id     = all_csas$id,
  publication_number = all_csas$publicationNumber,
  publication_date   = as.Date(all_csas$publishedDate),
  publication_year   = all_csas$publishedYear,
  publication_type   = all_csas$series$title$english,
  title              = normalize_text(clean_html(all_csas$title$english)),
  meeting_title      = normalize_text(clean_html(meeting_titles))) %>%
  mutate(search_text = str_to_lower(paste(
    title, meeting_title, title_fr,
    normalize_text(clean_html(meeting_titles_fr)))))

#===============================================================================
# Load Species Data
#===============================================================================

all_species <- readRDS("data_processed/all_species_master.rds")

#===============================================================================
# Reformat previous names
#===============================================================================
# reformat previous common names
extract_previous_names <- function(x){
  if(is.na(x) || x == "" || x == "character(0)"){
    return(character(0))
  }
  # decode html entities
  x <- gsub("&lt;", "<", x)
  x <- gsub("&gt;", ">", x)
  # remove html tags
  x <- gsub("<[^>]+>", "", x)
  # handle c("a","b","c") format
  if(grepl("^c\\(", x)){
    out <- tryCatch(eval(parse(text = x)), error = function(e) character(0))
    out <- gsub('\\"', "", out)
    return(trimws(out))
  }
  trimws(x)
}

previous_aliases <- all_species %>%
  select(species_id = id, species_name = recordName, previous_common_name) %>%
  rowwise() %>%
  mutate(alias = list( extract_previous_names(previous_common_name))) %>%
  unnest(alias) %>%
  mutate(alias_source = "previous_common") %>%
  mutate(alias = normalize_text(alias)) %>%
  filter(!is.na(alias), alias != "") %>%
  # remove generic population-only aliases
  filter(!grepl(" population$| populations$", alias, ignore.case = TRUE)) %>%
  distinct(species_id, alias, .keep_all = TRUE)

# reformat previous scientific names
extract_previous_scientific_names <- function(x){
  if(is.na(x) || x == "" || x == "character(0)"){
    return(character(0))
  }
  # decode encoded HTML entities
  x <- gsub("&lt;", "<", x)
  x <- gsub("&gt;", ">", x)
  if(grepl("^c\\(", x)){
    out <- tryCatch(eval(parse(text = x)), error = function(e) character(0))
  } else {
    out <- x
  }
  # remove html tags
  out <- gsub("<[^>]+>", "", out)
  # remove escaped quotes
  out <- gsub('\\"', "", out)
  out <- trimws(out)
  out
}

previous_scientific_aliases <- all_species %>%
  select(species_id = id, species_name = recordName, previous_scientific_name) %>%
  rowwise() %>%
  mutate(alias = list(extract_previous_scientific_names(
     previous_scientific_name))) %>%
  unnest(alias) %>%
  mutate(alias_source = "previous_scientific") %>%
  mutate(alias = normalize_text(alias)) %>%
  filter(!is.na(alias), alias != "") %>%
  distinct(species_id, alias, .keep_all = TRUE)

#===============================================================================
# Build Species Alias Table
#===============================================================================

species_aliases <- bind_rows(
  all_species %>%
    select(species_id = id, species_name = recordName, alias = commonName) %>%
    mutate(alias_source = "common"),
  all_species %>%
    select(species_id = id, species_name = recordName, alias = cosewicCommonName) %>%
    mutate(alias_source = "cosewic_common"),
  all_species %>%
    select(species_id = id, species_name = recordName, alias = legalCommonName) %>%
    mutate(alias_source = "legal_common"),
  all_species %>%
    select(species_id = id, species_name = recordName, alias = cosewicScientificName) %>%
    mutate(alias_source = "cosewic_scientific"),
  all_species %>%
    select(species_id = id, species_name = recordName, alias = legalScientificName) %>%
    mutate(alias_source = "legal_scientific"),
  previous_aliases,
  previous_scientific_aliases) %>%
  filter(!is.na(alias), alias != "") %>%
  mutate(alias = normalize_text(alias)) %>%
  distinct(species_id, alias, .keep_all = TRUE)

#===============================================================================
# Species-Publication Matching
#===============================================================================

matches <- match_aliases(csas_publications, species_aliases)

#===============================================================================
# Species-at-Risk Publication Flags
#===============================================================================

sar_terms <- c("recovery potential", "recovery potential assessment",
               "species at risk", "allowable harm", "science response",
               "critical habitat", "residence description")

csas_publications <- csas_publications %>%
  mutate(sar_related = str_detect(search_text, paste(sar_terms, collapse = "|")))

#===============================================================================
# Coverage Summary
#===============================================================================

species_coverage <- all_species %>%
  transmute(species_id = id, species_name = recordName) %>%
  left_join(matches %>%
      count(species_id), by = "species_id") %>%
  mutate(n = replace_na(n, 0))

#===============================================================================
# Get the URLS
#===============================================================================

pdf_candidates <- bind_rows(
  matches %>%
    select(publication_id),
  csas_publications %>%
    filter(sar_related) %>%
    select(publication_id)) %>%
  distinct()

get_csas_pdf <- function(publication_id) {
  x <- tryCatch(
    http_get_json(paste0("https://csas-scas-api.dfo-mpo.gc.ca/api/publication/",
                         publication_id)),
    error = function(e) NULL)
  if (is.null(x)) return(list(ok = FALSE, pdf_url = NA_character_))
  
  docs <- x$publicationDocuments
  pdf <- if (is.data.frame(docs) && nrow(docs) > 0 && "pdfUrl" %in% names(docs)) {
    docs$pdfUrl[1]
  } else NA_character_
  if (length(pdf) == 0 || is.na(pdf) || pdf == "") pdf <- NA_character_
  
  list(ok = TRUE, pdf_url = pdf)
}

cache_path <- "data_processed/csas_pdf_lookup.rds"
cached <- if (file.exists(cache_path)) {
  readRDS(cache_path)
} else {
  tibble(publication_id = character(), pdf_url = character())
}

todo <- setdiff(pdf_candidates$publication_id, cached$publication_id)
message(sprintf("PDF lookup: %s cached, %s to fetch.", nrow(cached), length(todo)))

fetched <- bind_rows(
  tibble(publication_id = character(), pdf_url = character(), ok = logical()),
  purrr::map_dfr(seq_along(todo), function(i) {
    if (i %% 50 == 0) message(sprintf("%s / %s", i, length(todo)))
    Sys.sleep(0.2)
    res <- get_csas_pdf(todo[i])
    tibble(publication_id = todo[i], pdf_url = res$pdf_url, ok = res$ok)
  }))

message(sprintf("PDF lookup: %s failed and will be retried next run.",
                sum(!fetched$ok)))

pdf_lookup <- bind_rows(cached, fetched %>% filter(ok) %>% select(-ok)) %>%
  distinct(publication_id, .keep_all = TRUE)
saveRDS(pdf_lookup, cache_path)

csas_publications <- csas_publications %>%
  left_join(pdf_lookup, by = "publication_id")

#===============================================================================
# Export Results
#===============================================================================

write.csv(csas_publications, "data_processed/csas_publications.csv", row.names = FALSE)
write.csv(matches, "data_processed/csas_species_links.csv", row.names = FALSE)

message(sprintf(
  "CSAS extraction complete: %s publications, %s species-publication matches.",
  nrow(csas_publications), nrow(matches)))

#===============================================================================
# Summary stats
#===============================================================================

message(sprintf("Downloaded %s CSAS publications.", nrow(csas_publications)))
message(sprintf("Matched %s publications to SAR species.", n_distinct(matches$publication_id)))
message(sprintf("Identified %s SAR-related publications.", sum(csas_publications$sar_related)))
