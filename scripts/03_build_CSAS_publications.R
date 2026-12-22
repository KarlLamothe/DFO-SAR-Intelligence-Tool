################################################################################
# 03_build_CSAS_publications.R
#
# PURPOSE
#   Downloads every CSAS (Canadian Science Advisory Secretariat) publication,
#   links each one to the species it mentions, flags those related to species
#   at risk, and looks up PDF links.
#
# SOURCE   CSAS API (https://csas-scas-api.dfo-mpo.gc.ca/api/publication)
# READS    data_processed/all_species_master.rds     (from 02)
#          data_processed/csas_pdf_lookup.rds         (cache, optional)
# WRITES   data_processed/csas_publications.csv
#          data_processed/csas_species_links.csv
#          data_processed/csas_pdf_lookup.rds         (cache)
# NEEDS    00_setup.R (http_get_json, fetch_valid_page, match_aliases, clean_html)
# NOTES    CSAS only has titles and meeting titles (no abstracts), so matching
#          is on titles. The PDF cache means only new publications are looked up.
################################################################################

source('scripts/00_setup.R')

#===============================================================================
# Helper Functions
#===============================================================================
# Downloads one page of English-language publications. size is the number of
# items per page; the download loop varies it so page boundaries move.
get_page_size <- function(page_index, size) {
  url <- paste0("https://csas-scas-api.dfo-mpo.gc.ca/api/publication?",
                "pageIndex=", page_index, "&pageSize=", size, "&language=En")
  http_get_json(url)$items
}

# Cleans up text so matching is reliable: unifies unicode forms, 
# turns non-breaking spaces into spaces, collapses whitespace
normalize_text <- function(x) {
  x %>%
    stringi::stri_trans_nfkc() %>%   # normalize unicode
    stringr::str_replace_all("\\u00A0", " ") %>%   # non-breaking spaces
    stringr::str_squish()            # collapse whitespace
}

#===============================================================================
# Download All CSAS Publications
#===============================================================================
# Pages can come back empty or short; fetch_valid_page() retries those.
# The paging can also skip or repeat publications, so the whole download is
# repeated until every unique id the API reports has been collected, using a 
# different page size each time
first <- http_get_json(
  "https://csas-scas-api.dfo-mpo.gc.ca/api/publication?pageIndex=0&pageSize=100&language=En")
total_count <- first$paginationInfo$totalCount

message("Downloading CSAS publications...")

# One full pass over every page at a given page size
download_csas_once <- function(size) {
  pages <- ceiling(total_count / size)
  map_dfr(0:(pages - 1), function(i){
    Sys.sleep(0.5)
    expected_full <- i < (pages - 1)
    fetch_valid_page(
      fetch    = function() get_page_size(i, size),
      is_valid = function(p) is.data.frame(p) && nrow(p) > 0 &&
        (!expected_full || nrow(p) == size),
      label    = sprintf("CSAS page %s/%s (size %s)", i + 1, pages, size))
  })
}

# The API's paging is unreliable: some publications come back twice and others
# are skipped, a different set each pass. Repeating the download with a different
# page size moves the page boundaries, so the union of unique ids across passes
# converges on the full set. The script stops if any are still missing.
page_sizes <- c(100, 37, 53, 71, 29, 83)

all_csas <- NULL
for (attempt in seq_along(page_sizes)) {
  all_csas <- bind_rows(all_csas, download_csas_once(page_sizes[attempt])) %>%
    distinct(id, .keep_all = TRUE)
  message(sprintf("CSAS attempt %s (page size %s): %s of %s unique publications.",
                  attempt, page_sizes[attempt], nrow(all_csas), total_count))
  if (nrow(all_csas) >= total_count) break
}

if (nrow(all_csas) < total_count) {
  stop(sprintf("CSAS: only %s unique publications of %s reported after %s attempts.",
               nrow(all_csas), total_count, attempt))
}

message(sprintf("Downloaded %s publications.", nrow(all_csas)))

#===============================================================================
# Extract Meeting Titles (all meetings, English and French)
#===============================================================================
# A publication can come from several meetings. Collapse each one's meeting titles 
# into a single " | "-separated string, in English or French (field)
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
# One row per publication. search_text is the lowercase text of all titles 
# (English and French) that match_aliases() searches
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
# Load Species Data - Master table from 02
#===============================================================================

all_species <- readRDS("data_processed/all_species_master.rds")

#===============================================================================
# Reformat previous names
#===============================================================================
# Previous names are stored as text that may be HTML-escaped (02 escapes them) 
# or in the form c("a", "b"). These functions turn them into a clean vector of 
# names. Population-only names such as "X population" are dropped as too generic to match
extract_previous_names <- function(x){
  if(is.na(x) || x == "" || grepl("^(character|list)\\(0?\\)$", x)){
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
  filter(grepl("[[:alpha:]]{3}", alias)) %>%
  # remove generic population-only aliases
  filter(!grepl(" population$| populations$", alias, ignore.case = TRUE)) %>%
  distinct(species_id, alias, .keep_all = TRUE)

# reformat previous scientific names
extract_previous_scientific_names <- function(x){
  if(is.na(x) || x == "" || grepl("^(character|list)\\(0?\\)$", x)){
    return(character(0))
  }
  # decode encoded HTML entities
  x <- gsub("&lt;", "<", x)
  x <- gsub("&gt;", ">", x)
  if(grepl("^c\\(", x)){
    # The text is R vector syntax; evaluating it is acceptable only because 
    # it comes from the registry API, not from user input.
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
# Stacks every name a species is known by (common, COSEWIC, legal, previous) into 
# one table with its source. alias_source decides the match confidence 
# (see alias_confidence in 00_helpers.R).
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
# One row per (publication, alias) hit. Takes a few minutes
matches <- match_aliases(csas_publications, species_aliases)

#===============================================================================
# Species-at-Risk Publication Flags
#===============================================================================
# sar_related marks publications whose titles mention species-at-risk topics, 
# even if no species name matched. These still get PDF links
sar_terms <- c("recovery potential", "recovery potential assessment",
               "species at risk", "allowable harm", "science response",
               "critical habitat", "residence description")

csas_publications <- csas_publications %>%
  mutate(sar_related = str_detect(search_text, paste(sar_terms, collapse = "|")))

#===============================================================================
# Coverage Summary
#===============================================================================
# Diagnostic only: matches per species. Not saved or used later
species_coverage <- all_species %>%
  transmute(species_id = id, species_name = recordName) %>%
  left_join(matches %>%
      count(species_id), by = "species_id") %>%
  mutate(n = replace_na(n, 0))

#===============================================================================
# Get the URLS
#===============================================================================
# The list API doesn't include PDF links, so each publication is fetched 
# individually. Only matched or SAR-related publications are looked up, and 
# results are cached in csas_pdf_lookup.rds. Failed lookups are not cached, 
# so they are retried on the next run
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
# Saved for 08, which copies them into the app's data.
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
