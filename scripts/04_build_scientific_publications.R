################################################################################
# 04_build_scientific_publications.R
#
# PURPOSE
#   Collects DFO and Canadian Wildlife Service technical reports and links
#   them to SAR species.
#
# SOURCES
#   - publications.gc.ca catalogue (CWS series + DFO Technical/Manuscript/Data)
#   - DFO Science library (Summon API; full-text reports only)
#
# READS    data_processed/all_species_master.rds
# WRITES   data_processed/all_science_publications.rds
#          data_processed/all_species_links.rds
#          data_processed/all_science_publications.csv
# NEEDS    00_helpers.R (http_get_text, http_get_json, match_aliases)
#
# NOTES
#   - The same report can appear in both sources; the catalogue copy is dropped
#     when its cleaned title matches a library title.
#   - Summon's page_count and record_count are unreliable, so the library
#     scraper pages until the API returns an empty page.
################################################################################

source('scripts/00_setup.R')

# Master SAR species table built in 01-02. One row per SAR Registry record
# (so a species with several populations has several rows).

all_species <- readRDS("data_processed/all_species_master.rds")

#===============================================================================
# Reformat previous names
#===============================================================================
# Old and alternate names are stored in the registry as HTML-escaped text or
# as an R-style c("a","b") string. These helpers turn each cell into a plain
# character vector so every old name can be used as a search alias.

# reformat previous common names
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

# One row per (species, old common name). Population-only names ("... population")
# are dropped because they match far too many unrelated titles.
previous_aliases <- all_species %>%
  select(species_id = id, species_name = recordName, previous_common_name) %>%
  rowwise() %>%
  mutate(alias = list( extract_previous_names(previous_common_name))) %>%
  unnest(alias) %>%
  mutate(alias_source = "previous_common") %>%
  mutate(alias = stringr::str_squish(alias)) %>%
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

# Same idea for old Latin names. Taxonomic revisions mean reports often use a
# former name, so these are important for older literature.
previous_scientific_aliases <- all_species %>%
  select(species_id = id, species_name = recordName, previous_scientific_name) %>%
  rowwise() %>%
  mutate(alias = list(extract_previous_scientific_names(
    previous_scientific_name))) %>%
  unnest(alias) %>%
  mutate(alias_source = "previous_scientific") %>%
  mutate(alias = stringr::str_squish(alias)) %>%
  filter(!is.na(alias), alias != "") %>%
  filter(grepl("[[:alpha:]]{3}", alias)) %>%
  distinct(species_id, alias, .keep_all = TRUE)

#===============================================================================
# Build Species Alias Table
#===============================================================================
# Every name a report might use for a species, stacked into one long table.
# `alias_source` records where each name came from; match_aliases() uses it to
# set the match confidence (Latin names = High, common names = Medium).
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
  mutate(alias = stringr::str_squish(alias)) %>%
  distinct(species_id, alias, .keep_all = TRUE)

################################################################################
################################################################################
# CWS Series
# publications.gc.ca catalogue. Covers the Canadian Wildlife Service series
# plus the DFO Technical, Manuscript and Data report series. Catalogue
# records carry only a title and catalogue number, so matching is title-only.
################################################################################
################################################################################
# series_id comes from the catalogue URL (publications.gc.ca/site/eng/<id>/...).
# The last three use the same names as the DFO Science library series so the
# app's series filter shows one combined list.
cws_series <- tribble(
  ~series_id, ~series_name,
  "9.504438", "Technical report series",
  "9.514489", "Occasional papers",
  "9.859941", "Wildlife management bulletin",
  "9.504449", "Technical Reports",
  "9.505211", "Manuscript Reports",
  "9.505124", "Data Reports")

get_cws_page <- function(series_id, page = 1){
  http_get_text(sprintf(
    "https://publications.gc.ca/site/eng/%s/issues.html?page=%s&results_per_page=10&sort=catalogue_number&order=descending",
    series_id, page))
}

# Reads one catalogue results page. Returns publication_id + title; an empty
# tibble means the page had no results (the caller treats that as a failure).
parse_cws_page <- function(html){
  doc   <- rvest::read_html(html)
  items <- rvest::html_elements(doc, "ol.list-unstyled > li > a.h5")
  
  if(length(items) == 0){
    return(tibble(publication_id = character(), title = character()))
  }
  
  xml2::xml_remove(rvest::html_elements(items, "span.wb-inv"))  # hidden catalogue number
  
  tibble(publication_id = stringr::str_match(
      rvest::html_attr(items, "href"), "/(9\\.[0-9]+)/publication")[, 2],
    title = stringr::str_squish(rvest::html_text(items)))
}

# Reads the "N issues for ..." count from page 1, used to work out how many
# pages the series has. Returns NA if the page layout changes.
extract_total_results <- function(html){
  txt <- rvest::html_text(rvest::read_html(html))
  as.numeric(gsub(",", "", stringr::str_match(
    txt, "([0-9][0-9,]*)\\s*issues\\s+for")[, 2]))
}

# Fetches one page and checks it returned the expected number of items.
# The site occasionally returns an empty or short page under load, so this
# retries with growing waits (5, 20, 45, 80, 125 s). Returns NULL, not an error,
# if every try fails, so one bad page can't kill the whole scrape.
get_cws_page_checked <- function(series_id, series_name, page, expected,
                                 first_html = NULL, max_tries = 5){
  for(k in seq_len(max_tries)){
    html <- if(page == 1 && k == 1 && !is.null(first_html)) first_html
    else tryCatch(get_cws_page(series_id, page), error = function(e) NULL)
    
    items <- if(is.null(html)) NULL else parse_cws_page(html)
    if(!is.null(items) && nrow(items) == expected) return(items)
    
    message(sprintf("  [%s] page %s gave %s of %s items; retry %s/%s",
                    series_name, page,
                    if(is.null(items)) "no response" else nrow(items),
                    expected, k, max_tries))
    Sys.sleep(5 * k^2)    # 5, 20, 45, 80, 125 seconds
  }
  warning(sprintf("[CWS %s] page %s still gave the wrong item count after %s tries; skipping for now.",
                  series_name, page, max_tries))
  NULL
}

# Scrapes one whole series: validates page 1, fetches every page, retries failed
# pages once after a pause, and aborts only if more than 3 pages 
# (or 2% of the series, whichever is larger) and missing. Missing pages are 
# filled in by the next scheduled refresh.
get_cws_series <- function(series_id, series_name){
  first_page <- fetch_valid_page(
    fetch    = function() get_cws_page(series_id, 1),
    is_valid = function(h) !is.na(extract_total_results(h)) &&
      nrow(parse_cws_page(h)) > 0,
    label    = sprintf("CWS %s first page", series_name))
  total <- extract_total_results(first_page)
  if(is.na(total)){
    stop(sprintf("[CWS %s] couldn't read total results; page layout may have changed.",
                 series_name))
  }
  n_pages <- ceiling(total / 10)
  expected_for <- function(i) if(i < n_pages) 10 else total - 10 * (n_pages - 1)
  
  pages <- purrr::map(seq_len(n_pages), function(i){
    message(sprintf("%s page %s/%s", series_name, i, n_pages))
    Sys.sleep(1)
    get_cws_page_checked(series_id, series_name, i, expected_for(i),
                         first_html = first_page)
  })
  
  failed <- which(purrr::map_lgl(pages, is.null))
  if(length(failed) > 0){
    message(sprintf("[%s] retrying %s failed pages after a 60s pause", series_name, length(failed)))
    Sys.sleep(60)
    for(i in failed){
      Sys.sleep(2)
      pages[[i]] <- get_cws_page_checked(series_id, series_name, i, expected_for(i))
    }
  }
  
  missing <- sum(purrr::map_lgl(pages, is.null))
  if(missing > max(3, 0.02 * n_pages)){
    stop(sprintf("[CWS %s] %s of %s pages could not be fetched.", series_name, missing, n_pages))
  }
  if(missing > 0){
    warning(sprintf("[CWS %s] %s pages missing; the next refresh will fill them in.",
                    series_name, missing))
  }
  
  out <- purrr::list_rbind(pages)
  
  if(anyDuplicated(out$publication_id)){
    stop(sprintf("[CWS %s] duplicate publication IDs across pages; the site paging is unstable.",
                 series_name))
  }
  dplyr::mutate(out, publication_series = series_name)
}

#===============================================================================
# scrape
#===============================================================================
# Slow step (~5,000 records, 10 per page). Don't re-run it while testing the
# steps below; keep `cws_publications` in the session.
cws_publications <- map2_dfr(cws_series$series_id, cws_series$series_name,
                             get_cws_series)
count(cws_publications, publication_series)

# search_text is what match_aliases() searches. publication_url points at the
# catalogue page (no PDF link is available from this source).
cws_publications <- cws_publications %>%
  mutate(search_text = stringr::str_to_lower(paste(title, publication_id)),
         publication_source = if_else(
           publication_series %in% c("Technical Reports", "Manuscript Reports", "Data Reports"),
           "Government of Canada Publications",
           "Canadian Wildlife Service"))

cws_publications <- cws_publications %>%
  mutate(publication_url = sprintf(
      "https://publications.gc.ca/site/eng/%s/publication.html", publication_id))

#===============================================================================
# Matching CWS publications to SAR species
#===============================================================================
# Link catalogue records to species by name (see 00_helpers.R: match_aliases).
cws_matches <- match_aliases(cws_publications, species_aliases)

#saveRDS(cws_publications,"data_processed/cws_publications.rds")
#saveRDS(cws_matches,"data_processed/cws_species_links.rds")

################################################################################
################################################################################
# DFO SERIES
# DFO Science library (Summon API). Only reports with online full text are
# listed here, so this is a subset of what the catalogue above contains.
################################################################################
################################################################################
# One search URL per series. The page number is swapped in by get_fsln_page().
report_series <- tibble::tribble(
  ~series_name, ~base_url,
  
  "Technical Reports",
  "https://dfo-mpo.summon.serialssolutions.com/api/search?screen_res=W1018H1142&__refererURL=&pn=1&ho=t&include.ft.matches=t&fvf%5B%5D=Library%2CDFO-MPO%2Cf&fvf%5B%5D=IsFullText%2Ctrue%2Cf&l=en&q=(PublicationSeriesTitle%3A(Canadian%20technical%20report%20of%20fisheries%20and%20aquatic%20sciences))%20OR%20(PublicationSeriesTitle%3A(Rapport%20technique%20canadien%20des%20sciences%20halieutiques%20et%20aquatiques))%20OR%20(ISSN%3A(07066457%20OR%2014885379%20OR%2007066570%20OR%201488545X))&sort=PublicationDate%3Adesc",
  
  "Manuscript Reports",
  "https://dfo-mpo.summon.serialssolutions.com/api/search?screen_res=W1018H1142&__refererURL=https%3A%2F%2Ffsl-bsf.scitech.gc.ca%2F&pn=1&ho=t&include.ft.matches=f&fvf%5B%5D=IsFullText%2Ctrue%2Cf&l=en&q=(%5C(%5C(PublicationSeriesTitle%3A%5C(%5C%5C(Canadian%20manuscript%20report%20of%20fisheries%20and%20aquatic%20sciences%5C%5C)%20OR%20%5C%5C(Rapport%20manuscrit%20canadien%20des%20sciences%20halieutiques%20et%20aquatiques%5C%5C)%5C)%20OR%20%5C(IssnAll%3A%5C(%22%5C%5C(07066589%20OR%2014885468%20OR%2007066473%20OR%2014885387%5C%5C)%22%5C)%5C)%5C))%20NOT%20(PublicationSeriesTitle%3A(Canadian%20technical%20report%20of%20fisheries%20and%20aquatic%20sciences)",
  
  "Data Reports",
  "https://dfo-mpo.summon.serialssolutions.com/api/search?screen_res=W1018H1142&__refererURL=&pn=1&ho=t&include.ft.matches=t&fvf%5B%5D=SourceType%2CLibrary%20Catalog%2Cf&fvf%5B%5D=Library%2CDFO-MPO%2Cf&fvf%5B%5D=IsFullText%2Ctrue%2Cf&l=en&q=(ISSN%3A(07066465%20OR%2014885395%20OR%2007066597%20OR%2014885506))%20OR%20(PublicationSeriesTitle%3A(Canadian%20data%20report%20of%20fisheries%20and%20aquatic%20sciences))%20OR%20(PublicationSeriesTitle%3A(Rapport%20statistique%20canadien%20des%20sciences%20halieutiques%20et%20aquatiques))&sort=PublicationDate%3Adesc"
)

get_fsln_page <- function(url, page){
  page_url <- gsub("pn=[0-9]+", paste0("pn=", page), url)
  http_get_json(page_url, rate = 0.5)   # one request every 2 seconds
}

# Summon's page_count and record_count are unreliable (they shrink as you page,
# and some records appear on two pages), so this pages until the API returns
# no documents, after 3 retries. Duplicates are removed later.
get_fsln_series <- function(url, series_name){
  pages <- list()
  i <- 1
  repeat {
    message(sprintf("%s page %s", series_name, i))
    Sys.sleep(runif(1, 1, 2))
    
    docs <- NULL
    for(k in 1:3){
      page <- tryCatch(get_fsln_page(url, i), error = function(e) NULL)
      if(!is.null(page) && is.data.frame(page$documents) && nrow(page$documents) > 0){
        docs <- page$documents
        break
      }
      Sys.sleep(5 * k^2)     # 5, 20, 45 seconds before giving up on this page
    }
    
    if(is.null(docs)) break   # still empty after 3 tries: treat as the end of the series
    pages[[i]] <- docs
    i <- i + 1
  }
  
  out <- dplyr::bind_rows(pages) %>% dplyr::mutate(report_series = series_name)
  message(sprintf("[%s] scraped %s rows over %s pages", series_name, nrow(out), i - 1))
  out
}

#===============================================================================
# Scrape
#===============================================================================
all_reports <- purrr::map2_dfr(report_series$base_url,
                               report_series$series_name,
                               get_fsln_series)
#saveRDS(all_reports,"data_processed/data_manuscript_tech_reports.rds")

# Rename Summon fields to the shared publication schema. Repeated IDs are
# dropped; the same report can appear on two pages of the results.
fsln_publications <- all_reports %>%
  transmute(publication_id = external_document_id, title,
    publication_series = publication_series_title,
    publication_year = publication_years,
    publication_date, snippet, abstracts, subject_terms,
    pdf_url = purrr::map_chr(uris, ~ if(length(.x) > 0) .x[1] else NA_character_),
    report_series)

# Summon sometimes returns the same record on two pages
fsln_publications <- fsln_publications %>%
  distinct(publication_id, .keep_all = TRUE)

fsln_publications <- fsln_publications %>%
  mutate(publication_source = "DFO Science")

fsln_publications <- fsln_publications %>%
  mutate(subject_text = purrr::map_chr(subject_terms, ~ paste(.x, collapse = " ")),
         search_text = stringr::str_to_lower(
           paste(title, snippet, abstracts, subject_text)))

fsln_publications_export <- fsln_publications %>%
  mutate(across(where(is.list), ~ purrr::map_chr(.x, function(x) {
    if (is.null(x) || length(x) == 0) {
      return(NA_character_)
    }
    paste(as.character(unlist(x)), collapse = "; ")
  })))

#===============================================================================
# Species-Publication Matching
#===============================================================================
# Library records have abstracts and subject terms in search_text, so these
# matches are richer than the catalogue (title-only) matches.
matches <- match_aliases(fsln_publications, species_aliases)

matches <- matches %>%
  left_join(all_species %>%
              transmute(species_id = id, common_name = common_name, 
                        scientific_name = scientific_name),
            by = "species_id")

#===============================================================================
# Coverage Summary
#===============================================================================
# Diagnostic only; not saved or used by the app.
species_coverage <- all_species %>%
  transmute(species_id = id, species_name = recordName) %>%
  left_join(matches %>%
              count(species_id), by = "species_id") %>%
  mutate(n = replace_na(n, 0))

#===============================================================================
# Consolidate Species-Publication Matches
#===============================================================================
# Collapse repeated (species, publication) rows into one, joining the matched
# aliases. A second pass groups populations under their parent species.
# Diagnostic outputs only; the app uses all_species_links, built below.
matches_clean <- matches %>%
  group_by(species_id, publication_id) %>%
  mutate(matched_aliases = paste(unique(matched_alias), collapse = "; "),
         alias_sources = paste(unique(alias_source), collapse = "; ")) %>%
  slice(1) %>%
  ungroup()

matches_clean <- matches_clean %>%
  mutate(parent_species = species_name %>% 
           str_remove("\\s*-\\s*.*$") %>% 
           str_squish())

species_publications <- matches_clean %>%
  group_by(parent_species, publication_id) %>%
  mutate(species_names = paste(unique(species_name), collapse = "; "),
         matched_aliases = paste(unique(matched_aliases), collapse = "; "),
         alias_sources = paste(unique(alias_sources), collapse = "; ")) %>%
  slice(1) %>%
  ungroup()

#===============================================================================
# Export Results
#===============================================================================
matches_export <- matches %>%
  mutate(across(where(is.list), ~ purrr::map_chr(.x, function(x) {
    if (is.null(x) || length(x) == 0) {
      return(NA_character_)
    }
    paste(as.character(unlist(x)), collapse = "; ")
  })))

species_publications_export <- species_publications %>%
  mutate(across(where(is.list), ~ purrr::map_chr(.x, function(x) {
    if (is.null(x) || length(x) == 0) {
      return(NA_character_)
    }
    paste(as.character(unlist(x)), collapse = "; ")
  })))

#write.csv(matches_export, "data_processed/science_species_links.csv", row.names = FALSE)
#write.csv(species_publications_export, "data_processed/science_sar_publications.csv", row.names = FALSE)

#################################################################################
# combine cws and dfo
#################################################################################
# Merge both sources into one table. When a report is in both, keep the library
# copy (it has a PDF link and a year) and drop the catalogue copy. Titles are
# compared after removing "/ authors", punctuation and case, since the two
# sources format titles differently.
fsln_publications_combined <- fsln_publications %>%
  mutate(publication_year = purrr::map_chr(publication_year,
      ~ if(length(.x) == 0 || is.null(.x))  NA_character_ else
        as.character(.x[[1]]))) %>%
  transmute(publication_id, title, publication_series = report_series,
    publication_year, publication_source, publication_url = pdf_url)

cws_publications_combined <- cws_publications %>%
  transmute(publication_id, title, publication_series,
    publication_year = NA_character_, publication_source, publication_url)

# Normalises a title for comparison only; the stored title isn't changed.
clean_title <- function(x) {
  x %>% sub(" / .*$", "", .) %>% tolower() %>%
    gsub("[^a-z0-9 ]", " ", .) %>% gsub("\\s+", " ", .) %>% trimws()
}
lib_keys <- clean_title(fsln_publications$title)

# Known limit: a report with a differently worded title in the two sources
# won't be caught and will appear twice.
dup_ids <- cws_publications %>%
  filter(publication_series %in% c("Technical Reports", "Manuscript Reports", "Data Reports"),
         clean_title(title) %in% lib_keys) %>%
  pull(publication_id)

message(sprintf("Dropping %s publications.gc.ca records already in the DFO library.",
                length(dup_ids)))
cws_publications_combined <- cws_publications_combined %>%
  filter(!publication_id %in% dup_ids)

all_publications <- bind_rows(fsln_publications_combined, cws_publications_combined)

# Species link
science_links <- matches %>%
  select(species_id, species_name, scientific_name, publication_id,
         matched_alias, alias_source, confidence)

cws_links <- cws_matches %>%
  select(species_id, species_name, publication_id, matched_alias,
         alias_source, confidence) %>%
  left_join(all_species %>%
              transmute(species_id = id, scientific_name = scientific_name),
            by = "species_id")

cws_links <- cws_links %>% filter(!publication_id %in% dup_ids)

all_species_links <- bind_rows(science_links, cws_links)
all_species_links <- all_species_links %>%
  distinct(species_id, publication_id, .keep_all = TRUE)

################################################################################
# Export
################################################################################
# Outputs for 08, which copies them into app/data/ for the app.
saveRDS(all_publications, "data_processed/all_science_publications.rds")
saveRDS(all_species_links, "data_processed/all_species_links.rds")

all_publications_export <- all_publications %>%
  mutate(across(where(is.list), ~ purrr::map_chr(.x, function(x) {
    if (is.null(x) || length(x) == 0) {
      return(NA_character_)
    }
    paste(as.character(unlist(x)), collapse = "; ")
  })))

all_species_links_export <- all_species_links %>%
  mutate(across(where(is.list), ~ purrr::map_chr(.x, function(x) {
    if (is.null(x) || length(x) == 0) {
      return(NA_character_)
    }
    paste(as.character(unlist(x)), collapse = "; ")
  })))

write.csv(all_publications_export, "data_processed/all_science_publications.csv", row.names = FALSE)
#write.csv(all_species_links_export, "data_processed/all_species_links.csv", row.names = FALSE)

