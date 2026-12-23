################################################################################
# 00_helpers.R
#
# PURPOSE
#   Functions shared by the pipeline scripts: HTTP wrappers with retries,
#   SAR Registry parsers, and the species-name matcher used to link
#   publications to species.
################################################################################
# GET a URL and parse the JSON. Retries (up to 5) on rate-limit/server errors
# with a capped backoff. `rate` is requests per second (0.5 = one every 2 s).
http_get_json <- function(url, rate = 2) {
  resp <- httr2::request(url) %>%
    httr2::req_user_agent("DFO SAR Explorer") %>%
    httr2::req_retry(
      max_tries = 5,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
      backoff = function(attempt) min(2^attempt, 30))%>%
    httr2::req_throttle(rate = rate) %>%
    httr2::req_perform()
  jsonlite::fromJSON(httr2::resp_body_string(resp))
}

# SAR Registry attachments arrive as JSON strings. Returns only the most
# recently published attachment, or NULL if none can be parsed.
parse_attachment <- function(x){
  if(length(x) == 0){
    return(NULL)
  }
  parsed <- purrr::map(x, ~ tryCatch(
    jsonlite::fromJSON(.x),
    error = function(e) NULL))
  parsed <- parsed[!purrr::map_lgl(parsed, is.null)]
  if(length(parsed) == 0){
    return(NULL)
  }
  dates <- purrr::map_chr(parsed, ~ .x$attachmentPublicationDate)
  parsed[[which.max(as.Date(dates))]]
}

# Same as parse_attachment, but keeps all attachments as one table.
parse_attachments <- function(x){
  if(length(x) == 0){
    return(NULL)}
  parsed <- purrr::map(
    x,
    ~ tryCatch(
      jsonlite::fromJSON(.x),
      error = function(e) NULL))
  parsed <- parsed[!purrr::map_lgl(parsed, is.null)]
  if(length(parsed) == 0){
    return(NULL)
  }
  bind_rows(parsed)
}

# Turns the profile JSON for one species into a one-row table of text fields.
# Returns a row of NAs if the profile is missing or unparseable, so every
# species still appears in the output.
extract_profile <- function(species_id, profile_obj){
  empty <- tibble(
    id                 = species_id,
    description        = NA_character_,
    population         = NA_character_,
    habitat            = NA_character_,
    biology            = NA_character_,
    threats            = NA_character_,
    critical_habitat   = NA_character_,
    federal_protection = NA_character_,
    other_protection   = NA_character_)
  
  if(length(profile_obj) == 0 || is.null(profile_obj) || all(is.na(profile_obj))){
    return(empty)
  }
  
  profile_json <- tryCatch(
    jsonlite::fromJSON(profile_obj),
    error = function(e){
      warning(sprintf("Profile for species %s could not be parsed: %s",
                      species_id, conditionMessage(e)), call. = FALSE)
      NULL
    })
  
  if(is.null(profile_json)) return(empty)
  
  # one value per field: NA when missing, joined text when there are several
  field <- function(x){
    if(is.null(x) || length(x) == 0) NA_character_
    else paste(x, collapse = " ")
  }
  
  tibble(id = species_id, description = field(profile_json$description),
         population = field(profile_json$population),
         habitat = field(profile_json$habitat),
         biology = field(profile_json$biology),
         threats = field(profile_json$threats),
         critical_habitat = field(profile_json$criticalHabitat),
         federal_protection = field(profile_json$federalProtection),
         other_protection   = field(profile_json$otherProtection))
}

# Strips HTML tags and entities from registry text and tidies the spacing.
clean_html <- function(x){
  x %>%
    stringr::str_replace_all("(?i)</?(p|div|li|ul|ol|br|h[1-6]|tr|td)[^>]*>", " ") %>%
    stringr::str_remove_all("<[^>]+>") %>%
    stringr::str_replace_all("&nbsp;", " ") %>%
    stringr::str_replace_all("&amp;", "&") %>%
    stringr::str_replace_all("&lt;", "<") %>%
    stringr::str_replace_all("&gt;", ">") %>%
    stringr::str_squish() %>%
    stringr::str_replace_all("([a-z]{3}\\.)([A-Z])", "\\1 \\2")
}

# GET a URL and return the raw text (used for HTML pages). Same retry rules
# as http_get_json, throttled to 2 requests per second.
http_get_text <- function(url) {
  httr2::request(url) %>%
    httr2::req_user_agent("DFO SAR Explorer") %>%
    httr2::req_retry(max_tries = 5,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
      backoff = function(attempt) min(2^attempt, 30))%>%
    httr2::req_throttle(rate = 2) %>%
    httr2::req_perform() %>%
    httr2::resp_body_string()
}

# Escape regex special characters so aliases are matched literally
regex_escape <- function(x){
  gsub("([.|()\\\\^{}+$*?\\[\\]])", "\\\\\\1", x)
}

# Scientific names are strong evidence; common names are weaker
alias_confidence <- function(alias_source){
  dplyr::case_when(
    alias_source %in% c("cosewic_scientific", "legal_scientific",
                        "previous_scientific") ~ "High",
    alias_source %in% c("common", "cosewic_common", "legal_common",
                        "previous_common") ~ "Medium",
    TRUE ~ "Low")
}

# Finds which species each publication mentions.
#   pubs:    needs `publication_id` and a lowercase `search_text` column
#   aliases: species_id, species_name, alias, alias_source (see 04)
# Each alias is matched as a whole word (optional plural "s"/"es").
#
# A short name can sit inside a longer name that belongs to a different
# species ("Hickorynut" inside "Round Hickorynut"). Before searching for the
# short name, the longer names are blanked out of the text, so only text
# that mentions the short name by itself matches. Two records count as the
# same species when they share the first two words of a scientific name
# (e.g. all caribou populations: "rangifer tarandus"); same-species names
# are not blanked, so species-level linking is unchanged. If either record
# has no scientific name, nothing is blanked.
match_aliases <- function(pubs, aliases, min_chars = 4){
  
  aliases <- aliases %>%
    dplyr::mutate(alias_lc = stringr::str_to_lower(alias)) %>%
    dplyr::filter(nchar(alias_lc) >= min_chars) %>%       # drop tiny aliases like "ide"
    dplyr::distinct(species_id, alias_lc, .keep_all = TRUE)
  
  # Binomial (genus + species) of each record, used to tell species apart
  species_keys <- aliases %>%
    dplyr::filter(alias_source %in% c("cosewic_scientific", "legal_scientific",
                                      "previous_scientific")) %>%
    dplyr::mutate(key = stringr::word(alias_lc, 1, 2)) %>%
    dplyr::distinct(species_id, key)
  keys_by_record <- split(species_keys$key, species_keys$species_id)
  
  purrr::map_dfr(seq_len(nrow(aliases)), function(i){
    pattern <- paste0("(?<![[:alnum:]])", regex_escape(aliases$alias_lc[i]),
                      "(s|es)?(?![[:alnum:]])")
    
    # Longer aliases of other species that contain this alias
    longer <- which(aliases$species_id != aliases$species_id[i] &
                      nchar(aliases$alias_lc) > nchar(aliases$alias_lc[i]) &
                      stringr::str_detect(aliases$alias_lc,
                                          stringr::fixed(aliases$alias_lc[i])))
    
    # Keep only those from a different species (both must have scientific names)
    my_keys <- keys_by_record[[aliases$species_id[i]]]
    blocking <- longer[vapply(longer, function(j){
      their_keys <- keys_by_record[[aliases$species_id[j]]]
      length(my_keys) > 0 && length(their_keys) > 0 &&
        length(intersect(my_keys, their_keys)) == 0
    }, logical(1))]
    
    text <- pubs$search_text
    if(length(blocking) > 0){
      block_pattern <- paste0("(?<![[:alnum:]])(",
                              paste(regex_escape(unique(aliases$alias_lc[blocking])),
                                    collapse = "|"),
                              ")(s|es)?(?![[:alnum:]])")
      text <- stringr::str_replace_all(text, block_pattern, " ")
    }
    
    hits <- pubs[stringr::str_detect(text, pattern), ]
    if(nrow(hits) == 0) return(NULL)
    
    hits %>%
      dplyr::mutate(
        species_id    = aliases$species_id[i],
        species_name  = aliases$species_name[i],
        matched_alias = aliases$alias[i],
        alias_source  = aliases$alias_source[i],
        confidence    = alias_confidence(aliases$alias_source[i])
      )
  })
}
# POST a JSON payload and parse the JSON reply. Same retry behaviour as
# http_get_json.
http_post_json <- function(url, payload, headers = list(), rate = 2) {
  req <- httr2::request(url) %>%
    httr2::req_user_agent("DFO SAR Explorer") %>%
    httr2::req_headers(!!!headers) %>%
    httr2::req_body_json(payload) %>%
    httr2::req_retry(
      max_tries = 5,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
      backoff = function(attempt) min(2^attempt, 30)) %>%
    httr2::req_throttle(rate = rate)
  jsonlite::fromJSON(httr2::resp_body_string(httr2::req_perform(req)))
}

# Calls fetch() until its result passes is_valid(), waiting longer between
# tries. Stops with an error after max_tries. Used for pages that sometimes
# come back empty. (The CWS and Summon scrapers in 04 now handle this inline.)
fetch_valid_page <- function(fetch, is_valid, label, max_tries = 4) {
  for (k in seq_len(max_tries)) {
    res <- tryCatch(fetch(), error = function(e) NULL)
    if (!is.null(res) && is_valid(res)) return(res)
    message(sprintf("  [%s] bad page; retry %s/%s", label, k, max_tries))
    Sys.sleep(2 * k)
  }
  stop(sprintf("[%s] still invalid after %s tries.", label, max_tries))
}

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
