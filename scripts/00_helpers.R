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

# parse attachments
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

# extract species profile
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
  
  tibble(
    id                 = species_id,
    description        = field(profile_json$description),
    population         = field(profile_json$population),
    habitat            = field(profile_json$habitat),
    biology            = field(profile_json$biology),
    threats            = field(profile_json$threats),
    critical_habitat   = field(profile_json$criticalHabitat),
    federal_protection = field(profile_json$federalProtection),
    other_protection   = field(profile_json$otherProtection))
}

# clean html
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

http_get_text <- function(url) {
  httr2::request(url) %>%
    httr2::req_user_agent("DFO SAR Explorer") %>%
    httr2::req_retry(
      max_tries = 5,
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
    TRUE ~ "Low"
  )
}

match_aliases <- function(pubs, aliases, min_chars = 4){
  
  aliases <- aliases %>%
    dplyr::mutate(alias_lc = stringr::str_to_lower(alias)) %>%
    dplyr::filter(nchar(alias_lc) >= min_chars) %>%       # drop tiny aliases like "ide"
    dplyr::distinct(species_id, alias_lc, .keep_all = TRUE)
  
  purrr::map_dfr(seq_len(nrow(aliases)), function(i){
    pattern <- paste0("(?<![[:alnum:]])", regex_escape(aliases$alias_lc[i]),
                      "(s|es)?(?![[:alnum:]])")
    hits <- pubs %>%
      dplyr::filter(stringr::str_detect(search_text, pattern))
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

fetch_valid_page <- function(fetch, is_valid, label, max_tries = 4) {
  for (k in seq_len(max_tries)) {
    res <- tryCatch(fetch(), error = function(e) NULL)
    if (!is.null(res) && is_valid(res)) return(res)
    message(sprintf("  [%s] bad page; retry %s/%s", label, k, max_tries))
    Sys.sleep(2 * k)
  }
  stop(sprintf("[%s] still invalid after %s tries.", label, max_tries))
}