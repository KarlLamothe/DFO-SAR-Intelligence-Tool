
panel_style <- "
  background-color: #f8f9fa;
  border: 1px solid #dee2e6;
  border-radius: 6px;
"
summary_card <- function(value, label, bg, border){
  div(style = paste0(
    "background:", bg, ";
       border:1px solid ", border, ";
       border-radius:10px;
       padding:15px;
       text-align:center;
       min-height:120px;
       height:120px;
       box-shadow:0 1px 3px rgba(0,0,0,0.08);"),
    h2(style = "margin:0;", value),
    p(style = "margin-top:5px; margin-bottom:0; font-size:16px;", label))
}

################################################################################
# HELPERS
################################################################################
apply_filters <- function(dat, taxa = "All", listing = "All", status = "All", range = "All") {
  if (listing != "All") {
    dat <- dat %>%
      filter(.data$listing_status == .env$listing)
  }
  if (status != "All") {
    dat <- dat %>%
      filter(.data$sara_status == .env$status)
  }
  if (range != "All") {
    dat <- dat %>%
      filter(grepl(.env$range, range_text, fixed = TRUE))
  }
  if (taxa == "Molluscs") {
    dat <- dat %>%
      filter(grepl("^Molluscs", taxonomy_display))
  } else if (taxa != "All") {
    dat <- dat %>%
      filter(.data$taxonomy_display == .env$taxa)
  }
  dat
}

get_records <- function(dat, species, taxa = "All", listing = "All", status = "All", range = "All") {
  dat <- dat %>%
    filter(common_name == species)
  dat <- apply_filters(dat = dat, taxa = taxa, listing = listing, status = status, range = range)
  dat %>%
    arrange(record_name) %>%
    pull(record_name)
}

update_species_choices <- function(session, input_species, output_species, taxa,
                                   listing, status, range) {
  species_choices <- apply_filters(dat = species_master_app, taxa = taxa,
                                   listing = listing, status = status, range = range)
  choices <- sort(unique(species_choices$common_name))
  selected_species <- if(
    !is.null(input_species) &&
    input_species %in% choices
  ) {
    input_species
  } else if(length(choices) > 0) {
    choices[1]
  } else {
    character(0)
  }
  updateSelectInput(session, output_species, choices = choices, selected = selected_species)
}

update_range_choices <- function(session, output_range, current_range, taxa,
                                 listing, status) {
  dat <- apply_filters(dat = species_master_app, taxa = taxa, 
                       listing = listing, status = status)
  ranges <- c("All", sort(unique(unlist(
    strsplit(paste(dat$range_text, collapse = "; "), "; ")))))
  selected_range <- if(!is.null(current_range) && current_range %in% ranges) {
    current_range
  } else {
    "All"
  }
  updateSelectInput(session, output_range, choices = ranges, selected = selected_range)
}

update_status_choices <- function(session, output_status, current_status, taxa, listing) {
  dat <- apply_filters(dat = species_master_app, taxa = taxa, listing = listing)
  statuses <- c("All", sara_status_levels[sara_status_levels %in% unique(dat$sara_status)])
  selected_status <- if(!is.null(current_status) && current_status %in% statuses) {
    current_status
  } else {
    "All"
  }
  updateSelectInput(session, output_status, choices = statuses, selected = selected_status)
}

update_record_choices <- function(session, current_record, output_record, species,
                                  taxa, listing, status, range) {
  records <- get_records(dat = species_master_app,
                         species = species,
                         taxa = taxa, listing = listing,
                         status = status, range = range)
  selected_record <- if(
    !is.null(current_record) && current_record %in% records) {
    current_record
  } else if(length(records) > 0) {
    records[1]
  } else {
    character(0)
  }
  updateSelectInput(session, output_record, choices = records, selected = selected_record)
}

# Turns a status such as "Endangered" into a coloured badge. Unknown or missing
# statuses get a grey badge so the layout doesn't change.
status_badge <- function(x){
  x <- x[1]
  if(is.na(x) || x == "") return(tags$span(class = "badge-na", "None"))
  cls <- switch(x,
                "Endangered"      = "status-endangered",
                "Threatened"      = "status-threatened",
                "Extirpated"      = "status-extirpated",
                "Special Concern" = "status-special",
                "badge-na")
  tags$span(class = cls, x)
}