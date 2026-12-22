################################################################################
# helpers.R
#
# PURPOSE
#   Shared helper functions used by ui.R and server.R: filtering species
#   records, keeping the filter dropdowns in sync, and building small UI
#   pieces (summary cards, status badges).
#
# NEEDS (loaded before this file, because Shiny sources app/R/ alphabetically)
#   - packages from 00_packages.R (dplyr, shiny; rlang for .data / .env)
#   - species_master_app and sara_status_levels from data.R
#
# USED BY
#   - server_filters.R: the update_*_choices() functions
#   - server.R: apply_filters(), summary_card(), status_badge()
#   - ui.R: status_badge()
#
# SECTIONS
#   1. Filtering
#   2. Dropdown updaters
#   3. UI snippets
################################################################################


################################################################################
# 1. FILTERING
################################################################################

# Subset a species table by the sidebar filters.
# Each filter defaults to "All", which means "don't filter on this".
#   dat     species table (normally species_master_app)
#   taxa    taxonomy_display value; "Molluscs" matches both molluscs groups
#   listing listing_status value (e.g. "SARA Listed")
#   status  sara_status value (e.g. "Endangered")
#   range   a single jurisdiction name, matched as a substring of range_text
# .data$ refers to a column and .env$ to the function argument, so a filter
# value can never be confused with a column of the same name.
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
    # range_text holds several ranges in one string, so match as plain text
    dat <- dat %>%
      filter(grepl(.env$range, range_text, fixed = TRUE))
  }
  if (taxa == "Molluscs") {
    # script 08 splits molluscs into "Molluscs (Bivalves)" and
    # "Molluscs (Non-Bivalves)"; the combined choice matches both
    dat <- dat %>%
      filter(grepl("^Molluscs", taxonomy_display))
  } else if (taxa != "All") {
    dat <- dat %>%
      filter(.data$taxonomy_display == .env$taxa)
  }
  dat
}

# Return the designatable unit names (record_name) for one species that pass
# the current filters, sorted alphabetically. Used to fill the
# "Population / Designatable Unit" dropdown.
get_records <- function(dat, species, taxa = "All", listing = "All", status = "All", range = "All") {
  dat <- dat %>%
    filter(common_name == species)
  dat <- apply_filters(dat = dat, taxa = taxa, listing = listing, status = status, range = range)
  dat %>%
    arrange(record_name) %>%
    pull(record_name)
}


################################################################################
# 2. DROPDOWN UPDATERS
#
# The sidebar filters cascade: taxa -> listing -> status -> range -> species
# -> record. Each update_*_choices() function rebuilds one dropdown from the
# filters above it, then keeps the user's current selection if it is still
# available. If it is not, it falls back to "All" (or to the first choice for
# species and records). They are called from server_filters.R.
################################################################################

# Rebuild the species dropdown (common names that pass the filters).
#   input_species  the currently selected species
#   output_species the id of the dropdown to update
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

# Rebuild the range dropdown. range_text stores several jurisdictions in one
# string separated by "; ", so they are split apart and de-duplicated.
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

# Rebuild the SARA status dropdown, offering only statuses that exist in the
# current selection. Statuses stay in the order of sara_status_levels
# (Extirpated, Endangered, ...) rather than alphabetical.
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

# Rebuild the Population / Designatable Unit dropdown for the chosen species.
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


################################################################################
# 3. UI SNIPPETS
# Layout and colours come from the classes in www/styles.css.
################################################################################

# A summary box for the Jurisdiction tab: a big number over a label.
# accent colours the top border and the number; the rest is .stat-card.
summary_card <- function(value, label, accent){
  div(class = "stat-card",
      style = paste0("border-top-color:", accent, ";"),
      div(class = "stat-number", style = paste0("color:", accent, ";"), value),
      div(class = "stat-label", label))
}


# Turn a status such as "Endangered" into a coloured badge. Unknown or missing
# statuses get a grey badge so the layout doesn't change.
# Returns ONE badge (only the first element of x is used), so for a column
# use vapply(), as the Jurisdiction table does.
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
