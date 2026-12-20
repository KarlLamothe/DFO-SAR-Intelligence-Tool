# app/R/server_filters.R
register_filter_observers <- function(input, session) {
  
  ##############################################################################
  # CASCADING FILTER OBSERVERS
  ##############################################################################
  # Filter controls are dependent on one another and must be updated dynamically
  # as the user narrows the available species records.
  # Across the Species Information, Species Documents, and CSAS tabs:
  #   Taxonomic Group -> listing status -> sara status -> range -> species -> DU
  # These observers ensure that available selections remain valid as upstream
  # filters change.
  ##############################################################################
  # SPECIES INFORMATION FILTERS
  ##############################################################################
  # Dynamic filters used by the Species Information tab. These observers update: 
  # Available ranges and Available SARA statuses. Available species selections 
  # based on the current taxonomic, listing status, and range filters.
  ##############################################################################
  # dynamic range selector
  observe({
    update_range_choices(
      session = session,
      output_range = "range",
      current_range = input$range,
      taxa = input$taxa,
      listing = input$listing_filter,
      status = input$status)
  })
  
  # dynamic status
  observe({
    update_status_choices(
      session = session,
      output_status = "status",
      current_status = input$status,
      taxa = input$taxa,
      listing = input$listing_filter)
  })
  
  # species selector
  observe({
    update_species_choices(session = session, input_species = input$species,
                           output_species = "species", taxa = input$taxa,
                           listing = input$listing_filter, status = input$status,
                           range = input$range)
  })
  
  ##############################################################################
  # SPECIES DOCUMENT FILTERS
  ##############################################################################
  # Dynamic filters used by the Species Documents tab.
  # Behaviour mirrors the Species Information tab but uses a separate set of
  # inputs so users can browse documents independently while preserving tab
  # synchronization behaviour.
  ##############################################################################
  # dynamic document range selector
  observe({
    update_range_choices(
      session = session,
      output_range = "range_docs",
      current_range = input$range_docs,
      taxa = input$taxa_docs,
      listing = input$listing_filter_docs,
      status = input$status_docs)
  })
  
  # dynamic document status selector
  observe({
    update_status_choices(
      session = session,
      output_status = "status_docs",
      current_status = input$status_docs,
      taxa = input$taxa_docs,
      listing = input$listing_filter_docs)
  })
  
  
  # document species selector 
  observe({
    update_species_choices(
      session = session,
      input_species = input$species_docs,
      output_species = "species_docs",
      taxa = input$taxa_docs,
      listing = input$listing_filter_docs,
      status = input$status_docs,
      range = input$range_docs)
  })
  
  ##############################################################################
  # CSAS PUBLICATION FILTERS
  ##############################################################################
  # Dynamic filters used by the CSAS Publications tab.
  # Publications are associated with species-level scientific names, but the
  # application preserves Designatable Unit (DU) selection for consistency with
  # other tabs. These observers update: Species choices, DU choices
  ##############################################################################
  # CSAS species selector
  observe({
    update_species_choices(
      session = session,
      input_species = input$species_csas,
      output_species = "species_csas",
      taxa = input$taxa_csas,
      listing = input$listing_filter_csas,
      status = input$status_csas,
      range = input$range_csas)
  })
  
  # CSAS DU selector
  observeEvent(
    c(input$species_csas,input$status_csas, input$range_csas,
      input$taxa_csas, input$listing_filter_csas),{
        update_record_choices(
          session = session,
          current_record = input$record_csas,
          output_record = "record_csas",
          species = input$species_csas,
          taxa = input$taxa_csas,
          listing = input$listing_filter_csas,
          status = input$status_csas,
          range = input$range_csas)
      })
  
  ##############################################################################
  # Science PUBLICATION FILTERS
  ##############################################################################
  # Dynamic filters used by the Science Publications tab.
  # These observers update Species choices and DU choices
  ##############################################################################
  # Science species selector
  observe({
    update_species_choices(
      session = session,
      input_species = input$species_science,
      output_species = "species_science",
      taxa = input$taxa_science,
      listing = input$listing_filter_science,
      status = input$status_science,
      range = input$range_science
    )
  })
  
  # science DU selector
  observeEvent(
    c(input$species_science, input$status_science, input$range_science,
      input$taxa_science, input$listing_filter_science),{
        update_record_choices(
          session = session,
          current_record = input$record_science,
          output_record = "record_science",
          species = input$species_science,
          taxa = input$taxa_science,
          listing = input$listing_filter_science,
          status = input$status_science,
          range = input$range_science)
      })
  
  ##############################################################################
  # SPECIES INFORMATION DU SELECTOR
  ##############################################################################
  # Updates available Designatable Units (DUs) for the currently selected
  # species after all Species Information tab filters have been applied.
  ##############################################################################
  observe({
    req(input$species)
    update_record_choices(
      session = session,
      current_record = input$record,
      output_record = "record",
      species = input$species,
      taxa = input$taxa,
      listing = input$listing_filter,
      status = input$status,
      range = input$range)
  })
  
  ##############################################################################
  # SPECIES DOCUMENTS DU SELECTOR
  ##############################################################################
  # Updates available Designatable Units (DUs) for the currently selected
  # species within the Species Documents tab.
  ##############################################################################
  observeEvent(
    c(input$species_docs, input$status_docs, input$range_docs, 
      input$taxa_docs, input$listing_filter_docs),{
        update_record_choices(
          session = session,
          current_record = input$record_docs,
          output_record = "record_docs",
          species = input$species_docs,
          taxa = input$taxa_docs,
          listing = input$listing_filter_docs,
          status = input$status_docs,
          range = input$range_docs)
      })
}