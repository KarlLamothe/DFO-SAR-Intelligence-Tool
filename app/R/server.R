################################################################################
################################################################################
# server
################################################################################
################################################################################
server <- function(input, output, session){
  
  sync_input <- function(source_id, target_id){
    observeEvent(input[[source_id]], {
      updateSelectInput(session, target_id, selected = input[[source_id]])
    }, ignoreInit = TRUE)
  }
  
  # Taxonomic group
  sync_input("taxa", "taxa_docs")
  sync_input("taxa_docs", "taxa")
  
  # Listing status
  sync_input("listing_filter", "listing_filter_docs")
  sync_input("listing_filter_docs", "listing_filter")
  
  # SARA status
  sync_input("status", "status_docs")
  sync_input("status_docs", "status")
  
  # Range
  sync_input("range", "range_docs")
  sync_input("range_docs", "range")
  
  # CSAS
  sync_input("taxa", "taxa_csas")
  sync_input("listing_filter", "listing_filter_csas")
  sync_input("status", "status_csas")
  sync_input("range", "range_csas")
  
  # Science
  sync_input("taxa", "taxa_science")
  sync_input("listing_filter", "listing_filter_science")
  sync_input("status", "status_science")
  sync_input("range", "range_science")
  
  # Species
  sync_input("species", "species_docs")
  sync_input("species_docs", "species")
  
  sync_input("species", "species_csas")
  sync_input("species_csas", "species")
  
  sync_input("species", "species_science")
  sync_input("species_science", "species")
  
  # DU / Population
  sync_input("record", "record_docs")
  sync_input("record_docs", "record")
  
  sync_input("record", "record_csas")
  sync_input("record_csas", "record")
  
  sync_input("record", "record_science")
  sync_input("record_science", "record")
  
  ##############################################################################
  # SPECIES SELECTION REACTIVES
  ##############################################################################
  # These reactives return the currently selected species record from each major
  # tab within the application.
  # Species Information tab: input$record
  # Species Documents tab: input$record_docs
  # CSAS Publications tab: input$record_csas
  ##############################################################################
  # Currently selected species record from the Species Information tab
  selected_species <- reactive({
    species_master_app %>%
      filter(record_name == input$record)%>%
      slice(1)
  })
  
  # Currently selected species record from the Species Documents tab
  selected_species_docs <- reactive({
    species_master_app %>%
      filter(record_name == input$record_docs) %>%
      slice(1)
  })
  
  # Currently selected species record from the CSAS Publications tab
  selected_species_csas <- reactive({
    species_master_app %>%
      filter(record_name == input$record_csas) %>%
      slice(1)
  })
  
  # Currently selected species record from the Science Publications tab
  selected_species_science <- reactive({
    species_master_app %>%
      filter(record_name == input$record_science) %>%
      slice(1)
  })
  
  ##############################################################################
  # CSAS DOCUMENTS REACTIVES
  ##############################################################################
  # Retrieve CSAS publications associated with the currently selected species.
  # Note: CSAS publications are linked at the species level rather than the
  # Designatable Unit (DU) level.
  # Workflow:
  #   1. Determine the scientific name associated with the selected DU.
  #   2. Find matching CSAS publication links.
  #   3. Join publication metadata and PDF URLs.
  #   4. Remove duplicate publication IDs.
  #   5. Return publications ordered from newest to oldest.
  ##############################################################################
  species_csas_docs <- reactive({
    req(input$record_csas)
    sp <- selected_species_csas()
    req(nrow(sp) > 0)
    sci_name <- sp$scientific_name[1]
    csas_species_links %>%
      filter(scientific_name == sci_name) %>%
      left_join(csas_publications %>% 
                  select(publication_id, pdf_url), by = "publication_id") %>%
      distinct(publication_id, .keep_all = TRUE) %>%
      arrange(desc(publication_year), publication_number)
  })
  
  ##############################################################################
  # SCIENCE DOCUMENTS REACTIVES
  ##############################################################################
  # Retrieve Science publications associated with the currently selected species.
  # Workflow:
  #   1. Determine the scientific name associated with the selected DU.
  #   2. Find matching Science publication links.
  #   3. Join publication metadata and PDF URLs.
  #   4. Remove duplicate publication IDs.
  #   5. Return publications ordered from newest to oldest.
  ##############################################################################
  species_science_docs <- reactive({
    req(input$record_science)
    sp <- selected_species_science()
    req(nrow(sp) > 0)
    sci_name <- sp$scientific_name[1]
    other_species_links %>%
      filter(scientific_name == sci_name) %>%
      left_join(other_publications, by = "publication_id") %>%
      distinct(publication_id, .keep_all = TRUE)
  })
  
  ##############################################################################
  # SPECIES PROFILE REACTIVE
  ##############################################################################
  # Retrieves profile text for the currently selected Designatable Unit (DU).
  # Some DUs lack profile text despite the species profile existing.
  # In these cases:
  #   1. Attempt DU-level matching first.
  #   2. If no profile text exists, fall back to another profile record from the
  #      same common name that contains descriptive information.
  # This helps avoid empty Species Information pages when Registry profile text
  # is incomplete at the DU level.
  ##############################################################################
  selected_profile <- reactive({
    prof <- species_profiles %>%
      filter(record_name == input$record)
    has_text <- nrow(prof) > 0 &&
      any(
        !is.na(prof$description) |
          !is.na(prof$population) |
          !is.na(prof$habitat) |
          !is.na(prof$biology))
    if(!has_text){
      prof <- species_profiles %>%
        filter(common_name == input$species) %>%
        filter(!is.na(description)) %>%
        slice(1)
    }
    prof
  })
  
  ##############################################################################
  # JURISDICTIONAL SUMMARY REACTIVES
  ##############################################################################
  # Supporting datasets used by the Province Summary tab.
  # province_species(): Species records matching the current filters.
  ##############################################################################
  province_species <- reactive({
    apply_filters(dat = species_master_app,
                  taxa = input$province_taxa,
                  listing = input$province_listing,
                  status = input$province_status,
                  range = input$province_range)
  })
  
  register_filter_observers(input, session)
  
  ##############################################################################
  # SPECIES INFORMATION OUTPUTS
  ##############################################################################
  output$species_header <- renderUI({
    sp <- selected_species()
    species_url <- paste0(
      "https://species-registry.canada.ca/index-en.html#/species/",
      sp$id[1])
    img_file <- sp$local_image_file[1]
    has_image <- !is.na(img_file) &&
      file.exists(file.path("www", "images", img_file))
    info_box_width <- if (has_image) "550px" else "450px"
    
    info_box <- tags$div(
      style = paste0("background-color:#f8f9fa;
      border:1px solid #dee2e6;
      border-radius:10px;
      padding:12px;
      line-height:1.8;
      max-width:", info_box_width, ";"),
      
      tags$p(style = "margin-bottom:10px;",
             tags$a("View Species Profile on the SAR Registry",
                    href = species_url,target = "_blank")),
      
      tags$div(tags$b("Designatable Unit: "), sp$record_name),
      tags$div(tags$b("SARA Schedule 1 Status: "), status_badge(sp$sara_status), style = "margin-top:4px;"),
      tags$div(tags$b("Listing Status: "), sp$listing_status, style = "margin-top:4px;"),
      tags$div(tags$b("COSEWIC Status: "), status_badge(sp$cosewic_status), style = "margin-top:4px;"),
      tags$div(tags$b("Range: "), sp$range_text, style = "margin-top:4px;"))
    
    if (!has_image) {
      tagList(h3(sp$common_name, style = "margin-top:0; margin-bottom:5px;"),
              tags$h4(tags$em(sp$scientific_name),
                      style = "margin-top:0; margin-bottom:15px; color:#495057;"), info_box)
      
    } else {
      
      tagList(
        h3(sp$common_name, style = "margin-top:0; margin-bottom:5px;"),
        tags$h4(tags$em(sp$scientific_name),
                style = "margin-top:0; margin-bottom:15px; color:#495057;"),
        tags$div(style = "display:flex; align-items:flex-start; gap:25px; flex-wrap:wrap;",
                 tags$div(style = "flex:0 0 auto;",
                          tags$div(style = "display:flex;
                            flex-direction:column;
                            align-items:flex-start;",
                                   tags$img(src = paste0("images/", img_file),
                                            style = "
                              max-width:300px;
                              max-height:220px;
                              object-fit:contain;
                              border-radius:8px;
                              display:block;"),
                                   
                                   if (!is.na(sp$photoCopyright[1]) &&
                                       sp$photoCopyright[1] != "") {
                                     tags$p(style = "font-size:11px;
                              color:grey;
                              margin-top:5px;
                                     margin-bottom:0;",
                                            sp$photoCopyright[1])})),
                 tags$div(style = "flex:0 0 auto;", info_box)))
    }})
  
  
  # description
  output$description <- renderText({
    selected_profile() %>%
      pull(description)
  })
  
  # habitat
  output$habitat <- renderText({
    selected_profile() %>%
      pull(habitat)
  })
  
  # biology
  output$biology <- renderText({
    selected_profile() %>%
      pull(biology)
  })
  
  #population
  output$population <- renderText({
    selected_profile() %>%
      pull(population)
  })
  
  #threats
  output$profile_threats <- renderText({
    selected_profile() %>%
      pull(threats)
  })
  
  ##############################################################################
  # SPECIES DOCUMENT OUTPUTS
  ##############################################################################
  output$documents <- renderDT({
    docs <- species_documents %>%
      filter(record_name == input$record_docs) %>%
      filter(!is.na(planning_document_type)) %>%
      mutate(attachment_date = as.Date(attachment_date),
             Document = paste0('<a href="',document_url,'" target="_blank">',
                               attachment_title, '</a>'),
             planning_document_type = case_when(
               planning_document_type == "Recovery Strategy" ~
                 "<span class='badge bg-primary'>Recovery Strategy</span>",
               planning_document_type == "Action Plan" ~
                 "<span class='badge bg-success'>Action Plan</span>",
               planning_document_type == "Recovery Strategy & Action Plan" ~
                 "<span class='badge bg-info text-dark'>Recovery Strategy & Action Plan</span>",
               planning_document_type == "Progress Report" ~
                 "<span class='badge bg-warning text-dark'>Progress Report</span>",
               planning_document_type == "COSEWIC Assessment" ~
                 "<span class='badge bg-secondary'>COSEWIC Assessment</span>",
               planning_document_type == "Management Plan" ~
                 "<span class='badge bg-dark'>Management Plan</span>",
               TRUE ~ planning_document_type)) %>%
      arrange(desc(attachment_date)) %>%
      mutate(attachment_date = format( attachment_date,"%d %b %Y")) %>%
      select(planning_document_type, Document, attachment_date) %>%
      rename(`Document Type` = planning_document_type,
             `Publication Date` = attachment_date)
    datatable(docs, escape = FALSE, rownames = FALSE, options = list(
      pageLength = 15, scrollX = TRUE,
      columnDefs = list(
        list(width = "12%", targets = 0),
        list(width = "70%", targets = 1),
        list(width = "18%", targets = 2))))
  })
  
  output$documents_species_banner <- renderUI({
    sp <- selected_species_docs()
    req(nrow(sp) > 0)
    div(style = "
      background-color:#f8f9fa;
      border:1px solid #dee2e6;
      font-size:24px;
      border-radius:10px;
      padding:15px;
      margin-bottom:15px;",
        tags$b("Viewing Documents for: "),
        tags$span(style = "color:#2c5aa0; font-weight:600;",
                  strong(sp$record_name[1])))
  })
  
  ##############################################################################
  # CSAS PUBLICATIONS OUTPUTS
  ##############################################################################
  output$csas_documents <- renderDT({
    req(species_csas_docs())
    species_csas_docs() %>%
      mutate(Title = ifelse(!is.na(pdf_url) & pdf_url != "",
                            paste0('<a href="', pdf_url, '" target="_blank">',
                                   title, '</a>'), title )) %>%
      transmute(Year = publication_year, Type = publication_type,
                Number = publication_number, Title )
  }, escape = FALSE, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  
  output$csas_species_banner <- renderUI({
    sp <- selected_species_csas()
    req(nrow(sp) > 0)
    div(style = "
      background-color:#f8f9fa;
      border:1px solid #dee2e6;
      font-size:24px;
      border-radius:10px;
      padding:15px;
      margin-bottom:15px;",
        tags$b("Viewing Publications for: "),
        tags$span(style = "color:#2c5aa0; font-weight:600;", strong(sp$common_name[1])))
  })
  
  output$csas_publication_count <- renderText({
    req(species_csas_docs())
    paste(nrow(species_csas_docs()), "publications found")
  })
  
  ##############################################################################
  # SCIENCE PUBLICATIONS OUTPUTS
  ##############################################################################
  output$science_documents <- renderDT({
    req(species_science_docs())
    species_science_docs() %>%
      mutate(Title = ifelse(!is.na(publication_url) &
                              publication_url != "",
                            paste0('<a href="', publication_url,
                                   '" target="_blank">', title, '</a>'), title)) %>%
      transmute(Source = publication_source, Series = publication_series,
                Year = publication_year, Title)
  }, escape = FALSE,rownames = FALSE,
  options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE,
                 columnDefs = list(
                   list(width = "120px", targets = 0),  # Source
                   list(width = "180px", targets = 1),  # Series
                   list(width = "70px", targets = 2)))) #year
  
  output$science_species_banner <- renderUI({
    sp <- selected_species_science()
    req(nrow(sp) > 0)
    div(style = "
      background-color:#f8f9fa;
      border:1px solid #dee2e6;
      font-size:24px;
      border-radius:10px;
      padding:15px;
      margin-bottom:15px;",
        tags$b("Viewing Publications for: "),
        tags$span(style = "color:#2c5aa0; font-weight:600;", strong(sp$common_name[1])))
  })
  
  output$science_publication_count <- renderText({
    req(species_science_docs())
    paste(nrow(species_science_docs()), "publications found")
  })
  
  output$documents_count <- renderText({
    n <- species_documents %>%
      filter(record_name == input$record_docs, !is.na(planning_document_type)) %>%
      nrow()
    paste(n, "documents found")
  })
  ##############################################################################
  # PROVINCE SUMMARY OUTPUTS
  ##############################################################################
  output$province_title <- renderText({
    if(input$province_range == "All"){
      "National Summary"
    } else {
      paste(input$province_range, "Summary")
    }
  })
  
  output$province_status <- renderDT({
    province_species() %>%
      mutate(sara_status = factor(sara_status, levels = sara_status_levels)) %>%
      count(sara_status, name = "DU Records") %>%
      arrange(sara_status) %>%
      rename(`SARA Status` = sara_status) %>%
      datatable(rownames = FALSE, 
                options = list(dom = "t",
                               columnDefs = list(
                                 list(width = "50%", targets = 0),
                                 list(width = "50%", targets = 1)),
                               ordering = FALSE))
  })
  
  output$province_species_table <- renderDT({
    province_species() %>%
      mutate(listing_status = factor(listing_status,levels = listing_status_levels)) %>%
      select(common_name, record_name, sara_status, listing_status) %>%
      mutate(sara_status = vapply(as.character(sara_status),
                                  function(x) as.character(status_badge(x)),
                                  character(1))) %>%
      rename(`Common Name` = common_name,
             `Designatable Unit` = record_name,
             `SARA Status` = sara_status,
             `Listing Status` = listing_status) %>%
      arrange(`Common Name`) %>%
      datatable(rownames = FALSE,options = list( pageLength = 15, scrollx = TRUE),  escape = FALSE)
  })
  
  output$province_cards <- renderUI({
    dat <- province_species()
    n_endangered <- dat %>%
      filter(sara_status == "Endangered") %>%
      nrow()
    n_threatened <- dat %>%
      filter(sara_status == "Threatened") %>%
      nrow()
    n_extirpated <- dat %>%
      filter(sara_status == "Extirpated") %>%
      nrow()
    n_special_concern <- dat %>%
      filter(sara_status == "Special Concern") %>%
      nrow()
    fluidRow(
      column(3, summary_card(n_extirpated,      "Extirpated",      "#7e57c2")),
      column(3, summary_card(n_endangered,      "Endangered",      "#dc3545")),
      column(3, summary_card(n_threatened,      "Threatened",      "#e0a800")),
      column(3, summary_card(n_special_concern, "Special Concern", "#17a2b8")))
  })
  
  ################################################################################
  # EXPORTING
  ################################################################################
  output$download_document_zip <- downloadHandler(
    filename = function() {
      paste0(gsub("[^A-Za-z0-9]", "_", input$record_docs),  "_documents.zip")},
    content = function(file) {
      docs <- species_documents %>%
        filter(record_name == input$record_docs)
      tmpdir <- tempfile()
      dir.create(tmpdir)
      downloaded_files <- c()
      for(i in seq_len(nrow(docs))) {
        url <- URLencode(docs$document_url[i])
        pdf_file <- file.path(tmpdir, paste0(gsub("[^A-Za-z0-9]", "_",
                                                  docs$attachment_title[i]), ".pdf"))
        try(download.file(url, pdf_file, mode = "wb", quiet = TRUE), silent = TRUE)
        if(file.exists(pdf_file)) {
          downloaded_files <- c(downloaded_files, pdf_file)}
      }
      zip::zipr(zipfile = file, files = downloaded_files)
    })
  
  output$download_csas_zip <- downloadHandler(
    filename = function() {
      paste0(gsub("[^A-Za-z0-9]", "_", input$species_csas), "_CSAS_publications.zip")},
    content = function(file) {
      docs <- species_csas_docs() %>%
        filter(!is.na(pdf_url))
      tmpdir <- tempfile()
      dir.create(tmpdir)
      downloaded <- c()
      for(i in seq_len(nrow(docs))) {
        url <- URLencode(docs$pdf_url[i])
        pdf_file <- file.path(tmpdir, paste0(docs$publication_year[i], "_",
                                             gsub("[^A-Za-z0-9]", "_",
                                                  docs$publication_number[i]), ".pdf"))
        try(download.file(url, pdf_file, mode = "wb", quiet = TRUE), silent = TRUE)
        if(file.exists(pdf_file)) {
          downloaded <- c(downloaded, pdf_file)}
      }
      zip::zipr(file, downloaded)
    })
  
  output$download_science_zip <- downloadHandler(
    filename = function() {
      paste0(gsub("[^A-Za-z0-9]", "_", input$species_science),
             "_science_publications.zip")},
    content = function(file) {
      docs <- species_science_docs() %>%
        filter(!is.na(publication_url))
      tmpdir <- tempfile()
      dir.create(tmpdir)
      downloaded <- c()
      for(i in seq_len(nrow(docs))) {
        url <- URLencode(docs$publication_url[i])
        pdf_file <- file.path(tmpdir, paste0(docs$publication_year[i], "_",
                                             i,  ".pdf"))
        try(download.file(url, pdf_file, mode = "wb", quiet = TRUE), silent = TRUE)
        if(file.exists(pdf_file)) {
          downloaded <- c(downloaded, pdf_file)}
      }
      zip::zipr(file, downloaded)
    })
}