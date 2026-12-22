################################################################################
# REUSABLE UI COMPONENTS
# Several tabs use similar filtering controls:SARA Status, Range (Province),
# Species, Designatable Unit (DU). To avoid duplicating UI code throughout the 
# application, filter panels are defined once and inserted into tab layouts as needed.
# Each object below creates a left-side filter panel used within a specific tab.
################################################################################
# SPECIES INFORMATION FILTER PANEL
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
species_selector_ui <- column(
  width = 2,
  div(class = "threat-card",
      h4(icon("filter"), " Filters", class = "card-title"),
      tags$p(style = "color:#6c757d; font-size:13px;",
             "Filter species records by status, range, species, and DU."),
      selectInput("taxa", "Taxonomic Group", choices = taxa_choices, 
                  selected = "All"),
      selectInput("listing_filter", "Listing Status", 
                  choices = listing_choices, selected = "All"),
      selectInput("status","SARA Status", choices = sara_choices),
      selectInput("range","Range", choices = range_choices),
      selectInput("species","Species",
                  choices = sort(unique(species_master_app$common_name))),
      selectInput("record","Population / Designatable Unit", choices = NULL)))

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# SPECIES DOCUMENTS FILTER PANEL
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
species_documents_selector_ui <- column(
  width = 2,
  div(class = "threat-card",
      h4(icon("filter"), " Filters",class = "card-title"),
      tags$p(style = "color:#6c757d; font-size:13px;",
             "Filter species records by status, range, species, and DU."),
      selectInput("taxa_docs", "Taxonomic Group",
                  choices = taxa_choices,
                  selected = "All"),
      selectInput("listing_filter_docs", "Listing Status",
                  choices = listing_choices, selected = "All"),
      selectInput("status_docs", "SARA Status", choices = sara_choices),
      selectInput("range_docs","Range", choices = range_choices),
      selectInput("species_docs","Species", choices = sort(unique(species_master_app$common_name)) ),
      selectInput("record_docs", "Population / Designatable Unit",choices = NULL)))

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# PROVINCE SUMMARY FILTER PANEL
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
province_selector_ui <- column(
  width = 2,
  div(class = "threat-card",
      h4(icon("filter")," Filters", class = "card-title"),
      tags$p(style = "color:#6c757d; font-size:12px;",
             "Filter species records by range."),
      selectInput("province_taxa", "Taxonomic Group",choices = taxa_choices,selected = "All"),
      selectInput("province_range", "Range", choices = range_choices),
      selectInput("province_listing", "Listing Status",  choices = listing_choices, selected = "All"),
      selectInput("province_status", "SARA Status", choices = sara_choices, selected = "All")))

# One profile section (e.g. Habitat) as a titled card holding a text output.
profile_section <- function(title, output_id, icon_name){
  div(class = "content-card profile-card",
      h4(icon(icon_name), paste0(" ", title), class = "card-title"),
      textOutput(output_id))
}

################################################################################
################################################################################
# USER INTERFACE (UI)
# The application is organized into four major tabs: Dashboard, Species 
# Information, Species Documents, Province Summary
################################################################################
################################################################################
ui <- fluidPage(
  #application theme
  tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
  theme = bs_theme(version = 5, bootswatch = "cosmo",
                   primary = "#2c5aa0", 
                   base_font = font_collection("Segoe UI", "Helvetica Neue", "Arial", "sans-serif"),
                   "border-radius" = "0.6rem"),
  
  # Main navigation tabs
  div(style = "padding: 10px 15px 0px 15px;",
      tabsetPanel(id = "main_tabs",type="pills",
                  
                  # DASHBOARD
                  tabPanel(title = tagList(icon("house"),"Dashboard"), value = "dashboard",
                           br(),
                           div(style = "background-color:#f8f9fa;
                     border:1px solid #dee2e6;
                     border-radius:10px;
                     padding:15px;
                     margin-bottom:5px;
                     margin-top:10px;",
                               h2(strong("Canadian Species at Risk Explorer"),
                                  style = "margin-top:0; margin-bottom:5px; color:#2c5aa0;"),
                               p(style = "margin-bottom:0; font-size:16px;",
                                 "Explore species profiles, recovery documents, CSAS publications, and scientific publications for SARA-listed species and COSEWIC-assessed species under consideration for listing.")),
                           tags$img(src = "images/dashboard_banner.jpg",
                                    style = " width:100%;
                       height:180px;
                       object-fit:cover;
                       border-radius:10px;
                       background-color:#f8f9fa;
                       border:1px solid #dee2e6;
                       margin-top:15px;
                       margin-bottom:15px;"),
                           fluidRow(
                             column(3, div(class = "stat-card",
                                           div(class = "stat-number", n_distinct(species_master_app$record_name)),
                                           div(class = "stat-label", "Species records"))),
                             column(3, div(class = "stat-card",
                                           div(class = "stat-number", n_distinct(species_documents$document_id)),
                                           div(class = "stat-label", "Registry documents"))),
                             column(3, div(class = "stat-card",
                                           div(class = "stat-number", n_distinct(csas_publications$publication_id)),
                                           div(class = "stat-label", "CSAS publications"))),
                             column(3, div(class = "stat-card",
                                           div(class = "stat-number", n_distinct(other_publications$publication_id)),
                                           div(class = "stat-label", "Scientific publications")))),
                           
                           h3("Where to start"),
                           fluidRow(
                             column(4, div(class = "start-card",
                                           h5(icon("fish"), " Species Information"),
                                           p("Profiles, status and range for each species or population."))),
                             column(4, div(class = "start-card",
                                           h5(icon("file-lines"), " Recovery Documents"),
                                           p("Recovery strategies, action plans, management plans and progress reports."))),
                             column(4, div(class = "start-card",
                                           h5(icon("book"), " CSAS Publications"),
                                           p("Documents from Canadian Science Advisory Secretariat processes.")))),
                           fluidRow(
                             column(4, div(class = "start-card",
                                           h5(icon("book"), " Scientific Publications"),
                                           p("DFO Science and Canadian Wildlife Service reports linked to species."))),
                             column(4, div(class = "start-card",
                                           h5(icon("map"), " Jurisdiction Summary"),
                                           p("Species and recovery planning information by province or territory."))),
                             column(4, div(class = "start-card",
                                           h5(icon("circle-info"), " About the data"),
                                           p("Sources: SAR Public Registry, CSAS, DFO Science library, Canadian Wildlife Service. Refreshed periodically, not on a fixed schedule."))))),
                  
                  # SPECIES INFORMATION
                  tabPanel(title = tagList(icon("fish"),"Species Information"),
                           value = "species_info",
                           br(),
                           fluidRow(species_selector_ui,
                                    column(9,
                                           style = "margin-top: -8px;",
                                           uiOutput("species_header"),
                                           br(),
                                           profile_section("Description", "description", "circle-info"),
                                           profile_section("Population", "population", "users"),
                                           profile_section("Habitat", "habitat", "tree"),
                                           profile_section("Biology", "biology", "dna"),
                                           profile_section("Threats", "profile_threats", "triangle-exclamation")))),
                  
                  # RECOVERY DOCUMENTS TAB
                  tabPanel(title = tagList(icon("file-lines"),"Recovery Documents"),
                           value = "species_docs",
                           br(),
                           fluidRow(species_documents_selector_ui, 
                                    column(10,
                                           uiOutput("documents_species_banner"),
                                           div(class = "threat-card",
                                               h3("Legislated Recovery Documents", style = "margin-top:0;"),
                                               tags$p(class = "text-muted",
                                                      "Recovery strategies, action plans, management plans, progress reports and COSEWIC assessments for the selected species."),
                                               tags$p(span(class = "result-count", textOutput("documents_count", inline = TRUE))),
                                               div(style = "margin-bottom:15px;",
                                                   downloadButton("download_document_zip",
                                                                  "Download All Recovery PDFs",
                                                                  class = "btn-success")),
                                               br(),
                                               DTOutput("documents"),
                                               tags$p(style = "font-size:13px; color:#6c757d; margin-top:12px;",
                                                      tags$b("Document Notes: "),
                                                      "Track Recovery Strategies, Action Plans, Management Plans, and Progress Reporting obligations for ", tags$i("Species at Risk Act"), " listed species. Efforts were made to remove 'Proposed' documents."
                                               ))))),
                  
                  # CSAS DOCUMENTS TAB
                  tabPanel(
                    title = tagList(icon("book"), "CSAS Publications"),
                    value = "csas_docs",
                    br(),
                    fluidRow(column(
                      width = 2,
                      div(class = "threat-card",
                          h4(icon("filter"), " Filters", class = "card-title"),
                          tags$p(style = "color:#6c757d; font-size:13px;",
                                 "Filter species records by status, range, species, and DU."),
                          selectInput("taxa_csas", "Taxonomic Group",
                                      choices = taxa_choices,selected = "All"),
                          selectInput("listing_filter_csas", "Listing Status",
                                      choices = listing_choices, selected = "All"),
                          selectInput("status_csas", "SARA Status", choices = sara_choices),
                          selectInput("range_csas", "Range", choices = range_choices),
                          selectInput("species_csas", "Species",
                                      choices = sort(unique(species_master_app$common_name))),
                          selectInput("record_csas", "Population / Designatable Unit",
                                      choices = NULL))),
                      column(
                        width = 10,
                        uiOutput("csas_species_banner"),
                        div(class = "threat-card",
                            h3("Canadian Science Advisory Secretariat (CSAS) Publications", style = "margin-top:0;"),
                            tags$p(class = "text-muted",
                                   "Publications are currently linked at the species level and may include information relevant to multiple populations or designatable units."),
                            tags$p(span(class = "result-count", textOutput("csas_publication_count", inline = TRUE))),
                            div(style = "margin-bottom:15px;",
                                downloadButton("download_csas_zip",
                                               "Download All CSAS Documents",
                                               class = "btn-success")), 
                            br(),
                            DTOutput("csas_documents"))))),
                  
                  # SCIENCE DOCUMENTS TAB
                  tabPanel(
                    title = tagList(icon("book"), "Scientific Publications"),
                    value = "science_docs",
                    br(),
                    fluidRow(column(
                      width = 2,
                      div(class = "threat-card",
                          h4(icon("filter"), " Filters", class = "card-title"),
                          tags$p(style = "color:#6c757d; font-size:13px;",
                                 "Filter species records by status, range, species, and DU."),
                          selectInput("taxa_science", "Taxonomic Group",
                                      choices = taxa_choices,selected = "All"),
                          selectInput("listing_filter_science", "Listing Status",
                                      choices = listing_choices, selected = "All"),
                          selectInput("status_science", "SARA Status", choices = sara_choices),
                          selectInput("range_science", "Range", choices = range_choices),
                          selectInput("species_science", "Species",
                                      choices = sort(unique(species_master_app$common_name))),
                          selectInput("record_science", "Population / Designatable Unit",
                                      choices = NULL))),
                      column(
                        width = 10,
                        uiOutput("science_species_banner"),
                        div(class = "threat-card",
                            h3("Scientific Publications", style = "margin-top:0;"),
                            tags$p(class = "text-muted",
                                   "Publications include DFO Science reports, Canadian Wildlife Service technical reports, Wildlife Management Bulletins, Occasional Papers, and other government science publication series."),
                            tags$p(span(class = "result-count",
                                        textOutput("science_publication_count", inline = TRUE))),
                            div(style = "margin-bottom:15px;",
                                downloadButton("download_science_zip",
                                               label = "Download All Science Publications",
                                               icon = icon("download"),
                                               class = "btn-success")),
                            br(),
                            DTOutput("science_documents"))))),
                  
                  # JURISDICTION SUMMARY TAB
                  tabPanel(
                    title = tagList(icon("map"),"Jurisdiction Summary"),
                    value = "prov_sum",
                    br(),
                    fluidRow(province_selector_ui,
                             column(10, 
                                    h3(textOutput("province_title"), style = "margin-top:0;"),
                                    uiOutput("province_cards"),
                                    br(),
                                    div(class = "threat-card",
                                        h3("Species Records", style = "margin-top:0;"),
                                        DTOutput("province_species_table"))))))),
  # FOOTER INFORMATION
  hr(),
  tags$div(class = "footer-card app-footer",
           "Canadian Species at Risk Explorer v4.0",
           tags$br(),
           paste("Registry data last refreshed:", format(scrape_date, "%Y-%m-%d"))))