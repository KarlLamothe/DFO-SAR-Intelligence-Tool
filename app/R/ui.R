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

################################################################################
################################################################################
# USER INTERFACE (UI)
# The application is organized into four major tabs: Dashboard, Species 
# Information, Species Documents, Province Summary
################################################################################
################################################################################
ui <- fluidPage(
  #application theme
  tags$head(tags$style(HTML("
      .small-box {
        text-align: center;
      }
      .small-box h3 {
        font-size: 32px;
        font-weight: bold;
      }
      .small-box p {
        font-size: 18px;
      }
      table.dataTable a:hover {
      text-decoration: underline;
      color: #0a58ca;
      background-color: #f8f9fa;
      font-weight: 500;
      }
      table.dataTable tbody tr:hover {
      background-color: #f5f9ff !important;
      }
      table.dataTable.stripe tbody tr.odd {
      background-color: #fafafa;
      }
      table.dataTable thead th {
      font-weight: 700;
      }
      .badge-yes {
      background-color: #d4edda;
      color: #155724;
      padding: 5px 12px;
      border-radius: 14px;
      font-size: 12px;
      font-weight: 700;
      }
      .badge-no {
      background-color: #f8d7da;
      color: #721c24;
      padding: 5px 12px;
      border-radius: 14px;
      font-size: 12px;
      font-weight: 700;
      }
      .threat-card {
      background-color: #f8f9fa;
      border: 1px solid #d0d7de;
      border-radius: 8px;
      padding: 12px;
      box-shadow: 0 2px 6px rgba(0,0,0,0.08);
      margin-bottom: 15px;
      }
      .form-group {
      margin-bottom: 10px;
      }
      .status-endangered {
      background-color: #f8d7da;
      color: #721c24;
      padding: 4px 10px;
      border-radius: 12px;
      font-size: 12px;
      font-weight: 600;
      white-space: nowrap;
      }
      .status-threatened {
      background-color: #fff3cd;
      color: #856404;
      padding: 4px 10px;
      border-radius: 12px;
      font-size: 12px;
      font-weight: 600;
      white-space: nowrap;
      }
      .status-extirpated {
      background-color: #e2d9f3;
      color: #5a3e8c;
      padding: 4px 10px;
      border-radius: 12px;
      font-size: 12px;
      font-weight: 600;
      white-space: nowrap;
      }
      .status-special {
      background-color: #d1ecf1;
      color: #0c5460;
      padding: 4px 10px;
      border-radius: 12px;
      font-size: 12px;
      font-weight: 600;
      white-space: nowrap;
      }
      .recovery-card {
      border-radius: 8px;
      padding: 12px;
      text-align: center;
      min-height: 120px;
      }
      .recovery-card h3 {
       margin-top: 5px;
       margin-bottom: 5px;
      }
      .recovery-card p {
       margin-bottom: 0;
       font-weight: 500;
      }
      .footer-card {
      padding:15px;
      max-width: 700px;
      font-size:0.9em;
      }
      .card-title {
      color: #2c5aa0;
      font-weight: 600;
      }
      .badge-na {
      background-color: #e9ecef;
      color: #495057;
      padding: 5px 12px;
      border-radius: 14px;
      font-size: 12px;
      font-weight: 700;
      }
      .content-card {
      background:white;
      border:1px solid #dee2e6;
      border-radius:10px;
      padding:20px;
      margin-bottom:15px;
      }
      .nav-pills .nav-link {
      color: #2c5aa0 !important;
      }
      .nav-pills .nav-link:hover {
      background-color: #eef4ff;
      }
      .nav-pills .nav-link.active {
      background-color: #2c5aa0;
      font-weight: 700 !important;
      color:white !important;
      border-radius: 8px;
}"))),
  theme = bs_theme(version = 5, bootswatch = "cosmo"),
  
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
                           div(style = "background-color:#f8f9fa;
                       border:1px solid #dee2e6;
                       border-radius:10px;
                       padding:15px;
                       margin-top:5px;
                       margin-bottom:15px;",
                               h3("Quick Start",style = "margin-top:0;"),
                               tags$ol(
                                 tags$li("Use Species Information to explore species profiles and recovery information."),
                                 tags$li("Use Recovery Documents to review recovery strategies, action plans, management plans, and progress reports."),
                                 tags$li("Use CSAS Publications to review documents developed during Canadian Science Advisory Secretariat (CSAS) processes."),
                                 tags$li("Use Scientific Publications to identify DFO Science and Canadian Wildlife Service reports related to species at risk."),
                                 tags$li("Use Jurisdiction Summary to summarize species and recovery planning information by jurisdiction.")),
                               h4("Important Notes"),
                               tags$ul(tags$li("Data are refreshed periodically from the source API. Update frequency is not fixed and will depend on the availability of new information and maintenance capacity.")),
                               fluidRow(column(6,h4("Data Sources"),
                                               tags$ul(
                                                 tags$li("Species at Risk Public Registry"),
                                                 tags$li("Species profile pages"),
                                                 tags$li("Recovery and planning documents"),
                                                 tags$li("CSAS publications"),
                                                 tags$li("DFO Science technical, manuscript, and data reports"),
                                                 tags$li("Canadian Wildlife Service technical reports, bulletins, and occasional papers"))),
                                        column(6,h4("Application Coverage"),
                                               tags$ul(
                                                 tags$li(
                                                   paste(n_distinct(species_master_app$record_name),
                                                         "species records")),
                                                 tags$li(paste(n_distinct(species_documents$document_id),
                                                               "Registry documents"))))))),
                  
                  # SPECIES INFORMATION
                  tabPanel(title = tagList(icon("fish"),"Species Information"),
                           value = "species_info",
                           br(),
                           fluidRow(species_selector_ui,
                                    column(9,
                                           style = "margin-top: -8px;",
                                           uiOutput("species_header"),
                                           br(),
                                           
                                           hr(style = "margin-top:20px; margin-bottom:20px;"),
                                           h3("Description"),
                                           textOutput("description"),
                                           
                                           hr(style = "margin-top:20px; margin-bottom:20px;"),
                                           h3("Population"),
                                           textOutput("population"),
                                           
                                           hr(style = "margin-top:20px; margin-bottom:20px;"),
                                           h3("Habitat"),
                                           textOutput("habitat"),
                                           
                                           hr(style = "margin-top:20px; margin-bottom:20px;"),
                                           h3("Biology"),
                                           textOutput("biology"),
                                           
                                           hr(style = "margin-top:20px; margin-bottom:20px;"),
                                           h3("Threats"),
                                           textOutput("profile_threats")))),
                  
                  # RECOVERY DOCUMENTS TAB
                  tabPanel(title = tagList(icon("file-lines"),"Recovery Documents"),
                           value = "species_docs",
                           br(),
                           fluidRow(species_documents_selector_ui, 
                                    column(10,
                                           uiOutput("documents_species_banner"),
                                           div(class = "threat-card",
                                               h3("Legislated Recovery Documents", style = "margin-top:0;"),
                                               div(style = "margin-bottom:15px;",
                                                   downloadButton("download_document_zip",
                                                                  icon("download"),
                                                                  "Download All Recovery PDFs",
                                                                  class = "btn-success")),
                                               br(),
                                               DTOutput("documents"),
                                               tags$p(style = "font-size:12px; color:gray;",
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
                            h3("Canadian Science Advisory Secretariat (CSAS) Publications"),
                            tags$p(class = "text-muted",
                                   "Publications are currently linked at the species level and may include information relevant to multiple populations or designatable units."),
                            tags$p(style = "color:#6c757d;", textOutput("csas_publication_count")),
                            div(style = "margin-bottom:15px;",
                                downloadButton("download_csas_zip",icon("download"),
                                               "Download All CSAS Documents",class = "btn-success")), 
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
                            h3("Scientific Publications"),
                            tags$p(class = "text-muted",
                                   "Publications include DFO Science reports, Canadian Wildlife Service technical reports, Wildlife Management Bulletins, Occasional Papers, and other government science publication series."),
                            tags$p(style = "color:#6c757d;", textOutput("science_publication_count")),
                            div(style = "margin-bottom:15px;",
                                downloadButton("download_science_zip",icon("download"),class = "btn-success",
                                               "Download All Science Publications")), 
                            br(),
                            DTOutput("science_documents"))))),
                  
                  # JURISDICTION SUMMARY TAB
                  tabPanel(
                    title = tagList(icon("map"),"Jurisdiction Summary"),
                    value = "prov_sum",
                    div(style = "max-width:1200px; margin-left:10px; padding-left:10px;",
                        br(),
                        fluidRow(province_selector_ui,
                                 column(10,
                                        h3(textOutput("province_title")),
                                        fluidRow(uiOutput("province_cards")),
                                        br(),
                                        div(class = "threat-card",
                                            h3("Species Records"),
                                            DTOutput("province_species_table")))))))),
  # FOOTER INFORMATION
  hr(),
  tags$div(style = "font-size:12px;",
           class = "footer-card",
           "Canadian Species at Risk Explorer v4.0",
           tags$br(),
           paste("Registry data last refreshed:", format(scrape_date, "%Y-%m-%d")),
           tags$br(),
           paste("Application updated:", format(Sys.Date(), "%Y-%m-%d"))))