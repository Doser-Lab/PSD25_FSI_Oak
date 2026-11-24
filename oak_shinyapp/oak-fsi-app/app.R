# app.R
# Main entry point for the Oak FSI Shiny dashboard.

source("global.R")
source("R/mod_overview.R")
source("R/mod_size.R")
source("R/mod_ecosub.R")
source("R/mod_ecoprov.R")
source("R/mod_traits.R")

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = tagList(
      "Oak Forest Stability Index"
    ),
    titleWidth = 240
  ),
  
  dashboardSidebar(
    width = 240,
    # Logo at the very top of the sidebar (above nav items)
    tags$div(
      style = paste0(
        "text-align:center; padding:18px 16px 12px;",
        " border-bottom:1px solid rgba(255,255,255,0.1);"
      ),
      tags$img(src = "rFIA_logo.png",
               style = "max-width:180px; width:90%; height:auto;")
    ),
    sidebarMenu(
      id = "sidebar_menu",
      
      menuItem("Species overview",     tabName = "overview", icon = icon("chart-bar")),
      menuItem("FSI \u00d7 tree size", tabName = "size",     icon = icon("circle-dot")),
      menuItem("Subsection maps",      tabName = "ecosub",   icon = icon("map")),
      menuItem("Province maps",        tabName = "ecoprov",  icon = icon("map")),
      menuItem("Trait table",          tabName = "traits",   icon = icon("table"))
    ),
    # Attribution — normal flow at end of sidebar, visible when scrolled down
    tags$div(
      style = paste0(
        "padding:14px 14px 20px;",
        " border-top:1px solid rgba(255,255,255,0.1);",
        " color:#b8c7ce; font-size:10.5px; line-height:1.55;",
        " word-wrap:break-word; white-space:normal;",
        " margin-top:20px;"
      ),
      "FIA data accessed via the ",
      tags$a(href = "https://doserlab.com/files/rfia/", target = "_blank",
             style = "color:#b8c7ce; text-decoration:underline;", "rFIA"),
      " R package (v1.2.0) from the USDA FIADB.",
      tags$br(),
      "Ecological regions from USGS ECOMAP.",
      tags$br(),
      "Pretorius, Shaver, Vickers & Doser (in prep.).",
      tags$br(),
      tags$a(href = "https://doserlab.com/", target = "_blank",
             style = "color:#b8c7ce; text-decoration:underline;",
             "SEFS Lab \u2197")
    )
  ),
  
  dashboardBody(
    tags$head(
      # Load Lato from Google Fonts for the UI
      tags$link(rel  = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Lato:ital,wght@0,300;0,400;0,700;1,400&display=swap"),
      tags$style(HTML("
        /* ── Global UI font ── */
        body, .content-wrapper, .sidebar,
        label, p, h1, h2, h3, h4, h5, h6,
        .box-header, .form-control, .btn,
        .selectize-input, .well, .shiny-input-container,
        .dataTables_wrapper, .nav-tabs,
        .alert, .text-muted {
          font-family: 'Lato', 'Helvetica Neue', Arial, sans-serif !important;
        }

        /* ── Sidebar ── */
        .sidebar-menu > li > a {
          font-size: 14px;
          font-family: 'Lato', sans-serif !important;
        }

        /* ── Box headers ── */
        .box-header .box-title {
          font-size: 16px;
          font-weight: 700;
          font-family: 'Lato', sans-serif !important;
        }

        /* ── Header bar ── */
        .main-header .logo, .main-header .navbar {
          font-family: 'Lato', sans-serif !important;
        }

        /* ── Plotly hover labels ── */
        .hoverlayer { font-family: 'Lato', sans-serif; }

        /* ── Fixed sidebar — stays visible while content scrolls ── */
        .main-sidebar,
        .left-side {
          position: fixed !important;
          top: 50px !important;
          left: 0 !important;
          height: calc(100vh - 50px) !important;
          overflow-y: auto !important;
          z-index: 810 !important;
        }
        /* Content area scrolls independently */
        .content-wrapper {
          margin-left: 240px !important;
          min-height: 100vh !important;
          overflow-y: visible !important;
        }
        /* Subtle scrollbar on sidebar */
        .main-sidebar::-webkit-scrollbar { width: 4px; }
        .main-sidebar::-webkit-scrollbar-thumb {
          background: rgba(255,255,255,0.15);
          border-radius: 2px;
        }
      "))
    ),
    
    tabItems(
      
      # Panel 1 ── Species overview
      tabItem(tabName = "overview",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("chart-bar"), " Species overview",
                                    tags$small(class="text-muted",
                                               style="font-size:12px; margin-left:10px;",
                                               "Range-wide % FSI per oak species")),
                    mod_overview_ui("overview"))
              )
      ),
      
      # Panel 2 ── FSI × tree size
      tabItem(tabName = "size",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("circle-dot"), " FSI \u00d7 tree size",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               "% FSI by tree size percentile, facetted by species \u2014 plot order based on range-wide % FSI (see Species overview)")),
                    mod_size_ui("size"))
              )
      ),
      
      # Panels 3 + 4 -- Subsection maps + Richness maps (tabs inside module)
      tabItem(tabName = "ecosub",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("map"), " Ecological subsection maps",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               "Per-species FSI and oak species richness \u2014 facet order based on range-wide % FSI (see Species overview)")),
                    mod_ecosub_ui("ecosub"))
              )
      ),
      
      # Panel 5 ── Province maps
      tabItem(tabName = "ecoprov",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("map"), " Ecological province maps",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               "Per-species FSI at the ecological province scale \u2014 facet order based on range-wide % FSI (see Species overview)")),
                    mod_ecoprov_ui("ecoprov"))
              )
      ),
      
      # Panel 6 ── Trait table
      tabItem(tabName = "traits",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("table"), " Species trait table",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               "Functional traits and FSI values \u2014 sorted by range-wide % FSI (see Species overview)")),
                    mod_traits_ui("traits"))
              )
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  
  # selected_species kept for cross-panel click linking (mod_size → ecosub etc.)
  selected_species <- reactiveVal(character(0))
  
  # All status values always shown — filtering is per-panel now
  all_status <- reactive(c("Expand", "Stable", "Decline"))
  
  # Wire up modules
  mod_overview_server("overview", selected_species = selected_species)
  
  mod_size_server("size",
                  selected_species = selected_species,
                  status_filter    = all_status)
  
  mod_ecosub_server("ecosub",
                    selected_species = selected_species,
                    status_filter    = all_status)
  
  mod_ecoprov_server("ecoprov",
                     selected_species = selected_species,
                     status_filter    = all_status)
  
  mod_traits_server("traits",
                    selected_species = selected_species,
                    status_filter    = all_status)
}

shinyApp(ui = ui, server = server)