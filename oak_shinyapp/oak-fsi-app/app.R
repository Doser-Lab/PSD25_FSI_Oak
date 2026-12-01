# app.R
# Main entry point for the Oak FSI Shiny dashboard.
# Shiny requires either a single app.R (with ui + server + shinyApp()) or
# separate ui.R and server.R files. We use app.R for simplicity.
# All modules and global objects are sourced here before ui/server are defined.

source("global.R")
source("R/mod_home.R")
source("R/mod_overview.R")
source("R/mod_size.R")
source("R/mod_ecosub.R")
source("R/mod_ecoprov.R")
source("R/mod_traits.R")


# UI ----------------------------------------------------------------------
# dashboardPage() is from shinydashboard and provides the dark sidebar +
# content-area layout. The sidebar is fixed via CSS (see tags$style below)
# so it stays visible while the content area scrolls independently.

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(title = "Oak Forest Stability Index",
                  titleWidth = 240),
  
  dashboardSidebar(
    width = 240,
    
    # rFIA logo pinned above the nav items
    tags$div(
      style = paste0("text-align:center; padding:18px 16px 12px;",
                     " border-bottom:1px solid rgba(255,255,255,0.1);"),
      tags$img(src = "rFIA_logo.png",
               style = "max-width:180px; width:90%; height:auto;")
    ),
    
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("Home",                  tabName = "home",     icon = icon("house")),
      menuItem("Species overview",     tabName = "overview", icon = icon("chart-bar")),
      menuItem("FSI \u00d7 tree size", tabName = "size",     icon = icon("circle-dot")),
      menuItem("Subsection maps",      tabName = "ecosub",   icon = icon("map")),
      menuItem("Province maps",        tabName = "ecoprov",  icon = icon("map")),
      menuItem("Trait table",          tabName = "traits",   icon = icon("table"))
    ),
    
    # Global name mode toggle — a single radioButtons in app.R is passed as a
    # reactive to every module server so all panels switch together. Per-panel
    # radioButtons would have caused independent states and been confusing.
    tags$div(
      style = paste0("padding:10px 14px 6px;",
                     " border-top:1px solid rgba(255,255,255,0.1);",
                     " color:#b8c7ce; font-size:12px;"),
      tags$b("Species names:"),
      radioButtons(inputId = "global_name_mode",
                   label = NULL,
                   choices = c("Scientific" = "scientific",
                               "Common" = "common"),
                   selected = "scientific",
                   inline = FALSE)
    ),
    
    # Attribution in normal document flow (not position:absolute) so it is
    # reachable by scrolling the sidebar rather than being clipped by overflow.
    tags$div(
      style = paste0("padding:14px 14px 20px;",
                     " border-top:1px solid rgba(255,255,255,0.1);",
                     " color:#b8c7ce; font-size:10.5px; line-height:1.55;",
                     " word-wrap:break-word; white-space:normal;",
                     " margin-top:20px;"),
      "Pretorius, Shaver, Vickers & Doser (in review).", tags$br(),
      tags$a(href = "https://doserlab.com/", target = "_blank",
             style = "color:#b8c7ce; text-decoration:underline;",
             "SEFS Lab \u2197")
    )
  ),
  
  dashboardBody(
    tags$head(
      # Lato loaded from Google Fonts for all UI text.
      # Georgia (used in plots) is a system font — no import needed.
      tags$link(rel = "stylesheet",
                href = paste0("https://fonts.googleapis.com/css2?family=Lato:",
                              "ital,wght@0,300;0,400;0,700;1,400&display=swap")),
      tags$style(HTML("

        /* Global UI font ------------------------------------------------- */
        body, .content-wrapper, .sidebar,
        label, p, h1, h2, h3, h4, h5, h6,
        .box-header, .form-control, .btn,
        .selectize-input, .well, .shiny-input-container,
        .dataTables_wrapper, .nav-tabs,
        .alert, .text-muted {
          font-family: 'Lato', 'Helvetica Neue', Arial, sans-serif !important;
        }
        .sidebar-menu > li > a {
          font-size: 14px;
          font-family: 'Lato', sans-serif !important;
        }
        .box-header .box-title {
          font-size: 16px;
          font-weight: 700;
          font-family: 'Lato', sans-serif !important;
        }
        .main-header .logo, .main-header .navbar {
          font-family: 'Lato', sans-serif !important;
        }
        .hoverlayer { font-family: 'Lato', sans-serif; }

        /* Fixed sidebar -------------------------------------------------- */
        /* shinydashboard's sidebar scrolls with the page by default.        */
        /* position:fixed keeps it visible while the content area scrolls.   */
        /* .left-side is an alias shinydashboard uses in some versions.      */
        /* top:50px offsets below the 50px header bar.                       */
        /* z-index:810 keeps it above content but below modals (z~1050).     */
        .main-sidebar, .left-side {
          position: fixed !important;
          top: 50px !important;
          left: 0 !important;
          height: calc(100vh - 50px) !important;
          overflow-y: auto !important;
          z-index: 810 !important;
        }

        /* Content area --------------------------------------------------- */
        /* margin-left matches sidebar width so content is never hidden      */
        /* behind the fixed sidebar. overflow-y:visible lets the page body   */
        /* grow as tall as needed and use the browser's native scrollbar.    */
        .content-wrapper {
          margin-left: 240px !important;
          min-height: 100vh !important;
          overflow-y: visible !important;
        }

        /* Subtle sidebar scrollbar --------------------------------------- */
        .main-sidebar::-webkit-scrollbar { width: 4px; }
        .main-sidebar::-webkit-scrollbar-thumb {
          background: rgba(255,255,255,0.15);
          border-radius: 2px;
        }
      "))
    ),
    
    tabItems(
      
      # Home: landing page with overview, terminology, how-to, references
      tabItem(tabName = "home",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    mod_home_ui("home"))
              )
      ),
      
      # Panel 1: Species overview
      tabItem(tabName = "overview",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("chart-bar"), " Species overview",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               "Range-wide % FSI per oak species")),
                    mod_overview_ui("overview"))
              )
      ),
      
      # Panel 2: FSI x tree size
      tabItem(tabName = "size",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("circle-dot"), " FSI \u00d7 tree size",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               paste0("% FSI by tree size percentile, facetted by species,",
                                                      "plot order based on range-wide % FSI",
                                                      " (see Species overview)"))),
                    mod_size_ui("size"))
              )
      ),
      
      # Panel 3: Subsection maps + richness maps (tabs inside module)
      tabItem(tabName = "ecosub",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("map"), " Ecological subsection maps",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               paste0("Per-species FSI and oak species richness, ",
                                                      "facet order based on range-wide % FSI",
                                                      " (see Species overview)"))),
                    mod_ecosub_ui("ecosub"))
              )
      ),
      
      # Panel 4: Province maps
      tabItem(tabName = "ecoprov",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("map"), " Ecological province maps",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               paste0("Per-species FSI at the ecological province scale, ",
                                                      "facet order based on range-wide % FSI",
                                                      " (see Species overview)"))),
                    mod_ecoprov_ui("ecoprov"))
              )
      ),
      
      # Panel 5: Trait table
      tabItem(tabName = "traits",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = FALSE,
                    title = tagList(icon("table"), " Species trait table",
                                    tags$small(class = "text-muted",
                                               style = "font-size:12px; margin-left:10px;",
                                               paste0("Functional traits and FSI values",
                                                      " sorted by range-wide % FSI",
                                                      " (see Species overview)"))),
                    mod_traits_ui("traits"))
              )
      )
    )
  )
)


# Server ------------------------------------------------------------------
# server() runs once per user session (vs global.R which runs once total).
# input/output/session are session-specific — never share them across sessions.

server <- function(input, output, session) {
  
  mod_home_server("home")
  
  # reactiveVal for cross-panel species selection (mod_size -> other panels).
  # Currently only mod_size writes to this; other panels read it optionally.
  selected_species <- reactiveVal(character(0))
  
  # Status filter always shows all three — filtering is handled per-panel.
  all_status <- reactive(c("Expand", "Stable", "Decline"))
  
  # Wrap the global name mode input as a reactive so it can be passed into
  # module servers as an argument. Modules cannot access input$ from app.R
  # directly because each module has its own namespaced input scope.
  name_mode <- reactive(input$global_name_mode)
  
  mod_overview_server("overview",
                      selected_species = selected_species,
                      name_mode = name_mode)
   
  mod_size_server("size",
                  selected_species = selected_species,
                  status_filter = all_status,
                  name_mode = name_mode)
  
  # ecosub and ecoprov do not use status_filter — filtering is internal
  mod_ecosub_server("ecosub",
                    selected_species = selected_species,
                    name_mode = name_mode)
  
  mod_ecoprov_server("ecoprov",
                     selected_species = selected_species,
                     name_mode = name_mode)
  
  # Trait table has no name_mode — species column always shows scientific names
  mod_traits_server("traits",
                    selected_species = selected_species,
                    status_filter = all_status)
}

shinyApp(ui = ui, server = server)