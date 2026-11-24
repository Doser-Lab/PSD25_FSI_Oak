# R/mod_traits.R
# Panel 6: Interactive species trait table.
# Sortable, searchable, filterable. CSV download of filtered data.

# ── UI ────────────────────────────────────────────────────────────────────────

mod_traits_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        width = 3,
        wellPanel(
          h4("Filters"),
          checkboxGroupInput(
            inputId  = ns("status_filter"),
            label    = "FSI status:",
            choices  = c("Expand", "Stable", "Decline"),
            selected = c("Expand", "Stable", "Decline")
          ),
          hr(),
          checkboxGroupInput(
            inputId  = ns("subgenus_filter"),
            label    = "Oak group:",
            choices  = subgenus_choices,
            selected = subgenus_choices
          ),
          hr(),
          checkboxGroupInput(
            inputId  = ns("habitat_filter"),
            label    = "Habitat class:",
            choices  = habitat_choices,
            selected = habitat_choices
          ),
          hr(),
          h4("Display"),
          p(class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
            "Status text colour:",
            br(), span(style = "color:#08519C;", "\u25a0 Expanding"),
            br(), span(style = "color:darkgrey;",  "\u25a0 Stable"),
            br(), span(style = "color:#A50F15;", "\u25a0 Declining"),
            br(), br(),
            tags$b("% FSI CI:"), " 95% confidence interval on the",
            " % Forest Stability Index (percentage scale).",
            br(), br(),
            tags$b("No. plots:"), " total number of FIA plots across the",
            " species' range in which the species was recorded.",
            br(), br(),
            "Tolerance metrics shown on their original scales (not normalised):",
            br(),
            tags$b("Fire tol."), " \u2014 USDA Fire Effects Information System Reviews",
            br(),
            tags$b("Shade tol."), " \u2014 Niinemets & Valladares (2006)",
            br(),
            tags$b("Drought tol."), " \u2014 Woodbridge et al. (2022)",
            br(), br(),
            icon("hand-pointer"), " Click any column header to sort."
          ),
          hr(),
          downloadButton(ns("download_csv"), "Download CSV",
                         class = "btn-sm btn-default",
                         style = "width:100%;")
        )
      ),
      column(
        width = 9,
        DT::dataTableOutput(ns("trait_table"))
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

mod_traits_server <- function(id, selected_species, status_filter) {
  moduleServer(id, function(input, output, session) {
    
    # ── Build display table ───────────────────────────────────────────────────
    table_df <- reactive({
      fsi_reg_df %>%
        select(species, PERC_FSI, PERC_FSI_INT, FSI_STATUS, nPlots) %>%
        left_join(trait_lookup, by = "species") %>%
        filter(
          FSI_STATUS    %in% input$status_filter,
          Subgenus      %in% input$subgenus_filter,
          habitat_broad %in% input$habitat_filter
        ) %>%
        arrange(
          factor(FSI_STATUS, levels = c("Expand", "Stable", "Decline")),
          desc(PERC_FSI)
        ) %>%
        transmute(
          # (5) Habitat moved to last; (2) Notes removed
          Species        = paste0("Q. ", species),
          `Common name`  = unname(common_names[species]),
          `Oak group`    = Subgenus,
          `% FSI`        = round(PERC_FSI, 2),
          # CI shown as +/- to avoid Excel encoding issues with ±
          `% FSI CI`     = ifelse(
            is.na(PERC_FSI_INT), "N/A",
            paste0("+/-", round(PERC_FSI_INT, 2))
          ),
          `Status`       = FSI_STATUS,
          `Fire tol.`    = fire_tolerance,
          `Shade tol.`   = round(as.numeric(shade_tolerance), 1),
          `Drought tol.` = round(as.numeric(drought_tolerance), 1),
          `No. plots`    = nPlots,
          `Habitat`      = habitat_class,   # (5) last column
          .status        = FSI_STATUS
        )
    })
    
    # ── Render DT ─────────────────────────────────────────────────────────────
    output$trait_table <- DT::renderDataTable({
      df         <- table_df()
      display_df <- df %>% select(-.status)
      
      DT::datatable(
        display_df,
        rownames   = FALSE,
        escape     = FALSE,
        selection  = "none",
        options    = list(
          pageLength = 30,
          scrollX    = TRUE,
          autoWidth  = TRUE,
          dom        = "frtip",
          order      = list(),
          columnDefs = list(
            # Species (col 0): italic
            list(targets = 0,
                 render  = DT::JS(
                   "function(data, type, row) {",
                   "  return type === 'display' ?",
                   "    '<i>' + data + '</i>' : data;",
                   "}"
                 )),
            # % FSI (col 3): bold + coloured by status (col 5 = .status index)
            # Use row[5] which is the Status column value
            list(targets = 3,
                 render  = DT::JS(
                   "function(data, type, row) {",
                   "  if (type !== 'display') return data;",
                   # (3) grey if Stable, blue if Expand, red if Decline
                   "  var status = row[5];",
                   "  var col = status === 'Expand'  ? '#08519C' :",
                   "            status === 'Decline' ? '#A50F15' : '#888';",
                   "  return '<b style=\"color:' + col + '\">' + data + '</b>';",
                   "}"
                 )),
            # Status (col 5): coloured bold text
            list(targets = 5,
                 render  = DT::JS(
                   "function(data, type, row) {",
                   "  if (type !== 'display') return data;",
                   "  var col = data === 'Expand'  ? '#08519C' :",
                   "            data === 'Decline' ? '#A50F15' : '#888';",
                   "  return '<span style=\"color:' + col +",
                   "         '; font-weight:600;\">' + data + '</span>';",
                   "}"
                 )),
            # Habitat (col 10): wrap text
            list(targets = 10, width = "180px")
          )
        )
      )
    })
    
    # ── CSV download ───────────────────────────────────────────────────────────
    output$download_csv <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_traits_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        # +/- used directly in data so no encoding issues with Excel
        df <- table_df() %>% select(-.status)
        write.csv(df, file, row.names = FALSE)
      }
    )
    
  })
}