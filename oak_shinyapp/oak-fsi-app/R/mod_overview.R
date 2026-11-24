# R/mod_overview.R
# Panel 1: Species overview scatter of range-wide %FSI.
# Changes from v1:
#   - Click shows info box below plot (no cross-panel selection from here)
#   - Trait-based filters: subgenus (Red/White) and habitat class
#   - Y-axis species names in italic via plotly ticktext
#   - Download button saves current plot as PNG with caption

# ── UI ────────────────────────────────────────────────────────────────────────

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      # ── Left controls ──────────────────────────────────────────────────────
      column(
        width = 3,
        wellPanel(
          h4("FSI Status"),
          checkboxGroupInput(
            inputId  = ns("status_filter"),
            label    = NULL,
            choices  = c("Expand", "Stable", "Decline"),
            selected = c("Expand", "Stable", "Decline")
          ),
          hr(),
          h4("Oak group"),
          checkboxGroupInput(
            inputId  = ns("subgenus_filter"),
            label    = NULL,
            choices  = subgenus_choices,
            selected = subgenus_choices
          ),
          hr(),
          h4("Habitat class"),
          checkboxGroupInput(
            inputId  = ns("habitat_filter"),
            label    = NULL,
            choices  = habitat_choices,
            selected = habitat_choices
          ),
          hr(),
          h4("Display"),
          checkboxInput(
            inputId = ns("show_ci"),
            label   = "Show 95% confidence intervals",
            value   = FALSE
          ),
          p(class = "text-muted", style = "font-size:11px; margin-top:-6px;",
            icon("circle-info"),
            " Status is determined from the absolute FSI confidence interval.",
            " % FSI CIs may therefore cross zero for Expand/Decline species."
          ),
          br(),
          p(class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
            span(style = "color:#08519C;", "\u25a0 Expanding"),
            br(),
            span(style = "color:darkgrey;", "\u25a0 Stable"),
            br(),
            span(style = "color:#A50F15;", "\u25a0 Declining"),
            br(), br(),
            icon("hand-pointer"), " Click a point to see species details."
          ),
          hr(),
          downloadButton(ns("download_plot"), "Download figure",
                         class = "btn-sm btn-default", style = "width:100%;")
        )
      ),
      
      # ── Right: plot + info box ─────────────────────────────────────────────
      column(
        width = 9,
        plotlyOutput(ns("fsi_reg_plot"), height = "580px"),
        uiOutput(ns("click_info"))
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

mod_overview_server <- function(id, selected_species) {
  moduleServer(id, function(input, output, session) {
    
    # ── Filtered data ─────────────────────────────────────────────────────────
    # Species that pass trait filters
    trait_filtered_species <- reactive({
      trait_lookup %>%
        filter(
          Subgenus      %in% input$subgenus_filter,
          habitat_broad %in% input$habitat_filter
        ) %>%
        pull(species)
    })
    
    plot_df <- reactive({
      req(input$status_filter)
      fsi_reg_df %>%
        filter(
          FSI_STATUS %in% input$status_filter,
          species    %in% trait_filtered_species()
        ) %>%
        left_join(trait_lookup, by = "species") %>%
        mutate(
          species_f = factor(species, levels = rev(species_order)),
          tooltip   = paste0(
            "<b><i>Q. ", species, "</i></b><br>",
            "% FSI: ", round(PERC_FSI, 2), "%<br>",
            "Status: ", FSI_STATUS, "<br>",
            "Oak group: ", Subgenus, "<br>",
            "Habitat: ", habitat_class, "<br>",
            "Plots: ", nPlots
          )
        )
    })
    
    # ── Build the ggplot object (also used for download) ──────────────────────
    build_plot <- reactive({
      df <- plot_df()
      
      # Only show connector segments when CIs are hidden — too busy together
      show_ci <- isTRUE(input$show_ci) && "PERC_FSI_INT" %in% names(df)
      
      p <- df %>%
        ggplot(aes(
          x          = PERC_FSI,
          y          = species_f,
          color      = FSI_STATUS,
          text       = tooltip,
          customdata = species
        )) +
        geom_vline(xintercept = 0, linetype = "dashed",
                   color = "grey60", linewidth = 0.8)
      
      # Segments drawn before points so points sit on top
      if (!show_ci) {
        p <- p +
          geom_segment(
            aes(y = species_f, yend = species_f, x = 0, xend = PERC_FSI),
            color = "lightgrey", linewidth = 0.6
          )
      }
      
      p <- p +
        geom_point(size = 3) +
        scale_color_manual(
          values = status_colours,
          breaks = c("Expand", "Stable", "Decline"),
          name   = "Status"
        ) +
        scale_y_discrete(labels = function(x) paste0("Q. ", x)) +
        labs(x = "% Forest Stability Index", y = NULL) +
        theme_oak() +
        theme(axis.text.y = element_text(face = "italic", size = 11,
                                         colour = sapply(rev(species_order), function(sp) {
                                           col <- unname(status_colours[
                                             fsi_reg_df$FSI_STATUS[fsi_reg_df$species == sp]])
                                           if (length(col) == 0 || is.na(col)) "darkgrey" else col
                                         })))
      
      if (show_ci) {
        p <- p +
          geom_errorbarh(
            data = df,
            aes(y    = species_f,
                xmin = PERC_FSI - PERC_FSI_INT,
                xmax = PERC_FSI + PERC_FSI_INT),
            inherit.aes = FALSE,
            height = 0.3,
            alpha  = 0.45,
            colour = "grey40"
          )
      }
      p
    })
    
    # ── Render plotly ─────────────────────────────────────────────────────────
    output$fsi_reg_plot <- renderPlotly({
      df <- plot_df()
      p  <- build_plot()
      
      pl <- ggplotly(p, tooltip = "text",
                     source = session$ns("fsi_reg_plot"))
      pl <- event_register(pl, "plotly_click")
      
      # Extract the tick positions plotly actually computed, then replace
      # text with coloured italic labels — avoids the misalignment that
      # occurs when we assume 0-based integer positions
      existing_tickvals <- pl$x$layout$yaxis$tickvals
      existing_ticktext <- pl$x$layout$yaxis$ticktext
      
      # Map each plotly tick label (plain species name) to its coloured version
      coloured_ticktext <- sapply(existing_ticktext, function(txt) {
        # plotly renders factor levels as plain text
        sp  <- sub("^Q\\. ", "", txt)   # strip "Q. " prefix if present
        col <- unname(status_colours[fsi_reg_df$FSI_STATUS[fsi_reg_df$species == sp]])
        if (length(col) == 0 || is.na(col)) col <- "darkgrey"
        paste0("<i style='color:", col, ";'>Q. ", sp, "</i>")
      })
      
      pl <- layout(pl,
                   yaxis  = list(ticktext = coloured_ticktext,
                                 tickvals = existing_tickvals,
                                 tickmode = "array"),
                   margin = list(l = 130, b = 60, r = 20),
                   legend = list(orientation = "v",
                                 x = 1.02, xanchor = "left",
                                 y = 0.5,  yanchor = "middle"),
                   hoverlabel = list(bgcolor = "white", font = list(size = 13)))
      
      # Force point traces to full opacity — plotly sometimes dims them
      # when the plot re-renders after CI toggle
      for (i in seq_along(pl$x$data)) {
        tr <- pl$x$data[[i]]
        if (!is.null(tr$mode) && grepl("markers", tr$mode)) {
          pl$x$data[[i]]$marker$opacity <- 1
        }
      }
      
      pl <- config(pl,
                   displaylogo = FALSE,
                   modeBarButtonsToRemove = c("lasso2d", "select2d",
                                              "autoScale2d",
                                              "hoverCompareCartesian"))
      pl
    })
    
    # ── Click → info box (no cross-panel selection) ───────────────────────────
    clicked_species <- reactiveVal(NULL)
    
    observeEvent(
      event_data("plotly_click", source = session$ns("fsi_reg_plot")),
      {
        click <- event_data("plotly_click",
                            source = session$ns("fsi_reg_plot"))
        req(!is.null(click), !is.null(click$customdata))
        sp <- click$customdata
        # Toggle: click same species again to dismiss
        if (identical(clicked_species(), sp)) {
          clicked_species(NULL)
        } else {
          clicked_species(sp)
        }
      },
      ignoreInit = TRUE
    )
    
    output$click_info <- renderUI({
      sp <- clicked_species()
      if (is.null(sp)) {
        return(NULL)
      }
      
      row <- plot_df() %>% filter(species == sp)
      if (nrow(row) == 0) return(NULL)
      
      status    <- row$FSI_STATUS[1]
      col       <- unname(status_colours[status])
      ci_str    <- if (is.na(row$PERC_FSI_INT[1])) "N/A" else {
        lo <- round(row$PERC_FSI[1] - row$PERC_FSI_INT[1], 2)
        hi <- round(row$PERC_FSI[1] + row$PERC_FSI_INT[1], 2)
        paste0("[", lo, "%, ", hi, "%]")
      }
      
      div(
        style = paste0(
          "margin-top:10px; padding:10px 16px; border-radius:6px;",
          " border-left:4px solid ", col, ";",
          " background:#f8f9fa; font-size:13px;"
        ),
        tags$b(tags$i(paste0("Q. ", sp))), br(),
        tags$b("% FSI: "),
        span(style = paste0("color:", col, "; font-weight:600;"),
             paste0(round(row$PERC_FSI[1], 2), "%")),
        br(),
        tags$b("95% CI: "),
        span(style = "color:#555;", ci_str),
        br(),
        tags$b("Range-wide status: "),
        span(style = paste0("color:", col, ";"), status),
        br(),
        tags$b("Oak group: "), row$Subgenus[1], br(),
        tags$b("Habitat: "), row$habitat_class[1], br(),
        tags$b("No. plots: "), row$nPlots[1],
        br(), br(),
        actionLink(session$ns("dismiss_click"), "Dismiss",
                   style = "font-size:12px; color:#888;")
      )
    })
    
    observeEvent(input$dismiss_click, { clicked_species(NULL) })
    
    # ── Download handler ──────────────────────────────────────────────────────
    output$download_plot <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_overview_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        # Build descriptive caption from active filters
        status_str  <- paste(input$status_filter,  collapse = ", ")
        subgen_str  <- paste(input$subgenus_filter, collapse = ", ")
        habitat_str <- paste(input$habitat_filter,  collapse = "; ")
        caption <- paste0(
          "Fig. Range-wide % Forest Stability Index (FSI) per eastern US oak species. ",
          "Points are colour-coded by range-wide status: blue indicates species with ",
          "significantly positive FSI (expanding), red indicates significantly negative FSI ",
          "(declining), and grey indicates stable species or those whose 95% confidence ",
          "interval crosses zero (NS, not significant). ",
          "Pretorius et al. (in prep.)"
        )
        tmp <- download_plot_png(build_plot(), caption,
                                 width = 10,
                                 height = max(4, nrow(plot_df()) * 0.28 + 1))
        file.copy(tmp, file)
      }
    )
    
  })
}