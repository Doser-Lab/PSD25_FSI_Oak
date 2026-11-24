# mod_overview.R
# Panel 1: Range-wide % FSI lollipop chart, one point per species.
# Uses plotly (not ggplot2) for the interactive version so click events and
# coloured italic y-axis labels are possible. build_plot() returns a ggplot
# object shared between the interactive renderPlotly and the PNG download.


# UI ----------------------------------------------------------------------

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(width = 3,
             wellPanel(
               h4("FSI Status"),
               checkboxGroupInput(inputId = ns("status_filter"),
                                  label = NULL,
                                  choices = c("Expand", "Stable", "Decline"),
                                  selected = c("Expand", "Stable", "Decline")),
               hr(),
               h4("Oak group"),
               checkboxGroupInput(inputId = ns("subgenus_filter"),
                                  label = NULL,
                                  choices = subgenus_choices,
                                  selected = subgenus_choices),
               hr(),
               h4("Habitat class"),
               checkboxGroupInput(inputId = ns("habitat_filter"),
                                  label = NULL,
                                  choices = habitat_choices,
                                  selected = habitat_choices),
               hr(),
               h4("Display"),
               checkboxInput(inputId = ns("show_ci"),
                             label = "Show 95% confidence intervals",
                             value = FALSE),
               p(class = "text-muted", style = "font-size:11px; margin-top:-6px;",
                 icon("circle-info"),
                 " Status is determined from the absolute FSI confidence interval.",
                 " % FSI CIs may therefore cross zero for Expand/Decline species."),
               br(),
               p(class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
                 span(style = "color:#08519C;", "\u25a0 Expanding"), br(),
                 span(style = "color:darkgrey;", "\u25a0 Stable"), br(),
                 span(style = "color:#A50F15;", "\u25a0 Declining"), br(), br(),
                 icon("hand-pointer"), " Click a point to see species details."),
               hr(),
               downloadButton(ns("download_plot"), "Download figure",
                              class = "btn-sm btn-default", style = "width:100%;")
             )),
      column(width = 9,
             plotlyOutput(ns("fsi_reg_plot"), height = "580px"),
             uiOutput(ns("click_info")))
    )
  )
}


# Server ------------------------------------------------------------------

mod_overview_server <- function(id, selected_species, name_mode = reactive("scientific")) {
  moduleServer(id, function(input, output, session) {
    
    # Filtered data -------------------------------------------------------
    
    # Species passing the trait sidebar filters
    trait_filtered_species <- reactive({
      trait_lookup %>%
        filter(Subgenus %in% input$subgenus_filter,
               habitat_broad %in% input$habitat_filter) %>%
        pull(species)
    })
    
    plot_df <- reactive({
      # req() stops execution silently if status_filter is NULL (all unchecked)
      req(input$status_filter)
      fsi_reg_df %>%
        filter(FSI_STATUS %in% input$status_filter,
               species %in% trait_filtered_species()) %>%
        left_join(trait_lookup, by = "species") %>%
        mutate(species_f = factor(species, levels = rev(species_order)),
               tooltip = paste0("<b>", species_full_html(species), "</b><br>",
                                "% FSI: ", round(PERC_FSI, 2), "%<br>",
                                "Status: ", FSI_STATUS, "<br>",
                                "Oak group: ", Subgenus, "<br>",
                                "Habitat: ", habitat_class, "<br>",
                                "Plots: ", nPlots))
    })
    
    # Build plot ----------------------------------------------------------
    # Returns a ggplot object used by both renderPlotly and downloadHandler.
    # Segments are added before points so points render on top in plotly
    # (plotly draws traces in list order — later = on top).
    
    build_plot <- reactive({
      df <- plot_df()
      # Suppress CI bars when segments are shown — too visually busy together
      show_ci <- isTRUE(input$show_ci) && "PERC_FSI_INT" %in% names(df)
      
      p <- df %>%
        ggplot(aes(x = PERC_FSI, y = species_f, color = FSI_STATUS,
                   text = tooltip, customdata = species)) +
        geom_vline(xintercept = 0, linetype = "dashed",
                   color = "grey60", linewidth = 0.8)
      
      if (!show_ci) {
        p <- p +
          geom_segment(aes(y = species_f, yend = species_f, x = 0, xend = PERC_FSI),
                       color = "lightgrey", linewidth = 0.6)
      }
      
      # CI bars coloured by status (same palette as points). Drawn before
      # geom_point so points sit on top; show.legend = FALSE keeps the legend
      # to one entry per status.
      if (show_ci) {
        p <- p +
          geom_errorbarh(aes(y = species_f,
                             xmin = PERC_FSI - PERC_FSI_INT,
                             xmax = PERC_FSI + PERC_FSI_INT,
                             colour = FSI_STATUS),
                         inherit.aes = FALSE, show.legend = FALSE,
                         height = 0.3, alpha = 0.6, linewidth = 0.7)
      }

      p <- p +
        geom_point(size = 3) +
        scale_color_manual(values = status_colours,
                           breaks = c("Expand", "Stable", "Decline"),
                           name = "Status") +
        # species_label() from global.R handles scientific vs common name mode
        scale_y_discrete(labels = function(x) species_label(x, name_mode())) +
        labs(x = "% Forest Stability Index", y = NULL) +
        theme_oak() +
        # Colours must match the filtered species in their plotted order
        # (rev factor levels of the filtered df, not rev(species_order) which
        # includes all 26 species and produces a mismatched colour vector
        # when a subset is shown)
        # Downloaded figure uses plain black italic labels — the point colours
        # already convey status and the colour-coding logic is unreliable in
        # ggplot when species are filtered. Colour coding is handled by the
        # plotly ticktext hack in the interactive version only.
        theme(axis.text.y = element_text(face = "italic", size = 11,
                                         colour = "black"))
      p
    })
    
    # Render plotly -------------------------------------------------------
    
    output$fsi_reg_plot <- renderPlotly({
      p <- build_plot()
      pl <- ggplotly(p, tooltip = "text", source = session$ns("fsi_reg_plot"))
      pl <- event_register(pl, "plotly_click")
      
      # ggplotly() strips HTML from scale_y_discrete labels and renders plain
      # text y-axis ticks. We recover the plotly-computed tick text (which
      # contains the plain species labels rendered by scale_y_discrete) and
      # inject coloured/italic HTML using tickmode = "array".
      # We parse the epithet from plotly's own ticktext rather than mapping
      # integer tickvals through factor levels — the factor levels include ALL
      # species even when filtered, so integer positions would map to the wrong
      # species when a subset (e.g. Decline only) is shown.
      existing_tickvals <- pl$x$layout$yaxis$tickvals
      existing_ticktext <- pl$x$layout$yaxis$ticktext
      coloured_ticktext <- sapply(existing_ticktext, function(txt) {
        # ticktext is always "Q. epithet" in scientific mode or the common name
        # in common mode — strip "Q. " prefix to recover the epithet
        sp <- sub("^Q\\. ", "", txt)
        # In common mode txt is already the common name — look up the epithet
        if (!sp %in% all_species) {
          sp <- names(common_names)[match(txt, common_names)]
        }
        if (is.na(sp) || length(sp) == 0) return(txt)
        col <- unname(status_colours[fsi_reg_df$FSI_STATUS[fsi_reg_df$species == sp]])
        if (length(col) == 0 || is.na(col)) col <- "darkgrey"
        lbl <- species_label(sp, name_mode())
        if (name_mode() == "common") {
          paste0("<span style='color:", col, ";'>", lbl, "</span>")
        } else {
          paste0("<i style='color:", col, ";'>Q. ", sp, "</i>")
        }
      })
      
      pl <- layout(pl,
                   yaxis = list(ticktext = coloured_ticktext,
                                tickvals = existing_tickvals,
                                tickmode = "array"),
                   margin = list(l = 130, b = 60, r = 20),
                   legend = list(orientation = "v", x = 1.02, xanchor = "left",
                                 y = 0.5, yanchor = "middle"),
                   hoverlabel = list(bgcolor = "white", font = list(size = 13)))
      
      # Reorder pl$x$data so segments / CI bars come before points. CI bar
      # traces share the status names (Expand/Stable/Decline) with the points,
      # so points are identified by mode = "markers" without error_x. plotly
      # renders in list order so later = on top. Also sets legend order to
      # Expand -> Stable -> Decline, with the legend driven by points only.
      desired_order <- c("Expand", "Stable", "Decline")
      trace_names <- sapply(pl$x$data, function(tr) tr$name %||% "")
      is_point <- sapply(pl$x$data, function(tr) {
        identical(tr$mode, "markers") && is.null(tr$error_x)
      })
      point_idx <- which(trace_names %in% desired_order & is_point)
      seg_idx <- setdiff(seq_along(pl$x$data), point_idx)
      point_ordered <- point_idx[order(match(trace_names[point_idx], desired_order))]
      for (i in seg_idx) pl$x$data[[i]]$showlegend <- FALSE
      for (i in point_ordered) pl$x$data[[i]]$showlegend <- TRUE
      pl$x$data <- pl$x$data[c(seg_idx, point_ordered)]
      
      # Force marker opacity to 1 — plotly sometimes dims points on re-render
      for (i in seq_along(pl$x$data)) {
        if (!is.null(pl$x$data[[i]]$mode) && grepl("markers", pl$x$data[[i]]$mode)) {
          pl$x$data[[i]]$marker$opacity <- 1
        }
      }
      
      pl <- config(pl, displayModeBar = FALSE)
      pl
    })
    
    # Click info box ------------------------------------------------------
    # customdata = species is attached to each point in the ggplot aes() so
    # click$customdata returns the species epithet directly — no need to parse
    # the tooltip text or match by position.
    
    clicked_species <- reactiveVal(NULL)
    
    observeEvent(event_data("plotly_click", source = session$ns("fsi_reg_plot")), {
      click <- event_data("plotly_click", source = session$ns("fsi_reg_plot"))
      req(!is.null(click), !is.null(click$customdata))
      sp <- click$customdata
      # Toggle: clicking the same species again dismisses the box
      if (identical(clicked_species(), sp)) clicked_species(NULL) else clicked_species(sp)
    }, ignoreInit = TRUE)
    
    output$click_info <- renderUI({
      sp <- clicked_species()
      if (is.null(sp)) return(NULL)
      row <- plot_df() %>% filter(species == sp)
      if (nrow(row) == 0) return(NULL)
      
      status <- row$FSI_STATUS[1]
      col <- unname(status_colours[status])
      ci_str <- if (is.na(row$PERC_FSI_INT[1])) "N/A" else {
        paste0("[", round(row$PERC_FSI[1] - row$PERC_FSI_INT[1], 2), "%, ",
               round(row$PERC_FSI[1] + row$PERC_FSI_INT[1], 2), "%]")
      }
      
      div(style = paste0("margin-top:10px; padding:10px 16px; border-radius:6px;",
                         " border-left:4px solid ", col, ";",
                         " background:#f8f9fa; font-size:13px;"),
          tags$b(HTML(species_full_html(sp))), br(),
          tags$b("% FSI: "),
          span(style = paste0("color:", col, "; font-weight:600;"),
               paste0(round(row$PERC_FSI[1], 2), "%")), br(),
          tags$b("95% CI: "), span(style = "color:#555;", ci_str), br(),
          tags$b("Range-wide status: "), span(style = paste0("color:", col, ";"), status), br(),
          tags$b("Oak group: "), row$Subgenus[1], br(),
          tags$b("Habitat: "), row$habitat_class[1], br(),
          tags$b("No. plots: "), row$nPlots[1], br(), br(),
          actionLink(session$ns("dismiss_click"), "Dismiss",
                     style = "font-size:12px; color:#888;"))
    })
    
    observeEvent(input$dismiss_click, clicked_species(NULL))
    
    # Download ------------------------------------------------------------
    
    output$download_plot <- downloadHandler(
      filename = function() paste0("oak_fsi_overview_", format(Sys.Date(), "%Y%m%d"), ".png"),
      content = function(file) {
        caption <- paste0(
          "Range-wide % Forest Stability Index (FSI) per eastern US oak species. ",
          "Points are color-coded by range-wide status: blue indicates species with ",
          "significantly positive FSI (expanding), red indicates significantly negative FSI ",
          "(declining), and gray indicates stable species or those whose 95% confidence ",
          "interval crosses zero (NS, not significant). Pretorius et al. (in prep.)")
        tmp <- download_plot_png(build_plot(), caption,
                                 width = 10,
                                 height = max(4, nrow(plot_df()) * 0.28 + 1),
                                 wrap_width = 100)
        file.copy(tmp, file)
      }
    )
    
  })
}