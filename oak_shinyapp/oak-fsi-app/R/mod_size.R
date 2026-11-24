# R/mod_size.R
# Panel 2: FSI × tree size — facetted scatter.
# Uses renderPlot + plotOutput (not ggplotly) for reliable uniform facet
# sizing and x-axis labels on every panel. Click info via nearPoints().

# ── UI ────────────────────────────────────────────────────────────────────────

mod_size_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tabsetPanel(
      id = ns("size_tabs"),
      
      # ── Tab 1: Faceted scatter (existing) ────────────────────────────────────
      tabPanel(
        title = "FSI by size percentile",
        br(),
        fluidRow(
          column(
            width = 3,
            wellPanel(
              h4("Species"),
              checkboxInput(ns("show_all"), "Show all species", value = TRUE),
              selectizeInput(
                inputId  = ns("species_sel"),
                label    = NULL,
                choices  = setNames(all_species, paste0("Q. ", all_species)),
                selected = all_species,
                multiple = TRUE,
                options  = list(placeholder = "Add a species...",
                                plugins     = list("remove_button"),
                                maxOptions  = length(all_species)),
                width = "100%"
              ),
              hr(),
              h4("Oak group"),
              checkboxGroupInput(ns("subgenus_filter"), NULL,
                                 choices  = subgenus_choices,
                                 selected = subgenus_choices),
              hr(),
              h4("Habitat class"),
              checkboxGroupInput(ns("habitat_filter"), NULL,
                                 choices  = habitat_choices,
                                 selected = habitat_choices),
              hr(),
              h4("Size-class status"),
              checkboxGroupInput(ns("status_filter"), NULL,
                                 choices  = c("Expand", "Stable", "Decline"),
                                 selected = c("Expand", "Stable", "Decline")),
              hr(),
              h4("Layout"),
              sliderInput(ns("ncol"), "Columns",
                          min = 1, max = 6, value = 4, step = 1),
              hr(),
              h4("Display"),
              checkboxInput(ns("show_ci"),
                            "Show 95% confidence intervals", value = FALSE),
              p(class = "text-muted", style = "font-size:11px; margin-top:-6px;",
                icon("circle-info"),
                " Status is determined from the absolute FSI confidence interval.",
                " % FSI CIs may therefore cross zero for Expand/Decline points."
              ),
              br(),
              p(class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
                "Facet label color = range-wide status:",
                br(), span(style = "color:#08519C;",  "\u25a0 Expanding"),
                br(), span(style = "color:darkgrey;",   "\u25a0 Stable"),
                br(), span(style = "color:#A50F15;",  "\u25a0 Declining"),
                br(), br(),
                "Points color-coded by size-class FSI status.",
                br(), br(),
                icon("hand-pointer"), " Click a point to see details."
              ),
              hr(),
              downloadButton(ns("download_plot"), "Download figure",
                             class = "btn-sm btn-default",
                             style = "width:100%;")
            )
          ),
          column(
            width = 9,
            div(
              style = "overflow-y: auto; max-height: 82vh;",
              uiOutput(ns("plot_ui"))
            ),
            uiOutput(ns("click_info"))
          )
        )
      ),
      
      # ── Tab 2: Compare species at a given size class ──────────────────────────
      tabPanel(
        title = "Compare species by size class",
        br(),
        fluidRow(
          column(
            width = 3,
            wellPanel(
              h4("Size class"),
              p(class = "text-muted", style = "font-size:12px;",
                "Select one or more size classes to compare % FSI across species.",
                " Each selected size class becomes its own panel."
              ),
              checkboxGroupInput(
                inputId  = ns("spsc_sel"),
                label    = "Size percentile (SPSC):",
                choices  = setNames(
                  as.character(seq(0.05, 0.95, by = 0.10)),
                  as.character(seq(0.05, 0.95, by = 0.10))
                ),
                selected = c("0.85", "0.95"),
                inline   = TRUE
              ),
              hr(),
              h4("Species"),
              checkboxInput(ns("show_all2"), "Show all species", value = TRUE),
              selectizeInput(
                inputId  = ns("species_sel2"),
                label    = NULL,
                choices  = setNames(all_species, paste0("Q. ", all_species)),
                selected = all_species,
                multiple = TRUE,
                options  = list(placeholder = "Add a species...",
                                plugins     = list("remove_button"),
                                maxOptions  = length(all_species)),
                width = "100%"
              ),
              hr(),
              h4("Oak group"),
              checkboxGroupInput(ns("subgenus_filter2"), NULL,
                                 choices  = subgenus_choices,
                                 selected = subgenus_choices),
              hr(),
              h4("Habitat class"),
              checkboxGroupInput(ns("habitat_filter2"), NULL,
                                 choices  = habitat_choices,
                                 selected = habitat_choices),
              hr(),
              h4("Display"),
              checkboxInput(ns("show_ci2"),
                            "Show 95% confidence intervals", value = FALSE),
              p(class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
                "Points color-coded by size-class FSI status.",
                br(), br(),
                "Species name color = range-wide status (across all size classes):",
                br(), span(style = "color:#08519C;", "\u25a0 Expanding"),
                br(), span(style = "color:darkgrey;",  "\u25a0 Stable"),
                br(), span(style = "color:#A50F15;", "\u25a0 Declining")
              ),
              hr(),
              downloadButton(ns("download_comp"), "Download figure",
                             class = "btn-sm btn-default",
                             style = "width:100%;")
            )
          ),
          column(
            width = 9,
            uiOutput(ns("comp_label")),
            div(
              style = "overflow-y: auto; max-height: 80vh;",
              uiOutput(ns("comp_plot_ui"))
            )
          )
        )
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

mod_size_server <- function(id, selected_species, status_filter, name_mode = reactive("scientific")) {
  moduleServer(id, function(input, output, session) {
    
    # ── Update selectize choices when name mode changes ───────────────────────
    observe({
      nm <- name_mode()
      ch <- if (nm == "common") {
        setNames(all_species, common_names[all_species])
      } else {
        setNames(all_species, paste0("Q. ", all_species))
      }
      cur_sel  <- isolate(input$species_sel)
      cur_sel2 <- isolate(input$species_sel2)
      updateSelectizeInput(session, "species_sel",  choices = ch)
      updateSelectizeInput(session, "species_sel",  selected = cur_sel)
      updateSelectizeInput(session, "species_sel2", choices = ch)
      updateSelectizeInput(session, "species_sel2", selected = cur_sel2)
    })
    
    
    `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b
    
    # ── Show all checkbox ─────────────────────────────────────────────────────
    observeEvent(input$show_all, {
      if (input$show_all) {
        updateSelectizeInput(session, "species_sel", selected = all_species)
      } else {
        updateSelectizeInput(session, "species_sel", selected = character(0))
      }
    }, ignoreInit = TRUE)
    
    # ── Trait filter ──────────────────────────────────────────────────────────
    trait_filtered_species <- reactive({
      trait_lookup %>%
        filter(Subgenus      %in% input$subgenus_filter,
               habitat_broad %in% input$habitat_filter) %>%
        pull(species)
    })
    
    display_species <- reactive({
      sel <- input$species_sel
      if (is.null(sel) || length(sel) == 0) return(character(0))
      valid <- intersect(unique(fsi_size_df$species), trait_filtered_species())
      intersect(sel, valid)
    })
    
    # ── Range-wide status lookup ──────────────────────────────────────────────
    reg_lookup <- fsi_reg_df %>%
      select(species, range_status = FSI_STATUS) %>%
      mutate(label_colour = case_when(
        range_status == "Decline" ~ "#A50F15",
        range_status == "Expand"  ~ "#08519C",
        TRUE                      ~ "#444444"
      ))
    
    # ── Plot data ─────────────────────────────────────────────────────────────
    plot_df <- reactive({
      sp <- display_species()
      validate(need(length(sp) > 0, "No species match the current filters."))
      
      fsi_size_df %>%
        filter(species %in% sp) %>%
        left_join(reg_lookup,   by = "species") %>%
        left_join(trait_lookup, by = "species") %>%
        mutate(
          species_f   = factor(species,
                               levels = intersect(species_order, sp)),
          keep_status = FSI_STATUS %in% intersect(input$status_filter,
                                                  status_filter()),
          # Kept points fully opaque so CI bars drawn behind don't show through
          point_alpha = if_else(keep_status, 1, 0.08)
        )
    })
    
    # ── Compute plot height ───────────────────────────────────────────────────
    plot_height_px <- reactive({
      n_sp  <- length(display_species())
      ncol  <- max(1L, as.integer(input$ncol))
      nrows <- ceiling(n_sp / ncol)
      # 220px per row; 120px for legend + axis title at bottom
      max(300, nrows * 220 + 120)
    })
    
    # ── Build ggplot (shared between render and download) ─────────────────────
    build_plot <- reactive({
      df   <- plot_df()
      ncol <- max(1L, as.integer(input$ncol))
      
      # Named vector labeller: species level → coloured markdown string.
      # as_labeller() with a named vector looks up each factor level by name —
      # this is reliable where a function approach breaks on reordered factors.
      sp_levels <- levels(df$species_f)
      lc <- reg_lookup$label_colour[match(sp_levels, reg_lookup$species)]
      lc[is.na(lc)] <- "#444444"
      label_vec <- setNames(
        paste0("<span style='color:", lc, ";'>",
               if (name_mode() == "common")
                 common_names[sp_levels]
               else
                 paste0("*Q. ", sp_levels, "*"),
               "</span>"),
        sp_levels
      )
      
      # CI bars are built here and added BEFORE geom_point so the points are
      # drawn on top (ggplot draws layers in the order they are added).
      ci_layer <- if (isTRUE(input$show_ci) && "PERC_FSI_INT" %in% names(df)) {
        geom_errorbar(
          data = df %>% filter(!is.na(PERC_FSI_INT)),
          # Coloured by status (same palette as points); alpha follows the
          # point so bars for status-filtered (dimmed) points fade too
          aes(x      = SPSC,
              ymin   = PERC_FSI - PERC_FSI_INT,
              ymax   = PERC_FSI + PERC_FSI_INT,
              colour = FSI_STATUS,
              alpha  = I(0.6 * point_alpha)),
          inherit.aes = FALSE, show.legend = FALSE,
          width = 0.025, linewidth = 0.7
        )
      }

      p <- ggplot(df, aes(x = SPSC, y = PERC_FSI, color = FSI_STATUS)) +
        geom_hline(yintercept = 0, linetype = "dashed",
                   color = "grey60", linewidth = 0.7) +
        ci_layer +
        geom_point(aes(alpha = I(point_alpha)), size = 2.5) +
        facet_wrap(
          ~ species_f, ncol = ncol, scales = "fixed",
          axes     = "all",   # draw x-axis labels on every row, not just bottom
          labeller = as_labeller(label_vec)
        ) +
        scale_color_manual(values = status_colours,
                           breaks = c("Expand", "Stable", "Decline"),
                           name   = "Size-class status") +
        scale_x_continuous(breaks = seq(0.05, 0.95, by = 0.2),
                           labels = c("0.05", "0.25", "0.45", "0.65", "0.85"),
                           limits = c(0.02, 0.98),
                           expand = c(0, 0)) +
        labs(x = "Tree size (percentile)",
             y = "% Forest Stability Index") +
        theme_oak() +
        theme(
          strip.text       = ggtext::element_markdown(halign = 0.5, size = 10),
          strip.background = element_rect(fill = "grey96", colour = "grey85"),
          panel.spacing.y  = unit(1.4, "lines"),
          panel.spacing.x  = unit(0.8, "lines"),
          legend.position  = "bottom",
          # x-axis labels on every panel — renderPlot respects this natively
          axis.text.x      = element_text(size = 9),
          axis.ticks.x     = element_line()
        )
      p
    })
    
    # ── Dynamic plotOutput inside renderUI ────────────────────────────────────
    output$plot_ui <- renderUI({
      h <- plot_height_px()
      plotOutput(
        session$ns("size_plot"),
        height = paste0(h, "px"),
        width  = "100%",
        click  = session$ns("plot_click")
      )
    })
    
    output$size_plot <- renderPlot({
      build_plot()
    },
    width  = "auto",
    height = function() { plot_height_px() },
    res    = 96)
    
    # ── Click info box via nearPoints() ───────────────────────────────────────
    clicked_row <- reactiveVal(NULL)
    
    observeEvent(input$plot_click, {
      df  <- plot_df()
      pts <- nearPoints(df, input$plot_click,
                        xvar = "SPSC", yvar = "PERC_FSI",
                        threshold = 10, maxpoints = 1)
      if (nrow(pts) > 0) {
        clicked_row(pts[1, , drop = FALSE])
      } else {
        clicked_row(NULL)
      }
    })
    
    output$click_info <- renderUI({
      row <- clicked_row()
      if (is.null(row)) {
        return(NULL)
      }
      
      sc_col <- unname(status_colours[row$FSI_STATUS[1]])
      if (is.na(sc_col) || is.null(sc_col)) sc_col <- "darkgrey"
      rw_col <- unname(status_colours[row$range_status[1]])
      if (is.na(rw_col) || is.null(rw_col)) rw_col <- "darkgrey"
      
      ci_str <- if (is.na(row$PERC_FSI_INT[1])) "N/A" else
        paste0("[", round(row$PERC_FSI[1] - row$PERC_FSI_INT[1], 2),
               "%, ", round(row$PERC_FSI[1] + row$PERC_FSI_INT[1], 2), "%]")
      
      div(
        style = paste0(
          "margin-top:8px; padding:10px 14px; border-radius:6px;",
          " border-left:4px solid ", sc_col, ";",
          " background:#f8f9fa; font-size:13px;"
        ),
        # Always "Common name (Q. epithet)" regardless of the sidebar name mode
        tags$b(HTML(species_full_html(row$species[1]))), br(),
        tags$b("Size percentile: "), round(row$SPSC[1], 2), br(),
        tags$b("% FSI: "),
        span(style = paste0("color:", sc_col, "; font-weight:600;"),
             paste0(round(row$PERC_FSI[1], 2), "%")), br(),
        tags$b("95% CI (% scale): "),
        span(style = "color:#555;", ci_str), br(),
        tags$b("Size-class status: "),
        span(style = paste0("color:", sc_col, ";"),
             row$FSI_STATUS[1]), br(),
        tags$b("Range-wide status: "),
        span(style = paste0("color:", rw_col, ";"),
             row$range_status[1]), br(),
        tags$b("Oak group: "), row$Subgenus[1], br(),
        tags$b("Habitat: "), row$habitat_class[1], br(),
        tags$b("No. plots: "), row$nPlots[1], br(), br(),
        tags$small(style = "color:#888;",
                   icon("circle-info"),
                   " Status assigned by rFIA on the absolute FSI scale; ",
                   "% CI may cross zero for Expand/Decline points."),
        br(),
        actionLink(session$ns("dismiss"), "Dismiss",
                   style = "font-size:12px; color:#888;")
      )
    })
    
    observeEvent(input$dismiss, { clicked_row(NULL) })
    
    # ── Download ──────────────────────────────────────────────────────────────
    output$download_plot <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_size_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        df    <- plot_df()
        ncol  <- max(1L, as.integer(input$ncol))
        nrows <- ceiling(length(unique(df$species_f)) / ncol)
        caption <- paste0(
          "Percent Forest Stability Index (% FSI) by tree size percentile for eastern US oak ",
          "species. Each panel shows a single species ordered by range-wide % FSI. Points ",
          "are color-coded by size-class FSI status. Facet label color indicates ",
          "range-wide status: blue = significantly expanding, red = significantly declining, ",
          "gray = stable or NS (not significant; 95% CI crosses zero). ",
          "Pretorius et al. (in prep.)"
        )
        fig_width <- min(3 + ncol * 2.8, 18)
        tmp <- download_plot_png(
          build_plot() +
            theme(strip.text = ggtext::element_markdown(halign = 0.5, size = 9)),
          caption,
          width  = fig_width,
          height = nrows * 2.8 + 2
        )
        file.copy(tmp, file)
      }
    )
    
    # ── TAB 2: Compare species at a given size class ──────────────────────────
    
    # Show all checkbox for tab 2
    observeEvent(input$show_all2, {
      if (input$show_all2) {
        updateSelectizeInput(session, "species_sel2", selected = all_species)
      } else {
        updateSelectizeInput(session, "species_sel2", selected = character(0))
      }
    }, ignoreInit = TRUE)
    
    # Trait filter for tab 2
    trait_filtered2 <- reactive({
      trait_lookup %>%
        filter(Subgenus      %in% input$subgenus_filter2,
               habitat_broad %in% input$habitat_filter2) %>%
        pull(species)
    })
    
    display_species2 <- reactive({
      sel <- input$species_sel2
      if (is.null(sel) || length(sel) == 0) return(character(0))
      valid <- intersect(unique(fsi_size_df$species), trait_filtered2())
      intersect(sel, valid)
    })
    
    # Filter data to selected SPSC values — keep individual size classes
    comp_df <- reactive({
      sp        <- display_species2()
      sel       <- input$spsc_sel
      spsc_vals <- as.numeric(sel)
      validate(need(length(sp) > 0, "No species match the current filters."))
      # Empty selection handled by comp_label alert — return empty df silently
      if (length(sel) == 0) return(NULL)
      
      fsi_size_df %>%
        filter(species %in% sp,
               round(SPSC, 2) %in% round(spsc_vals, 2)) %>%
        left_join(reg_lookup, by = "species") %>%
        mutate(
          species_f  = factor(species, levels = intersect(species_order, sp)),
          spsc_label = paste0("SPSC = ", round(SPSC, 2)),
          spsc_f     = factor(round(SPSC, 2),
                              levels = sort(unique(round(SPSC, 2)))),
          tooltip    = paste0(
            "<b>", species_full_html(species), "</b><br>",
            "Size percentile: ", round(SPSC, 2), "<br>",
            "% FSI: ", round(PERC_FSI, 2), "%<br>",
            "95% CI: \u00b1", round(PERC_FSI_INT, 2), "%<br>",
            "Size-class status: ", FSI_STATUS, "<br>",
            "Range-wide status: ", range_status
          )
        )
    })
    
    output$comp_label <- renderUI({
      sel <- input$spsc_sel
      if (is.null(sel) || length(sel) == 0) {
        return(div(class = "alert alert-warning",
                   style = "padding:6px 12px; margin-bottom:8px;",
                   icon("triangle-exclamation"),
                   " Select at least one size class (or adjust filters)."))
      }
      n <- length(sel)
      div(class = "alert alert-info",
          style = "padding:6px 12px; margin-bottom:8px;",
          icon("circle-info"),
          sprintf(" Showing %d size class(es): SPSC = %s.",
                  n, paste(sort(as.numeric(sel)), collapse = ", ")),
          " Each panel is one size class; species ordered by range-wide % FSI.")
    })
    
    # Height: more space per panel so species names don't squish
    comp_height_px <- reactive({
      df <- comp_df()
      if (is.null(df)) return(300)
      n_spsc    <- length(unique(df$SPSC))
      n_species <- length(unique(df$species))
      # ~22px per species + 80px overhead per panel
      max(300, n_spsc * (n_species * 22 + 80))
    })
    
    output$comp_plot_ui <- renderUI({
      if (is.null(comp_df())) return(NULL)
      h <- comp_height_px()
      plotOutput(session$ns("comp_plot"),
                 height = paste0(h, "px"),
                 width  = "100%")
    })
    
    output$comp_plot <- renderPlot({
      df <- comp_df()
      req(!is.null(df))
      
      # Build coloured y-axis labels (matching overview style)
      sp_levels <- levels(df$species_f)
      sp_cols   <- sapply(rev(sp_levels), function(sp) {
        col <- df$label_colour[df$species == sp][1]
        if (is.na(col) || length(col) == 0) "darkgrey" else col
      })
      
      p <- df %>%
        ggplot(aes(x = PERC_FSI, y = species_f, color = FSI_STATUS)) +
        geom_vline(xintercept = 0, linetype = "dashed",
                   color = "grey60", linewidth = 0.8)
      
      if (!isTRUE(input$show_ci2)) {
        p <- p +
          geom_segment(aes(y = species_f, yend = species_f,
                           x = 0, xend = PERC_FSI),
                       color = "lightgrey", linewidth = 0.6)
      }
      
      # CI bars added BEFORE geom_point so points are drawn on top
      if (isTRUE(input$show_ci2)) {
        p <- p +
          geom_errorbarh(
            data = df %>% filter(!is.na(PERC_FSI_INT)),
            aes(y      = species_f,
                xmin   = PERC_FSI - PERC_FSI_INT,
                xmax   = PERC_FSI + PERC_FSI_INT,
                colour = FSI_STATUS),
            inherit.aes = FALSE, show.legend = FALSE,
            height = 0.3, alpha = 0.6, linewidth = 0.7
          )
      }

      p <- p +
        geom_point(size = 3) +
        facet_wrap(~ spsc_label, ncol = 1, scales = "fixed") +
        scale_color_manual(values = status_colours,
                           breaks = c("Expand", "Stable", "Decline"),
                           name   = "Size-class status") +
        scale_y_discrete(labels = function(x) species_label(x, name_mode())) +
        labs(x = "% Forest Stability Index", y = NULL) +
        theme_oak() +
        theme(
          axis.text.y      = element_text(face = "italic", size = 10,
                                          colour = sp_cols),
          strip.text       = element_text(size = 11, face = "bold",
                                          family = "Georgia"),
          strip.background = element_rect(fill = "grey96", colour = "grey85"),
          legend.position  = "right",
          panel.spacing.y  = unit(1.2, "lines")
        )
      p
    },
    height = function() { comp_height_px() },
    res    = 96)
    
    # Download for comparison tab
    output$download_comp <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_sizecomp_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        df   <- comp_df()
        sel  <- input$spsc_sel
        spsc_str <- paste(sort(as.numeric(sel)), collapse = ", ")
        n_sp <- length(unique(df$SPSC))
        
        caption <- paste0(
          "Percent Forest Stability Index (% FSI) per species at tree size percentile(s) ",
          spsc_str, " for eastern US oak species. Each panel shows one size class; ",
          "points are color-coded by size-class FSI status: blue indicates expanding, ",
          "red indicates declining, and gray indicates stable (FSI not significantly ",
          "different from zero, or FSI = 0). Species ordered by range-wide % FSI. ",
          "Pretorius et al. (in prep.)"
        )
        
        # Mirror the interactive CI toggle in the downloaded figure: CI bars
        # replace the lollipop segments and are drawn BEFORE the points
        bg_layer <- if (isTRUE(input$show_ci2)) {
          geom_errorbarh(data = df %>% filter(!is.na(PERC_FSI_INT)),
                         aes(y = species_f,
                             xmin = PERC_FSI - PERC_FSI_INT,
                             xmax = PERC_FSI + PERC_FSI_INT,
                             colour = FSI_STATUS),
                         inherit.aes = FALSE, show.legend = FALSE,
                         height = 0.3, alpha = 0.6, linewidth = 0.7)
        } else {
          geom_segment(aes(y = species_f, yend = species_f,
                           x = 0, xend = PERC_FSI),
                       color = "lightgrey", linewidth = 0.6)
        }

        p <- df %>%
          ggplot(aes(x = PERC_FSI, y = species_f, color = FSI_STATUS)) +
          geom_vline(xintercept = 0, linetype = "dashed",
                     color = "grey60", linewidth = 0.8) +
          bg_layer +
          geom_point(size = 3) +
          facet_wrap(~ spsc_label, ncol = 1, scales = "fixed") +
          scale_color_manual(values = status_colours,
                             breaks = c("Expand", "Stable", "Decline"),
                             name = "Size-class status") +
          scale_y_discrete(labels = function(x) species_label(x, name_mode())) +
          labs(x = "% Forest Stability Index", y = NULL) +
          theme_oak() +
          theme(axis.text.y = element_text(face = "italic", size = 9),
                strip.text = element_text(size = 10, face = "bold",
                                          family = "Georgia"),
                strip.background = element_rect(fill = "grey96", colour = "grey85"),
                legend.position = "right")

        tmp <- download_plot_png(p, caption,
                                 width  = 10,
                                 height = max(4, n_sp * 3.5 + 1))
        file.copy(tmp, file)
      }
    )
    
  })
}