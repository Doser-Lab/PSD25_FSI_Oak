# R/mod_ecoprov.R
# Panel 5: Per-species ecological province maps.
# Single species → interactive leaflet (zoom, pan, click for FSI details).
# Multiple species → static ggplot facet grid.
# Provinces are cropped to each species' ecosub extent (done at prep time).

# ── Shared colour scale ───────────────────────────────────────────────────────

prov_fill_scale <- function() {
  scale_fill_manual(
    values   = fsi_group_palette,
    breaks   = fsi_group_levels,
    labels   = c(">2", "2", "1.5", "1", "0.5", "0 (or NS)", "-0.5", "-1", "-1.5", "-2", "<-2"),
    na.value = "grey90",
    name     = "% FSI"
  )
}

make_prov_pal <- function() {
  leaflet::colorFactor(
    palette  = unname(fsi_group_palette[fsi_group_levels]),
    levels   = fsi_group_levels,
    na.color = "#D3D3D3"
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────

mod_ecoprov_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      # ── Left controls ──────────────────────────────────────────────────────
      column(
        width = 3,
        wellPanel(
          h4("Species"),
          checkboxInput(ns("show_all"), "Show all species", value = FALSE),
          selectizeInput(
            inputId  = ns("species_sel"),
            label    = NULL,
            choices  = setNames(all_species, paste0("Q. ", all_species)),
            selected = all_species[1],
            multiple = TRUE,
            options  = list(
              placeholder = "Add a species...",
              plugins     = list("remove_button"),
              maxOptions  = length(all_species)
            ),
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
          uiOutput(ns("layout_controls")),
          hr(),
          h4("Minimum plots"),
          sliderInput(
            inputId = ns("min_plots"),
            label   = "Only show provinces with \u2265 N FIA plots:",
            min = 0, max = 50, value = 30, step = 5,
            width = "100%"
          ),
          hr(),
          h4("Display"),
          p(class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
            tags$b("Single species:"), " interactive leaflet map.",
            br(),
            tags$b("Multiple species:"), " static facet grid.",
            br(), br(),
            "Facet label color = range-wide status:",
            br(), span(style = "color:#08519C;", "\u25a0 Expanding"),
            br(), span(style = "color:darkgrey;",  "\u25a0 Stable"),
            br(), span(style = "color:#A50F15;", "\u25a0 Declining"),
            br(), br(),
            icon("hand-pointer"), " Click a province for FSI details.",
            br(), br(),
            tags$i("Provinces cropped to each species' observed range.")
          ),
          hr(),
          radioButtons(
            inputId  = ns("colour_mode"),
            label    = "Color mode:",
            choices  = c("Significant regions only" = "sig",
                         "All FSI values"           = "all"),
            selected = "sig"
          ),
          p(class = "text-muted", style = "font-size:11px; margin-top:-6px;",
            icon("circle-info"),
            " 'Significant only': stable provinces shown as gray.",
            br(),
            " ", all_mode_status_note,
            " Provinces with no data are transparent."
          ),
          hr(),
          downloadButton(ns("download_map"), "Download figure",
                         class = "btn-sm btn-default",
                         style = "width:100%;")
        )
      ),
      
      # ── Right: map or facet grid ────────────────────────────────────────────
      column(
        width = 9,
        uiOutput(ns("map_mode_label")),
        uiOutput(ns("map_panel"))
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

mod_ecoprov_server <- function(id, selected_species, name_mode = reactive("scientific")) {
  moduleServer(id, function(input, output, session) {
    
    # ── Update selectize choices when name mode changes ───────────────────────
    observe({
      nm <- name_mode()
      ch <- if (nm == "common") {
        setNames(all_species, common_names[all_species])
      } else {
        setNames(all_species, paste0("Q. ", all_species))
      }
      cur_sel <- isolate(input$species_sel)
      updateSelectizeInput(session, "species_sel", choices = ch)
      updateSelectizeInput(session, "species_sel", selected = cur_sel)
    })
    
    
    # ── Show all ──────────────────────────────────────────────────────────────
    observeEvent(input$show_all, {
      if (input$show_all) {
        updateSelectizeInput(session, "species_sel", selected = all_species)
      } else {
        updateSelectizeInput(session, "species_sel", selected = character(0))
      }
    })
    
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
      intersect(sel, trait_filtered_species())
    })
    
    # ── Range-wide status lookup ──────────────────────────────────────────────
    reg_lookup <- fsi_reg_df %>%
      select(species, range_status = FSI_STATUS) %>%
      mutate(
        label_colour = case_when(
          range_status == "Decline" ~ "#A50F15",
          range_status == "Expand"  ~ "#08519C",
          TRUE                      ~ "#444444"
        )
      )
    
    # ── Mode ──────────────────────────────────────────────────────────────────
    output$map_mode_label <- renderUI({
      sp <- display_species()
      if (length(sp) == 0) {
        return(div(class = "alert alert-warning",
                   style = "padding:6px 12px; margin-bottom:8px;",
                   icon("triangle-exclamation"),
                   " Select at least one species (or adjust filters)."))
      }
      if (length(sp) == 1) {
        div(class = "alert alert-info",
            style = "padding:6px 12px; margin-bottom:8px;",
            icon("map"),
            " Interactive leaflet map.")
      } else {
        div(class = "alert alert-warning",
            style = "padding:6px 12px; margin-bottom:8px;",
            icon("grip"),
            " Static facet grid \u2014 select a single species for the interactive leaflet map.")
      }
    })
    
    output$layout_controls <- renderUI({
      if (length(display_species()) > 1) {
        tagList(
          h4("Layout"),
          sliderInput(session$ns("ncol_prov"), "Columns",
                      min = 1, max = 4, value = 2, step = 1)
        )
      }
    })
    
    output$map_panel <- renderUI({
      sp <- display_species()
      if (length(sp) == 0) return(NULL)
      if (length(sp) == 1) {
        tagList(
          leafletOutput(session$ns("leaflet_map"), height = "520px"),
          uiOutput(session$ns("click_info"))
        )
      } else {
        div(
          style = "overflow-y: auto; max-height: 78vh;",
          plotOutput(session$ns("prov_maps"),
                     height = paste0(map_height_px(), "px"))
        )
      }
    })
    
    # ── Filtered WGS84 data for leaflet ───────────────────────────────────────
    leaflet_df <- reactive({
      sp <- display_species()
      req(length(sp) == 1)
      
      eco_fsi_prov %>%
        filter(species == sp,
               nPlots >= input$min_plots) %>%
        left_join(reg_lookup, by = "species") %>%
        st_as_sf() %>%
        st_transform(crs = 4326) %>%
        mutate(
          FSI_group  = factor(FSI_group, levels = fsi_group_levels),
          fill_group = case_when(
            input$colour_mode == "all" ~ as.character(FSI_group),
            FSI_STATUS == "Stable"     ~ "0",
            FSI_STATUS == "Expand"     ~ as.character(FSI_group),
            FSI_STATUS == "Decline"    ~ as.character(FSI_group),
            TRUE                       ~ "0"
          ),
          fill_group = factor(fill_group, levels = fsi_group_levels),
          # Status text for hover/click boxes — always matches the map colour.
          # "Significant only": rFIA significance status.
          # "All FSI values": status implied by the % FSI colour bin (ignores
          # 95% CIs; pop-ups show a footnote saying so).
          status_label = case_when(
            is.na(FSI_STATUS) ~ "N/A",
            input$colour_mode == "all" ~
              coalesce(fsi_group_status(FSI_group), "N/A"),
            TRUE ~ FSI_STATUS
          )
        )
    })
    
    # ── Filtered 5070 data for static facets ──────────────────────────────────
    static_df <- reactive({
      sp <- display_species()
      req(length(sp) > 1)
      
      eco_fsi_prov %>%
        filter(species %in% sp,
               nPlots >= input$min_plots) %>%
        left_join(reg_lookup, by = "species") %>%
        mutate(
          FSI_group  = factor(FSI_group, levels = fsi_group_levels),
          fill_group = case_when(
            input$colour_mode == "all" ~ as.character(FSI_group),
            FSI_STATUS == "Stable"     ~ "0",
            FSI_STATUS == "Expand"     ~ as.character(FSI_group),
            FSI_STATUS == "Decline"    ~ as.character(FSI_group),
            TRUE                       ~ "0"
          ),
          fill_group    = factor(fill_group, levels = fsi_group_levels),
          species_label = {
            nm <- name_mode()
            lbl <- if (nm == "common") common_names[species] else paste0("<i>Q. ", species, "</i>")
            paste0("<span style='color:", label_colour, ";'>", lbl, "</span>")
          },
          species_label = factor(
            species_label,
            levels = {
              nm <- name_mode()
              fsi_reg_df %>%
                arrange(desc(PERC_FSI)) %>%
                filter(species %in% sp) %>%
                mutate(
                  lc = case_when(
                    FSI_STATUS == "Decline" ~ "#A50F15",
                    FSI_STATUS == "Expand"  ~ "#08519C",
                    TRUE ~ "#444444"),
                  lbl = if (nm == "common") {
                    paste0("<span style='color:", lc, ";'>",
                           common_names[species], "</span>")
                  } else {
                    paste0("<span style='color:", lc, ";'>",
                           "<i>Q. ", species, "</i></span>")
                  }) %>%
                pull(lbl)
            }
          )
        )
    })
    
    ncol_prov <- reactive({
      if (is.null(input$ncol_prov)) 2L else as.integer(input$ncol_prov)
    })
    
    map_height_px <- reactive({
      n  <- length(display_species())
      nr <- ceiling(n / ncol_prov())
      max(300, nr * 300)
    })
    
    # ── LEAFLET MAP ───────────────────────────────────────────────────────────
    output$leaflet_map <- renderLeaflet({
      df  <- leaflet_df()
      pal <- make_prov_pal()
      # "All FSI values" mode: hover status gets an info marker only; the
      # full footnote is in the click info box (more space there)
      all_mode <- identical(input$colour_mode, "all")
      sp  <- display_species()
      
      rng_status <- fsi_reg_df$FSI_STATUS[fsi_reg_df$species == sp]
      title_col  <- reg_lookup$label_colour[reg_lookup$species == sp]
      
      leaflet(df) %>%
        addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
        addPolygons(
          fillColor   = ~pal(as.character(fill_group)),
          fillOpacity = 0.8,
          color       = "white",
          weight      = 0.6,
          label = ~lapply(paste0(
            "<b>", ifelse(!is.na(ECOPROV_NAME), ECOPROV_NAME, ECOPROVCD),
            "</b> (", ECOPROVCD, ")<br>",
            "<b>% FSI:</b> ",
            ifelse(is.na(PERC_FSI), "N/A", round(PERC_FSI, 2)), "%<br>",
            # Status that matches the map colour (see status_label in
            # leaflet_df), not the raw sign of % FSI
            "<b>Province status:</b> ", status_label,
            if (all_mode) " ⓘ" else "", "<br>",
            "<b>Plots:</b> ", ifelse(is.na(nPlots), "N/A", nPlots)
          ), htmltools::HTML),
          labelOptions = labelOptions(
            style = list("font-size" = "13px", "padding" = "6px"),
            direction = "auto"
          ),
          highlight = highlightOptions(
            weight = 2, color = "#333333",
            fillOpacity = 0.95, bringToFront = TRUE
          ),
          layerId = ~ECOPROVCD
        ) %>%
        addLegend(
          pal      = pal,
          values   = factor(fsi_group_levels, levels = fsi_group_levels),
          title    = "FSI (%)",
          position = "bottomright",
          opacity  = 0.85,
          labFormat = labelFormat()
        ) %>%
        addControl(
          html = paste0(
            "<div style='background:white; padding:6px 10px; border-radius:4px;",
            " font-size:13px; color:", title_col, ";'>",
            # Map title box: single name per sidebar toggle (both names wrap
            # and overlap the range-wide line). Click info box shows both.
            "<b>", if (name_mode() == "common") htmltools::htmlEscape(common_names[sp])
                   else paste0("<i>Q.&nbsp;", sp, "</i>"), "</b>",
            "<br/><span style='font-size:11px;'>Range-wide: ", rng_status, "</span>",
            "</div>"
          ),
          position = "topright"
        )
    })
    
    # ── Click info panel ──────────────────────────────────────────────────────
    clicked_prov <- reactiveVal(NULL)
    
    observeEvent(input$leaflet_map_shape_click, {
      clicked_prov(input$leaflet_map_shape_click$id)
    })
    
    observeEvent(input$species_sel, { clicked_prov(NULL) })
    
    output$click_info <- renderUI({
      prov_id <- clicked_prov()
      if (is.null(prov_id)) {
        return(NULL)
      }
      
      df  <- leaflet_df()
      row <- df %>% filter(ECOPROVCD == prov_id) %>% st_drop_geometry()
      if (nrow(row) == 0) return(NULL)
      
      # Displayed status matches the map colour: rFIA significance status in
      # "Significant only" mode, % FSI bin direction in "All FSI values" mode
      all_mode   <- identical(input$colour_mode, "all")
      sub_status <- row$status_label[1]
      border_col <- unname(status_colours[sub_status])
      if (is.na(border_col) || is.null(border_col)) border_col <- "darkgrey"
      
      range_status <- row$range_status[1]
      range_col    <- unname(status_colours[range_status])
      if (is.na(range_col) || is.null(range_col)) range_col <- "darkgrey"
      
      # 95% CI from PERC_FSI_INT
      ci_str <- if (is.na(row$PERC_FSI_INT[1])) "N/A" else {
        lo <- round(row$PERC_FSI[1] - row$PERC_FSI_INT[1], 2)
        hi <- round(row$PERC_FSI[1] + row$PERC_FSI_INT[1], 2)
        paste0("[", lo, "%, ", hi, "%]")
      }
      
      sp       <- row$species[1]
      
      div(
        style = paste0(
          "margin-top:10px; padding:10px 14px; border-radius:6px;",
          " border-left:4px solid ", border_col, ";",
          " background:#f8f9fa; font-size:13px;"
        ),
        tags$b(if (!is.null(row$ECOPROV_NAME) && !is.na(row$ECOPROV_NAME[1]))
          row$ECOPROV_NAME[1] else row$ECOPROVCD[1]),
        tags$span(style = "color:#666; font-size:11px;",
                  paste0(" (", row$ECOPROVCD[1], ")")), br(),
        HTML(paste0("<b>Species:</b> <span style='color:", border_col, ";'>",
                    species_full_html(sp), "</span>")), br(),
        if (!is.null(row$DIVISION_N) && !is.na(row$DIVISION_N[1]))
          tagList(tags$b("Division: "), row$DIVISION_N[1], br()),
        if (!is.null(row$DOMAIN_NAM) && !is.na(row$DOMAIN_NAM[1]))
          tagList(tags$b("Domain: "), row$DOMAIN_NAM[1], br()),
        tags$b("% FSI: "),
        span(style = paste0("color:", border_col, "; font-weight:600;"),
             ifelse(is.na(row$PERC_FSI[1]), "N/A",
                    paste0(round(row$PERC_FSI[1], 2), "%"))),
        br(),
        tags$b("95% CI: "),
        span(style = "color:#555;", ci_str), br(),
        tags$b("Province status: "),
        span(style = paste0("color:", border_col, ";"), sub_status),
        if (all_mode) span(style = "color:#888; font-size:11px;",
                           title = all_mode_status_note, icon("circle-info")),
        br(),
        tags$b("Range-wide status: "),
        span(style = paste0("color:", range_col, ";"),
             ifelse(is.na(range_status), "N/A", range_status)), br(),
        tags$b("No. plots: "),
        ifelse(is.na(row$nPlots[1]), "N/A", row$nPlots[1]),
        if (all_mode) tagList(
          br(),
          tags$small(style = "color:#888;", icon("circle-info"), " ",
                     all_mode_status_note)
        )
      )
    })
    
    # ── Build static facet map (any number of species) ────────────────────────
    build_static_map <- reactive({
      sp   <- display_species()
      validate(need(length(sp) > 0, "No species to plot."))
      ncol <- if (length(sp) == 1) 1L else ncol_prov()
      
      df <- if (length(sp) == 1) {
        eco_fsi_prov %>%
          filter(species %in% sp,
                 nPlots >= input$min_plots) %>%
          left_join(reg_lookup, by = "species") %>%
          mutate(
            FSI_group  = factor(FSI_group, levels = fsi_group_levels),
            fill_group = case_when(
              input$colour_mode == "all" ~ as.character(FSI_group),
              FSI_STATUS == "Stable"     ~ "0",
              FSI_STATUS == "Expand"     ~ as.character(FSI_group),
              FSI_STATUS == "Decline"    ~ as.character(FSI_group),
              TRUE                       ~ "0"
            ),
            fill_group    = factor(fill_group, levels = fsi_group_levels),
            species_label = paste0(
              "<span style='color:", label_colour, ";'>",
              if (name_mode() == "common")
                common_names[species]
              else
                paste0("<i>Q. ", species, "</i>"),
              "</span>"
            )
          )
      } else {
        static_df()
      }
      
      east <- st_geometry(east_us)
      
      ggplot() +
        geom_sf(data = df,  aes(fill = fill_group), colour = NA) +
        geom_sf(data = east, fill = NA, colour = "grey70", linewidth = 0.15) +
        facet_wrap(~ species_label, ncol = ncol) +
        scale_fill_manual(
          values   = fsi_group_palette,
          breaks   = fsi_group_levels,
          # "NS" only applies in significance mode; in "All FSI values" mode the
          # gray bin just means % FSI near zero
          labels   = c(">2","2","1.5","1","0.5",
                       if (isTRUE(input$colour_mode == "all")) "0" else "0 (NS)",
                       "-0.5","-1","-1.5","-2","<-2"),
          na.value = if (isTRUE(input$colour_mode == "all")) "transparent" else "grey90",
          name     = "% FSI"
        ) +
        ggspatial::annotation_scale(
          location = "br", width_hint = 0.2,
          text_cex = 0.7, line_width = 0.5
        ) +
        theme_bw() +
        theme(
          strip.text       = ggtext::element_markdown(halign = 0.5, size = 11),
          strip.background = element_rect(fill = "grey96", colour = "grey85"),
          panel.grid       = element_blank(),
          axis.text        = element_blank(),
          axis.ticks       = element_blank(),
          legend.position  = "right",
          legend.text      = element_text(size = 10),
          legend.title     = element_text(size = 11)
        )
    })
    
    output$prov_maps <- renderPlot({
      build_static_map()
    })
    
    output$download_map <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_ecoprov_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        sp    <- display_species()
        ncol  <- if (length(sp) == 1) 1L else ncol_prov()
        nrows <- ceiling(length(sp) / ncol)
        # Colour description depends on the map colour mode
        colour_txt <- if (identical(input$colour_mode, "all")) {
          paste0("Color shows the % FSI estimate (rounded to the nearest 0.5%; does not ",
                 "account for 95% CIs): blue = positive, red = negative, gray = near zero. ")
        } else {
          paste0("Blue = expanding, red = declining, gray = stable ",
                 "(no significant change). ")
        }
        caption <- paste0(
          "% Forest Stability Index (FSI) by ecological province for each oak species. ",
          colour_txt,
          "Panel title color shows range-wide status. ",
          "Provinces are cropped to each species' observed range; only provinces with \u2265 ",
          input$min_plots, " FIA plots are shown. ",
          "Pretorius et al. (in review)"
        )
        tmp <- download_plot_png(
          build_static_map(),
          caption,
          width  = min(4 + ncol * 3.5, 20),
          height = max(5, nrows * 3.5 + 1.5)
        )
        file.copy(tmp, file)
      }
    )
  
  })
}