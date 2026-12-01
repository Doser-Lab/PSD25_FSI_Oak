# R/mod_ecosub.R
# Panel 3: Per-species subsection maps
#   - Single species  → interactive leaflet map (zoom, pan, click for FSI info)
#   - Multi species   → static ggplot facet grid (auto-switches)
# Panel 4: Richness maps — expanding vs declining species counts, side by side

# ── Shared helpers ────────────────────────────────────────────────────────────

fsi_fill_scale <- function() {
  scale_fill_manual(
    values   = fsi_group_palette,
    breaks   = fsi_group_levels,
    labels   = c(">2", "2", "1.5", "1", "0.5", "0 (NS)", "-0.5", "-1", "-1.5", "-2", "<-2"),
    na.value = "grey90",
    name     = "% FSI"
  )
}

prov_fill_scale <- function() {
  scale_fill_manual(
    values   = fsi_group_palette,
    breaks   = fsi_group_levels,
    labels   = c(">2", "2", "1.5", "1", "0.5", "0 (NS)", "-0.5", "-1", "-1.5", "-2", "<-2"),
    na.value = "grey90",
    name     = "% FSI"
  )
}

# Leaflet colour function: maps FSI_group labels to hex colours
make_leaflet_pal <- function() {
  leaflet::colorFactor(
    palette = unname(fsi_group_palette[fsi_group_levels]),
    levels  = fsi_group_levels,
    na.color = "#D3D3D3"
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────

mod_ecosub_ui <- function(id) {
  ns <- NS(id)
  
  tabsetPanel(
    id = ns("ecosub_tabs"),
    
    # ── Tab 1: Per-species maps ───────────────────────────────────────────────
    tabPanel(
      title = "Species maps",
      br(),
      fluidRow(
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
            h4("Minimum plots"),
            sliderInput(
              inputId = ns("min_plots"),
              label   = "Only show subsections with \u2265 N FIA plots:",
              min     = 0, max = 50, value = 10, step = 5,
              width   = "100%"
            ),
            hr(),
            uiOutput(ns("layout_controls")),
            hr(),
            h4("Display"),
            radioButtons(
              inputId  = ns("colour_mode"),
              label    = "Color mode:",
              choices  = c("Significant regions only" = "sig",
                           "All FSI values"           = "all"),
              selected = "sig"
            ),
            p(class = "text-muted", style = "font-size:11px; margin-top:-6px;",
              icon("circle-info"),
              " 'Significant only': stable subsections shown as gray.",
              br(),
              " ", all_mode_status_note,
              " Subsections with no data are transparent."
            ),
            br(),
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
              icon("hand-pointer"), " Click a subsection for FSI details."
            ),
            hr(),
            downloadButton(ns("download_map"), "Download figure",
                           class = "btn-sm btn-default",
                           style = "width:100%;")
          )
        ),
        column(
          width = 9,
          uiOutput(ns("map_mode_label")),
          uiOutput(ns("map_panel"))
        )
      )
    ),
    
    # ── Tab 2: Richness maps ──────────────────────────────────────────────────
    tabPanel(
      title = "Richness maps",
      br(),
      fluidRow(
        column(
          width = 3,
          wellPanel(
            h4("About"),
            p(style = "font-size:12px;",
              "Each subsection is filled by the number of oak species with a",
              " significant positive FSI (expanding, left) or significant",
              " negative FSI (declining, right)."
            ),
            hr(),
            h4("Filter by species count"),
            p(class = "text-muted", style = "font-size:12px;",
              "Show only subsections with exactly N species.",
              " Leave all unchecked to show all subsections."
            ),
            uiOutput(ns("expand_count_filter")),
            uiOutput(ns("decline_count_filter")),
            hr(),
            h4("Display"),
            p(class = "text-muted", style = "font-size:12px;",
              span(style = "color:#08519C;", "\u25a0"), " More expanding species",
              br(),
              span(style = "color:#A50F15;", "\u25a0"), " More declining species",
              br(),
              span(style = "color:#d4d4d4;", "\u25a0"),
              " Oak present but all stable (0 expanding/declining)",
              br(), br(),
              "Only subsections with recorded oak species are shown."
            ),
            hr(),
            h4("Download"),
            p(class = "text-muted", style = "font-size:12px;",
              "Select which maps to include in the downloaded figure.",
              " Both are always shown in the interactive app above."
            ),
            checkboxGroupInput(
              ns("richness_show"),
              label    = NULL,
              choices  = c("Expanding species" = "expand",
                           "Declining species"  = "decline"),
              selected = c("expand", "decline")
            ),
            downloadButton(ns("download_richness"), "Download figure",
                           class = "btn-sm btn-default",
                           style = "width:100%;")
          )
        ),
        column(
          width = 9,
          fluidRow(
            column(width = 6,
                   div(style = "font-weight:600; margin-bottom:4px; color:#08519C;",
                       "(a) Significant positive FSI \u2014 expanding species"),
                   leafletOutput(ns("map_expand"),  height = "420px")),
            column(width = 6,
                   div(style = "font-weight:600; margin-bottom:4px; color:#A50F15;",
                       "(b) Significant negative FSI \u2014 declining species"),
                   leafletOutput(ns("map_decline"), height = "420px"))
          ),
          uiOutput(ns("richness_click_info"))
        )
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

mod_ecosub_server <- function(id, selected_species, name_mode = reactive("scientific")) {
  moduleServer(id, function(input, output, session) {
    
    # ── Update selectize choices when name mode changes ───────────────────────
    observe({
      nm <- name_mode()
      ch <- if (nm == "common") {
        setNames(all_species, common_names[all_species])
      } else {
        setNames(all_species, paste0("Q. ", all_species))
      }
      # Update choices and selected separately — passing both together in one
      # updateSelectizeInput call can cause selectize to drop all but the last
      # selected item when the choices list is replaced
      cur_sel <- isolate(input$species_sel)
      updateSelectizeInput(session, "species_sel", choices = ch)
      updateSelectizeInput(session, "species_sel", selected = cur_sel)
    })
    
    
    # ── "Show all" checkbox ───────────────────────────────────────────────────
    observeEvent(input$show_all, {
      if (input$show_all) {
        updateSelectizeInput(session, "species_sel", selected = all_species)
      } else {
        updateSelectizeInput(session, "species_sel", selected = character(0))
      }
    })
    
    # ── Trait filter: species passing subgenus + habitat ──────────────────────
    trait_filtered_species <- reactive({
      trait_lookup %>%
        filter(Subgenus      %in% input$subgenus_filter,
               habitat_broad %in% input$habitat_filter) %>%
        pull(species)
    })
    
    # Intersection of selectize selection and trait filter
    display_species <- reactive({
      sel <- input$species_sel
      if (is.null(sel) || length(sel) == 0) return(character(0))
      intersect(sel, trait_filtered_species())
    })
    
    # ── Single unified output: server decides leaflet vs static ──────────────
    # Avoids conditionalPanel which is unreliable inside modules
    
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
            " Static facet grid \u2014 select a single species for the interactive map.")
      }
    })
    
    output$map_panel <- renderUI({
      sp <- input$species_sel
      if (length(sp) == 0) return(NULL)
      
      if (length(sp) == 1) {
        tagList(
          leafletOutput(session$ns("leaflet_map"), height = "520px"),
          uiOutput(session$ns("click_info"))
        )
      } else {
        div(
          style = "overflow-y: auto; max-height: 78vh;",
          plotOutput(session$ns("species_maps"),
                     width  = "100%",
                     height = paste0(map_height_px(), "px"))
        )
      }
    })
    
    output$layout_controls <- renderUI({
      if (length(display_species()) > 1) {
        tagList(
          h4("Layout"),
          sliderInput(session$ns("ncol_sub"), "Columns",
                      min = 1, max = 4, value = 2, step = 1)
        )
      }
    })
    
    # ── Data prep helpers ─────────────────────────────────────────────────────
    
    reg_lookup <- fsi_reg_df %>%
      select(species, range_status = FSI_STATUS) %>%
      mutate(
        label_colour = case_when(
          range_status == "Decline" ~ "#A50F15",
          range_status == "Expand"  ~ "#08519C",
          TRUE                      ~ "#444444"
        )
      )
    
    # Filtered WGS84 data for leaflet (single species only)
    # Note: do NOT filter !is.na(FSI_group) here — NAs handled by fill_group:
    #   "sig" mode  → NA subsections get "0" (grey, plotted)
    #   "all" mode  → NA subsections get NA fill (transparent, not plotted)
    leaflet_df <- reactive({
      sp <- display_species()
      req(length(sp) == 1)
      
      eco_fsi_sub_wgs84 %>%
        filter(species == sp,
               nPlots >= input$min_plots) %>%
        left_join(reg_lookup, by = "species") %>%
        st_as_sf() %>%
        mutate(
          # Factor FSI_group first so as.character() in case_when is consistent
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

    # Filtered 5070 data for static facet maps (multi species)
    static_df <- reactive({
      sp <- display_species()
      req(length(sp) > 1)
      
      eco_fsi_sub %>%
        filter(species %in% sp,
               nPlots >= input$min_plots) %>%
        left_join(reg_lookup, by = "species") %>%
        mutate(
          # Ordered facet label coloured by range-wide status
          species_label = {
            nm <- name_mode()
            lbl <- if (nm == "common") {
              common_names[species]
            } else {
              paste0("<i>Q. ", species, "</i>")
            }
            paste0("<span style='color:", label_colour, ";'>", lbl, "</span>")
          },
          species_label = factor(
            species_label,
            # Factor levels must be built using the same name_mode format
            # as species_label above — mismatch causes all rows to get NA
            # level and only one panel to render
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
          ),
          FSI_group = factor(FSI_group, levels = fsi_group_levels),
          fill_group = case_when(
            input$colour_mode == "all" ~ as.character(FSI_group),
            FSI_STATUS == "Stable"  ~ "0",
            FSI_STATUS == "Expand"  ~ as.character(FSI_group),
            FSI_STATUS == "Decline" ~ as.character(FSI_group),
            TRUE                    ~ "0"
          ),
          fill_group = factor(fill_group, levels = fsi_group_levels)
        )
    })
    
    # ── LEAFLET MAP (single species) ──────────────────────────────────────────
    
    output$leaflet_map <- renderLeaflet({
      df  <- leaflet_df()
      pal <- make_leaflet_pal()
      # "All FSI values" mode: hover status gets an info marker only; the
      # full footnote is in the click info box (more space there)
      all_mode <- identical(input$colour_mode, "all")
      sp  <- input$species_sel
      
      # Range-wide status for the title badge
      rng_status <- fsi_reg_df$FSI_STATUS[fsi_reg_df$species == sp]
      title_col  <- reg_lookup$label_colour[reg_lookup$species == sp]
      
      leaflet(df) %>%
        addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
        addPolygons(
          fillColor   = ~pal(as.character(fill_group)),
          fillOpacity = 0.8,
          color       = "white",
          weight      = 0.4,
          opacity     = 0.6,
          # Hover tooltip — FSI_STATUS here is the per-subsection status
          label = ~lapply(paste0(
            "<b>", ECOSUB_NAME, "</b> (", ECOSUBCD, ")<br>",
            "<b>% FSI:</b> ",
            ifelse(is.na(PERC_FSI), "N/A", round(PERC_FSI, 2)), "%<br>",
            "<b>Subsection status:</b> ", status_label,
            if (all_mode) " ⓘ" else "", "<br>",
            "<b>Plots:</b> ",
            ifelse(is.na(nPlots), "N/A", nPlots)
          ), htmltools::HTML),
          labelOptions = labelOptions(
            style     = list("font-size" = "13px", "padding" = "6px"),
            direction = "auto"
          ),
          highlight = highlightOptions(
            weight       = 2,
            color        = "#333333",
            fillOpacity  = 0.95,
            bringToFront = TRUE
          ),
          layerId = ~ECOSUBCD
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
    clicked_sub <- reactiveVal(NULL)
    
    observeEvent(input$leaflet_map_shape_click, {
      clicked_sub(input$leaflet_map_shape_click$id)
    })
    
    output$click_info <- renderUI({
      sub_id <- clicked_sub()
      if (is.null(sub_id)) {
        return(NULL)
      }
      
      df  <- leaflet_df()
      row <- df %>% filter(ECOSUBCD == sub_id) %>% st_drop_geometry()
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
      
      sp       <- row$species[1]

      div(
        style = paste0(
          "margin-top:10px; padding:10px 14px; border-radius:6px;",
          " border-left:4px solid ", border_col, ";",
          " background:#f8f9fa; font-size:13px;"
        ),
        tags$b(row$ECOSUB_NAME[1]),
        tags$span(style = "color:#666; font-size:11px;",
                  paste0(" (", row$ECOSUBCD[1], ")")),
        br(),
        HTML(paste0("<b>Species:</b> <span style='color:", border_col, ";'>",
                    species_full_html(sp), "</span>")),
        br(),
        tags$b("% FSI: "),
        span(style = paste0("color:", border_col, "; font-weight:600;"),
             ifelse(is.na(row$PERC_FSI[1]), "N/A",
                    paste0(round(row$PERC_FSI[1], 2), "%"))),
        br(),
        tags$b("95% CI: "),
        span(style = "color:#555;",
             ifelse(is.na(row$FSI_CI[1]), "N/A", row$FSI_CI[1])),
        br(),
        tags$b("Subsection status: "),
        span(style = paste0("color:", border_col, ";"), sub_status),
        if (all_mode) span(style = "color:#888; font-size:11px;",
                           title = all_mode_status_note, icon("circle-info")),
        br(),
        tags$b("Range-wide status: "),
        span(style = paste0("color:", range_col, ";"),
             ifelse(is.na(range_status), "N/A", range_status)),
        br(),
        tags$b("No. plots: "),
        ifelse(is.na(row$nPlots[1]), "N/A", row$nPlots[1]),
        if (all_mode) tagList(
          br(),
          tags$small(style = "color:#888;", icon("circle-info"), " ",
                     all_mode_status_note)
        )
      )
    })

    # Clear click when species selection changes
    observeEvent(input$species_sel, { clicked_sub(NULL) })
    
    # ── STATIC FACET MAP (multi species) ─────────────────────────────────────
    
    ncol_sub <- reactive({
      if (is.null(input$ncol_sub)) 2L else as.integer(input$ncol_sub)
    })
    
    map_height_px <- reactive({
      n  <- length(display_species())
      nr <- ceiling(n / ncol_sub())
      max(300, nr * 280)
    })
    
    # ── Build static facet map (any number of species) ────────────────────────
    # Used by both renderPlot (multi-species) and download (all modes)
    build_static_map <- reactive({
      sp   <- display_species()
      validate(need(length(sp) > 0, "No species to plot."))
      ncol <- if (length(sp) == 1) 1L else ncol_sub()
      
      # For single species, build the df directly (bypasses req(length > 1))
      df <- if (length(sp) == 1) {
        eco_fsi_sub %>%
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
    
    output$species_maps <- renderPlot({
      build_static_map()
    })
    
    # ── Download: always saves as static PNG regardless of current mode ────────
    output$download_map <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_ecosub_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        sp    <- display_species()
        ncol  <- if (length(sp) == 1) 1L else ncol_sub()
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
          "% Forest Stability Index (FSI) by ecological subsection for each oak species. ",
          colour_txt,
          "Panel title color shows range-wide status. ",
          "Only subsections with \u2265 ", input$min_plots, " FIA plots are shown. ",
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
    
    # ── RICHNESS MAPS (tab 2) — interactive leaflet ───────────────────────────
    
    count_wgs84 <- reactive({
      eco_fsi_sub_count %>% st_transform(crs = 4326)
    })
    
    make_species_html <- function(spp_string, status_col) {
      if (is.na(spp_string) || spp_string == "") return("<i>None</i>")
      spp <- strsplit(spp_string, ", ")[[1]]
      paste0(
        "<i style='color:", status_col, ";'>Q. ",
        paste(spp, collapse = paste0("</i><br><i style='color:", status_col, ";'>Q. ")),
        "</i>"
      )
    }
    
    # Shared max for matched legend breaks
    richness_max <- reactive({
      df <- eco_fsi_sub_count %>% st_drop_geometry()
      max(c(df$Expand, df$Decline), na.rm = TRUE)
    })
    
    # Palette factory: light colour→saturated for 1+, starting from a
    # visible light shade (not white) so 1-species subsections are clear
    make_richness_pal <- function(high_col, max_val) {
      breaks <- 1:max_val
      # Start from a light but visible shade (~20% saturation)
      light  <- colorRampPalette(c("white", high_col))(10)[3]
      cols   <- colorRampPalette(c(light, high_col))(max_val)
      leaflet::colorFactor(palette = cols, levels = breaks, na.color = "transparent")
    }
    
    # ── Count filter UI (checkboxes for exact N, empty = show all) ───────────
    output$expand_count_filter <- renderUI({
      max_val <- richness_max()
      tagList(
        p(class = "text-muted", style = "font-size:11px; margin-bottom:4px;",
          tags$span(style = "color:#08519C; font-weight:600;",
                    "Expanding species \u2014 show subsections with:"),
          br(), "Leave all unchecked to show all."
        ),
        checkboxGroupInput(
          session$ns("expand_count"),
          label    = NULL,
          choices  = setNames(as.character(1:max_val),
                              paste0(1:max_val, " species")),
          selected = character(0),
          inline   = FALSE
        )
      )
    })
    
    output$decline_count_filter <- renderUI({
      max_val <- richness_max()
      tagList(
        p(class = "text-muted", style = "font-size:11px; margin-bottom:4px;",
          tags$span(style = "color:#A50F15; font-weight:600;",
                    "Declining species \u2014 show subsections with:"),
          br(), "Leave all unchecked to show all."
        ),
        checkboxGroupInput(
          session$ns("decline_count"),
          label    = NULL,
          choices  = setNames(as.character(1:max_val),
                              paste0(1:max_val, " species")),
          selected = character(0),
          inline   = FALSE
        )
      )
    })
    
    # ── Expanding species map ─────────────────────────────────────────────────
    output$map_expand <- renderLeaflet({
      df      <- count_wgs84()
      max_val <- richness_max()
      pal     <- make_richness_pal("#08519C", max_val)
      
      # Checkbox filter: empty = show all non-zero, else show exact selected counts
      sel <- input$expand_count
      df_nz <- if (length(sel) > 0) {
        df %>% filter(Expand %in% as.integer(sel))
      } else {
        df %>% filter(Expand > 0)
      }
      df_zero <- df %>% filter(!(ECOSUBCD %in% df_nz$ECOSUBCD))
      
      leaflet(df) %>%
        addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
        # Zero/unselected: non-interactive grey
        addPolygons(
          data = df_zero,
          fillColor = "#d4d4d4", fillOpacity = 0.4,
          color = "white", weight = 0.4,
          options = pathOptions(interactive = FALSE)
        ) %>%
        # Filtered non-zero: coloured with highlight and click capture
        addPolygons(
          data        = df_nz,
          layerId     = ~ECOSUBCD,
          fillColor   = ~pal(Expand),
          fillOpacity = 0.8,
          color       = "white",
          weight      = 0.4,
          label = ~lapply(paste0(
            "<b>", ECOSUB_NAME, "</b><br>",
            "Expanding: <b>", Expand, "</b> species"
          ), htmltools::HTML),
          labelOptions = labelOptions(
            style = list("font-size" = "12px", "padding" = "4px"),
            direction = "auto"
          ),
          highlight = highlightOptions(
            weight = 2, color = "#333", fillOpacity = 0.95, bringToFront = TRUE
          )
        ) %>%
        addLegend(pal = pal, values = 1:max_val,
                  title = "No. expanding<br>species",
                  position = "bottomright", opacity = 0.85)
    })
    
    # ── Declining species map ─────────────────────────────────────────────────
    output$map_decline <- renderLeaflet({
      df      <- count_wgs84()
      max_val <- richness_max()
      pal     <- make_richness_pal("#A50F15", max_val)
      
      # Checkbox filter: empty = show all non-zero, else show exact selected counts
      sel <- input$decline_count
      df_nz <- if (length(sel) > 0) {
        df %>% filter(Decline %in% as.integer(sel))
      } else {
        df %>% filter(Decline > 0)
      }
      df_zero <- df %>% filter(!(ECOSUBCD %in% df_nz$ECOSUBCD))
      
      leaflet(df) %>%
        addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
        # Zero/unselected: non-interactive grey
        addPolygons(
          data = df_zero,
          fillColor = "#d4d4d4", fillOpacity = 0.4,
          color = "white", weight = 0.4,
          options = pathOptions(interactive = FALSE)
        ) %>%
        # Filtered non-zero: coloured with highlight and click capture
        addPolygons(
          data        = df_nz,
          layerId     = ~ECOSUBCD,
          fillColor   = ~pal(Decline),
          fillOpacity = 0.8,
          color       = "white",
          weight      = 0.4,
          label = ~lapply(paste0(
            "<b>", ECOSUB_NAME, "</b><br>",
            "Declining: <b>", Decline, "</b> species"
          ), htmltools::HTML),
          labelOptions = labelOptions(
            style = list("font-size" = "12px", "padding" = "4px"),
            direction = "auto"
          ),
          highlight = highlightOptions(
            weight = 2, color = "#333", fillOpacity = 0.95, bringToFront = TRUE
          )
        ) %>%
        addLegend(pal = pal, values = 1:max_val,
                  title = "No. declining<br>species",
                  position = "bottomright", opacity = 0.85)
    })
    
    # ── Richness map click info ───────────────────────────────────────────────
    richness_clicked <- reactiveVal(NULL)
    
    observeEvent(input$map_expand_shape_click, {
      richness_clicked(list(
        id     = input$map_expand_shape_click$id,
        source = "expand"
      ))
    })
    
    observeEvent(input$map_decline_shape_click, {
      richness_clicked(list(
        id     = input$map_decline_shape_click$id,
        source = "decline"
      ))
    })
    
    # Helper: format species list — always "Common name (Q. epithet)"
    format_spp_list <- function(spp_string, status_col) {
      if (is.na(spp_string) || spp_string == "") return(tags$i("None"))
      spp <- strsplit(spp_string, ", ")[[1]]
      tagList(lapply(species_full_html(spp), function(l) {
        tags$div(style = paste0("color:", status_col, ";"), HTML(l))
      }))
    }
    
    output$richness_click_info <- renderUI({
      click <- richness_clicked()
      if (is.null(click)) return(NULL)
      
      df  <- eco_fsi_sub_count %>% st_drop_geometry()
      row <- df %>% filter(ECOSUBCD == click$id)
      if (nrow(row) == 0) return(NULL)
      
      is_expand <- click$source == "expand"
      n_spp     <- if (is_expand) row$Expand[1] else row$Decline[1]
      spp_str   <- if (is_expand) row$expand_spp[1] else row$decline_spp[1]
      status_col <- if (is_expand) "#08519C" else "#A50F15"
      status_lbl <- if (is_expand) "expanding" else "declining"
      
      div(
        style = paste0(
          "margin-top:12px; padding:10px 14px; border-radius:6px;",
          " border-left:4px solid ", status_col, ";",
          " background:#f8f9fa; font-size:13px;"
        ),
        tags$b(row$ECOSUB_NAME[1]),
        tags$span(style = "color:#666; font-size:11px;",
                  paste0(" (", row$ECOSUBCD[1], ")")),
        br(),
        tags$b(paste0(n_spp, " ", status_lbl, " species:")),
        br(),
        format_spp_list(spp_str, status_col),
        br(),
        if (!is_expand && row$Expand[1] > 0) {
          tagList(
            tags$b(paste0(row$Expand[1], " expanding species:")), br(),
            format_spp_list(row$expand_spp[1], "#08519C"), br()
          )
        },
        if (is_expand && row$Decline[1] > 0) {
          tagList(
            tags$b(paste0(row$Decline[1], " declining species:")), br(),
            format_spp_list(row$decline_spp[1], "#A50F15"), br()
          )
        },
        actionLink(session$ns("dismiss_richness"), "Dismiss",
                   style = "font-size:12px; color:#888;")
      )
    })
    
    observeEvent(input$dismiss_richness, { richness_clicked(NULL) })
    
    # ── Download richness maps as static PNG ──────────────────────────────────
    output$download_richness <- downloadHandler(
      filename = function() {
        paste0("oak_fsi_richness_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        east      <- st_geometry(east_us)
        df_all    <- eco_fsi_sub_count
        show      <- input$richness_show
        exp_sel   <- input$expand_count
        dec_sel   <- input$decline_count
        
        # Apply same count filters as interactive maps
        df_expand <- if (length(exp_sel) > 0) {
          df_all %>% filter(Expand %in% as.integer(exp_sel))
        } else {
          df_all %>% filter(Expand > 0)
        }
        df_decline <- if (length(dec_sel) > 0) {
          df_all %>% filter(Decline %in% as.integer(dec_sel))
        } else {
          df_all %>% filter(Decline > 0)
        }
        
        # Use actual max per map so legend only shows values present
        expand_max  <- max(df_all$Expand,  na.rm = TRUE)
        decline_max <- max(df_all$Decline, na.rm = TRUE)
        
        make_cols <- function(high_col, max_val) {
          cols     <- colorRampPalette(c("white", high_col))(max_val + 1)
          cols[1]  <- NA  # 0 → transparent
          light    <- colorRampPalette(c("white", high_col))(10)[3]
          cols[-1] <- colorRampPalette(c(light, high_col))(max_val)
          cols
        }
        
        expand_cols  <- make_cols("#08519C", expand_max)
        decline_cols <- make_cols("#A50F15", decline_max)
        
        # Grey background for unselected/zero subsections
        df_expand_bg  <- df_all %>%
          filter(!(ECOSUBCD %in% df_expand$ECOSUBCD))
        df_decline_bg <- df_all %>%
          filter(!(ECOSUBCD %in% df_decline$ECOSUBCD))
        
        make_map <- function(df_show, df_bg, cols, max_val,
                             title_str, title_col, name_str, panel_lbl) {
          ggplot() +
            geom_sf(data = df_bg,   fill = "#e8e8e8", colour = "grey60",
                    linewidth = 0.15) +
            geom_sf(data = df_show,
                    aes(fill = factor(
                      if (name_str == "No. expanding\nspecies") Expand else Decline,
                      levels = 0:max_val)),
                    colour = "grey60", linewidth = 0.15) +
            geom_sf(data = east, fill = NA, colour = "grey30", linewidth = 0.3) +
            scale_fill_manual(
              values   = setNames(cols, 0:max_val),
              na.value = "grey90",
              name     = name_str,
              drop     = TRUE
            ) +
            ggspatial::annotation_scale(
              location = "br", width_hint = 0.2,
              text_cex = 0.7, line_width = 0.5) +
            labs(title = paste0(panel_lbl, " ", title_str)) +
            theme_bw() +
            theme(plot.title  = element_text(size = 12, face = "bold",
                                             colour = title_col),
                  axis.text   = element_blank(), axis.ticks = element_blank(),
                  panel.grid  = element_blank(),
                  legend.position = "inside",
                  legend.position.inside = c(0.88, 0.25),
                  legend.background = element_blank())
        }
        
        show_expand  <- "expand"  %in% show
        show_decline <- "decline" %in% show
        
        plots <- list()
        labels <- c()
        
        if (show_expand) {
          plots[["expand"]] <- make_map(
            df_show   = df_expand,
            df_bg     = df_expand_bg,
            cols      = expand_cols,
            max_val   = expand_max,
            title_str = "Significant positive FSI",
            title_col = "#08519C",
            name_str  = "No. expanding\nspecies",
            panel_lbl = if (show_expand && show_decline) "(a)" else ""
          )
          labels <- c(labels, "expanding")
        }
        
        if (show_decline) {
          plots[["decline"]] <- make_map(
            df_show   = df_decline,
            df_bg     = df_decline_bg,
            cols      = decline_cols,
            max_val   = decline_max,
            title_str = "Significant negative FSI",
            title_col = "#A50F15",
            name_str  = "No. declining\nspecies",
            panel_lbl = if (show_expand && show_decline) "(b)" else ""
          )
          labels <- c(labels, "declining")
        }
        
        if (length(plots) == 0) {
          plots[["blank"]] <- ggplot() + theme_void() +
            labs(title = "No maps selected") +
            theme(plot.title = element_text(hjust = 0.5))
        }
        
        combined <- patchwork::wrap_plots(plots, ncol = length(plots))
        
        map_desc <- if (show_expand && show_decline) {
          "(a) significantly expanding and (b) significantly declining"
        } else if (show_expand) {
          "significantly expanding"
        } else {
          "significantly declining"
        }
        # Gray = zero species in that category, or hidden by the count filter
        filtered <- length(exp_sel) > 0 || length(dec_sel) > 0

        caption <- paste0(
          "Number of oak species ", map_desc, " in each ecological subsection. ",
          "Gray = no species in that category",
          if (filtered) " or not among the selected counts" else "", ". ",
          "Pretorius et al. (in review)"
        )
        
        fig_w    <- if (length(plots) == 2) 16 else 9
        wrap_w   <- as.integer(fig_w * 13)
        
        tmp <- tempfile(fileext = ".png")
        ggplot2::ggsave(
          tmp,
          combined +
            patchwork::plot_annotation(
              caption = stringr::str_wrap(caption, wrap_w),
              theme   = theme(
                plot.caption = element_text(size = 11, family = "Georgia",
                                            colour = "grey30", hjust = 0,
                                            margin = margin(t = 10))
              )
            ),
          width = fig_w, height = 7, units = "in", dpi = 300, bg = "white"
        )
        file.copy(tmp, file)
      }
    )
    
  })
}