# mod_home.R
# Landing page module — four tabs:
#   1. Overview: title, authors, abstract
#   2. How to use: guide to each panel
#   3. Terminology: key terms
#   4. References


# Helpers -----------------------------------------------------------------

# Consistent card style for terminology entries
term_card <- function(term, definition) {
  div(style = paste0("margin-bottom:12px; padding:10px 14px;",
                     " background:#f8f9fa; border-radius:6px;",
                     " border-left:3px solid #3c8dbc;"),
      tags$b(term), br(),
      # definition may contain tagList() with tags$i() — use div not span
      # so block-level HTML renders correctly inside the card
      div(style = "font-size:13px; color:#444;", definition))
}

# Section heading style
section_head <- function(text) {
  h4(style = paste0("margin-top:20px; margin-bottom:10px;",
                    " padding-bottom:4px;",
                    " border-bottom:1px solid #ddd;",
                    " color:#333;"),
     text)
}

# How-to panel description card — tip_list assigned first to avoid linter
# warnings about if expressions inside function calls
panel_card <- function(icon_name, title, description, tips = NULL) {
  tip_list <- if (!is.null(tips)) {
    tags$ul(style = "margin-top:6px; margin-bottom:0; font-size:12px; color:#555;",
            lapply(tips, tags$li))
  }
  div(style = paste0("margin-bottom:14px; padding:12px 16px;",
                     " background:#f8f9fa; border-radius:6px;",
                     " border-left:3px solid #3c8dbc;"),
      tags$b(icon(icon_name), " ", title), br(),
      span(style = "font-size:13px; color:#444;", description),
      tip_list)
}

# Reference entry with optional hyperlink — same pattern to avoid linter
ref_entry <- function(citation, url = NULL, url_label = NULL) {
  lbl <- if (!is.null(url_label)) url_label else url
  link <- if (!is.null(url)) {
    tags$a(href = url, target = "_blank",
           style = "font-size:12px; color:#3c8dbc;", lbl)
  }
  div(style = "margin-bottom:12px; font-size:13px;",
      p(style = "margin-bottom:2px;", citation),
      link)
}

# ORCID icon link — 10px icon sits inside tags$sup() alongside affiliation
# number so it renders at superscript height inline with the author name.
# Uses the official ORCID iD logo from orcid.org CDN.
orcid_link <- function(orcid_id) {
  tags$a(href = paste0("https://orcid.org/", orcid_id),
         target = "_blank",
         title = paste0("ORCID: ", orcid_id),
         tags$img(src = "https://orcid.org/sites/default/files/images/orcid_16x16.png",
                  style = "width:10px; height:10px; vertical-align:baseline;"))
}


# UI ----------------------------------------------------------------------

mod_home_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    id = ns("home_tabs"),
    
    # Tab 1: Overview -----------------------------------------------------
    tabPanel(
      title = tagList(icon("house"), " Overview"),
      br(),
      fluidRow(
        column(width = 8,
               h2(style = "margin-top:0; color:#222;",
                  "Multi-scale demographic analysis reveals divergent trajectories for oak species across the eastern United States"),
               #div(style = "margin-top:6px; margin-bottom:20px;",
               #    span(style = "font-size:16px; font-weight:600;",
               #         "Forest Ecology and Management"),
               #    span(style = "font-size:14px; color:#777;", " (in prep.)"),
               #    br(),
               #    span(style = "font-size:14px; color:#888; font-style:italic;",
               #         "Special Issue: From Observation to Insight: Strengthening the Foundation of Forest Inventory Science")
               #),
               div(style = "margin-bottom:20px;",
                   p(style = "font-size:13px; margin-bottom:4px;",
                     tags$b("Michelle Pretorius"),
                     tags$sup(tagList("1 ", orcid_link("0000-0003-1058-2844"))),
                     "\u2003",
                     tags$b("Maya Shaver"), tags$sup("1"),
                     "\u2003",
                     tags$b("Lance A. Vickers"),
                     tags$sup(tagList("2 ", orcid_link("0009-0006-9025-0434"))),
                     "\u2003",
                     tags$b("Jeffrey W. Doser"),
                     tags$sup(tagList("1 ", orcid_link("0000-0002-8950-9895")))),
                   p(style = "font-size:12px; color:#666; margin-bottom:2px;",
                     tags$sup("1"), " Department of Forestry and Environmental Resources, ",
                     "North Carolina State University, Raleigh, NC, USA"),
                   p(style = "font-size:12px; color:#666; margin-bottom:0;",
                     tags$sup("2"), " Department of Forestry and Natural Resources, ",
                     "University of Kentucky, Lexington, KY, USA")
               ),
               section_head("Abstract"),
               p(style = "font-size:14px; line-height:1.75; color:#333;",
                 "Oaks (", tags$i("Quercus"), " spp.) are fundamental species in eastern United States ",
                 "forests, yet concerns persist about regeneration failure and long-term canopy ",
                 "replacement. We used a quarter century (~1999\u20132025) of U.S. Forest Service Forest ",
                 "Inventory and Analysis (FIA) data from >50,000 plots across 37 states to quantify ",
                 "spatially explicit oak population dynamics for 26 species. We estimated population ",
                 "change using the Forest Stability Index (FSI), a standardized demographic metric ",
                 "describing average annual change in relative live tree density while accounting for ",
                 "stand development, and summarized FSI across multiple ecological strata and ",
                 "species-specific size classes. Population dynamics were highly heterogeneous across ",
                 "species. Eight species exhibited significant region-wide expansion (including several ",
                 "bottomland and generalist taxa), seven species exhibited significant decline (all ",
                 "xeric, upland-associated species), and eleven species showed no detectable ",
                 "region-wide change. Size-class analyses revealed widespread shifts in diameter ",
                 "structure, including evidence of recruitment bottlenecks for several common upland ",
                 "species where declines were concentrated in small-to-mid size-classes while the ",
                 "largest size classes were stable or increasing. Spatial stratification highlighted ",
                 "localized hot spots of expansion and decline, indicating that broad regional trends ",
                 "mask substantial within-range variation. Together, these results suggest that ",
                 "contemporary oak change across the eastern U.S. is driven more by habitat ",
                 "associations and context-dependent constraints on recruitment than by subgenus-wide ",
                 "responses. Our species and scale-specific FSI estimates provide a data-driven basis ",
                 "for prioritizing management interventions, identifying areas of greatest concern, ",
                 "and tailoring restoration strategies to local ecological settings."),
               hr(),
               p(style = "font-size:13px; color:#555;",
                 tags$i(class = "fab fa-github"),
                 " All code associated with this manuscript will be available at: ",
                 tags$a(href = "https://github.com/",
                        target = "_blank",
                        style = "color:#3c8dbc;",
                        "github.com/"))
        ),
        column(width = 4,
               div(style = paste0("background:#f0f4f8; border-radius:8px;",
                                  " padding:16px 18px; margin-top:10px;"),
                   h4(style = "margin-top:0; color:#333;", "Quick start"),
                   tags$ul(style = "font-size:13px; color:#444; padding-left:18px; line-height:1.8;",
                           tags$li("Use the ", tags$b("sidebar"), " to navigate between panels."),
                           tags$li("Toggle species names between ",
                                   tags$b("scientific"), " and ", tags$b("common"),
                                   " using the name mode selector in the sidebar."),
                           tags$li("Each panel has its own ", tags$b("filters"), ", ",
                                   tags$b("display options"), ", and a ",
                                   tags$b("download button"), " for publication-ready figures."),
                           tags$li("Click on points or map regions for detailed information."),
                           tags$li("See the ", tags$b("How to use"), " tab for a full guide.")),
                   hr(),
                   p(style = "font-size:12px; color:#666; margin-bottom:0;",
                     icon("circle-info"), " FIA data accessed via the ",
                     tags$a(href = "https://doserlab.com/files/rfia/",
                            target = "_blank", "rFIA R package"),
                     " (v1.2.0). Ecological regions from USGS ECOMAP.")
               )
        )
      )
    ),
    
    # Tab 2: How to use ---------------------------------------------------
    tabPanel(
      title = tagList(icon("circle-question"), " How to use"),
      br(),
      fluidRow(
        column(width = 10,
               p(style = "font-size:14px; color:#444; line-height:1.7;",
                 "This app has five panels, accessible from the sidebar. Each panel has a ",
                 tags$b("Filters"), " section, a ", tags$b("Display"),
                 " section, and a ", tags$b("Download"), " button at the bottom of the ",
                 "sidebar. The species name mode (Scientific / Common) is set globally in ",
                 "the sidebar and applies to all panels simultaneously."),
               section_head("Panels"),
               panel_card(
                 "chart-bar", "Species overview",
                 paste0("Range-wide % FSI for all 26 species, ",
                        "ordered from most expanding (top) to most declining (bottom). ",
                        "Species names are color-coded by range-wide FSI status."),
                 tips = list(
                   "Filter by FSI status, oak group, or habitat class using the sidebar.",
                   "Toggle 95% confidence intervals on/off.",
                   "Click any point to see detailed FSI information for that species.",
                   "Click the same point again to dismiss the info box."
                 )),
               panel_card(
                 "circle-dot", "FSI \u00d7 tree size",
                 paste0("Two tabs: (1) a faceted scatter plot showing % FSI across tree size ",
                        "percentiles for selected species; (2) size-class comparison ",
                        "showing % FSI for selected species for one or more selected size classes."),
                 tips = list(
                   "Select one or more species, or tick 'Show all species'.",
                   "Toggle 95% CIs and download the figure.",
                   "Tab 2: select size percentiles to compare (0.05 = smallest trees, 0.95 = largest)."
                 )),
               panel_card(
                 "map", "Subsection maps",
                 paste0("Two tabs: (1) per-species % FSI maps at the ecological subsection scale. ",
                        "Select a single species to view an interactive leaflet map or multiple ",
                        "species to show a static facet grid matching manuscript Figure 3; ",
                        "(2) richness maps showing the number of significantly expanding or ",
                        "declining species per ecological subsection."),
                 tips = list(
                   "Single-species interactive leaflet: click any subsection for FSI details.",
                   paste0("Color mode: 'Significant regions only' shows stable subsections as gray; ",
                          "'All FSI values' colors every subsection by its % FSI bin ",
                          "(matches manuscript Figure 3)."),
                   "Minimum plots filter (default 10) hides subsections with sparse FIA coverage.",
                   "Richness tab: click a subsection to see which species are expanding or declining there.",
                   "Use the species count filter to highlight subsections with exactly N expanding/declining species.",
                   "Download: choose to include the expanding map, declining map, or both."
                 )),
               panel_card(
                 "map", "Province maps",
                 paste0("Per-species % FSI at the coarser ecological province scale. ",
                        "Select a single species to view an interactive leaflet map or multiple ",
                        "species to show a static facet grid. Province polygons are cropped to each species' ",
                        "observed range to avoid extrapolating beyond sampled areas."),
                 tips = list(
                   "Click a province in the leaflet map for domain, division, and FSI details.",
                   "Color mode toggle works identically to subsection maps.",
                   "Minimum plots filter (default 30) hides provinces with sparse FIA coverage."
                 )),
               panel_card(
                 "table", "Trait table",
                 paste0("Sortable, searchable table of all 26 species with range-wide % FSI, ",
                        "FSI status, functional traits (oak group, habitat class, fire/shade/drought ",
                        "tolerance), and number of FIA plots."),
                 tips = list(
                   "Click any column header to sort ascending or descending.",
                   "Use the search box to filter by species name.",
                   "Download as CSV for use in your own analyses."
                 ))
        )
      )
    ),
    
    # Tab 3: Terminology --------------------------------------------------
    tabPanel(
      title = tagList(icon("book"), " Terminology"),
      br(),
      fluidRow(
        column(width = 6,
               section_head("Forest Stability Index (FSI)"),
               term_card("FSI",
                         tagList("The Forest Stability Index is defined as the average annual change ",
                                 "in relative live tree density for a species observed between the ",
                                 "beginning and end of two successive FIA measurements. The long-term ",
                                 "average FSI is the weighted average of successive FSI values for an ",
                                 "individual stand, with weights set to the length of the remeasurement ",
                                 "period.")),
               term_card("% FSI",
                         "Percent change in FSI. Positive values indicate net population expansion; negative values indicate net decline."),
               term_card("95% Confidence interval (CI)",
                         paste0("The uncertainty range around the FSI estimate. Status ",
                                "(Expand / Decline / Stable) is determined by whether this interval ",
                                "crosses zero. A species can have a large positive or negative % FSI ",
                                "but still be classified as stable if the 95% CI is wide.")),
               term_card("FSI status",
                         tagList("Status is determined by whether the 95% FSI confidence interval ",
                                 "crosses zero. Used for species name colors (Species overview) and ",
                                 "fill colors in 'Significant regions only' map mode.",
                                 tags$ul(style = "margin-top:6px; margin-bottom:0; padding-left:16px;",
                                         tags$li(tags$span(style = "color:#08519C; font-weight:600;", "Expand: "),
                                                 "95% CI entirely above zero; growth significantly exceeds mortality."),
                                         tags$li(tags$span(style = "color:#A50F15; font-weight:600;", "Decline: "),
                                                 "95% CI entirely below zero; mortality significantly exceeds growth."),
                                         tags$li(tags$span(style = "color:#888888; font-weight:600;", "Stable: "),
                                                 "95% CI crosses zero, or FSI = 0; change not statistically detectable.")))),
               term_card("Map color mode: All FSI values",
                         tagList("When the 'All FSI values' color mode is selected in the subsection ",
                                 "or province map panels, regions are color-coded by their actual ",
                                 tags$b("% FSI value"), " regardless of whether the 95% CI crosses zero. ",
                                 "This matches manuscript figures and shows the magnitude and direction ",
                                 "of FSI even in statistically stable regions. Contrast with ",
                                 "'Significant regions only' mode where stable regions are shown as gray ",
                                 "based on the 95% CI. In 'All FSI values' mode, the status shown in map pop-ups ",
                                 "also follows the region's color (% FSI estimate rounded to the nearest ",
                                 "0.5%) and does not account for 95% CIs.")),
               section_head("Ecological scales"),
               term_card("Ecological province",
                         paste0("Broad regional units characterized by shared climate regimes, major ",
                                "physiographic features, and continental-scale vegetation patterns. ",
                                "Province polygons are cropped to each species' observed range to ",
                                "avoid showing data outside the species' extent.")),
               term_card("Ecological subsection",
                         tagList("Finer subregional units that reflect more localized geomorphology, ",
                                 "soil families, local relief, and distinct plant communities. The ",
                                 "finest spatial unit used in this app. Each subsection has a unique ",
                                 "ECOSUBCD identifier within the FIA database and ",
                                 tags$code("rFIA"), "."))
        ),
        column(width = 6,
               section_head("Tree size classes"),
               term_card("Size percentile (SPSC)",
                         paste0("To facilitate both intra-specific and inter-specific comparisons, ",
                                "size class definitions vary by species and site productivity, ",
                                "acknowledging variation in size distributions across species ",
                                "(inter-specific variation) and as a result of differences in growing ",
                                "conditions and site productivity (intra-specific variation). Size ",
                                "classes are expressed as percentiles (0.05 \u2013 0.95) of the diameter ",
                                "distribution. FSI is estimated separately for each size class, ",
                                "allowing detection of whether population change is concentrated in ",
                                "particular size classes (e.g. declining recruits vs. declining large trees).")),
               section_head("Functional traits"),
               term_card("Oak group (subgenus)",
                         tagList("Oaks are divided into two subgenera: ",
                                 tags$i("Leucobalanus"), " (white oaks) and ",
                                 tags$i("Erythrobalanus"), " (red oaks). ",
                                 "These groups differ in life history and ecological associations.")),
               term_card("Habitat class",
                         paste0("Broad habitat affinity: Generalist (wide range of conditions), ",
                                "Mesic / bottomland (moist or floodplain sites), Xeric / upland ",
                                "(dry or ridge-top sites), or Other. Derived from USDA Fire Effects Information System Reviews.")),
               term_card("Shade and drought tolerance",
                         "Scored 1 (low; intolerant) to 5 (high; very tolerant), based on Niinemets and Valladares (2006)."),
               term_card("Fire tolerance",
                         "Coded as None (0), Low (1), Medium (2), or High (3), based on Woodbridge et al. (2022).")
        )
      )
    ),
    
    # Tab 4: References ---------------------------------------------------
    tabPanel(
      title = tagList(icon("link"), " References"),
      br(),
      fluidRow(
        column(width = 8,
               section_head("Manuscript"),
               ref_entry(
                 tagList("Pretorius M., Shaver M., Vickers L.A., Doser J.W.", tags$b("(in prep.)"),
                         "Spatial variation in oak population dynamics across the eastern ",
                         "United States. ", tags$i("Forest Ecology and Management"), ".")),
               
               section_head(tagList("Forest Stability Index & ", tags$code("rFIA"))),
               ref_entry(
                 tagList("Stanke H., Finley A.O., Domke G.M., Weed A.S., MacFarlane D.W. (2021). ",
                         "Over half of western United States' most abundant tree species in decline. ",
                         tags$i("Nature Communications"), ", 12, 451."),
                 url = "https://doi.org/10.1038/s41467-020-20678-z",
                 url_label = "doi:10.1038/s41467-020-20678-z"),
               ref_entry(
                 tagList("Stanke H, Finley AO, Weed AS, Walters BF, Domke GM (2020). ",
                         tags$code("rFIA"), ": An R package for estimation of forest attributes with the ",
                         "US Forest Inventory and Analysis database. ",
                         tags$i("Environmental Modelling & Software"), ", 127, 104664."),
                 url = "https://doi.org/10.1016/j.envsoft.2020.104664",
                 url_label = "doi:10.1016/j.envsoft.2020.104664"),
               ref_entry(
                 tagList("Doser JW, Stanke H, Finley AO (2025). ",
                         tags$code("rFIA"), ": Estimation of Forest Variables using the FIA Database. ",
                         "R package version 1.1.0."),
                 url = "https://cran.r-project.org/package=rFIA",
                 url_label = "cran.r-project.org/package=rFIA"),
               
               section_head("FIA methodology"),
               ref_entry(
                 tagList("Bechtold W.A., Patterson P.L. (2005). ",
                         "The enhanced forest inventory and analysis program \u2014 national ",
                         "sampling design and estimation procedures. ",
                         tags$i("USDA Forest Service, Southern Research Station"),
                         ", Gen. Tech. Rep. SRS-80.")),
               ref_entry(
                 tagList("Westfall J.A., Coulston J.W., Moisen G.G., Andersen H.E. (2022). ",
                         "Sampling and estimation documentation for the Enhanced Forest ",
                         "Inventory and Analysis Program: 2022. ",
                         tags$i("Gen. Tech. Rep. NRS-GTR-207"),
                         ". USDA Forest Service, Northern Research Station.")),
               
               section_head("Functional traits"),
               ref_entry(
                 tagList("Niinemets \u00dc., Valladares F. (2006). ",
                         "Tolerance to shade, drought, and waterlogging of temperate northern ",
                         "hemisphere trees and shrubs. ",
                         tags$i("Ecological Monographs"), ", 76(4), 521\u2013547."),
                 url = "https://doi.org/10.1890/0012-9615(2006)076[0521:TTSDAW]2.0.CO;2",
                 url_label = "doi:10.1890/0012-9615(2006)076[0521:TTSDAW]2.0.CO;2"),
               ref_entry(
                 tagList("Woodbridge M., Keyser T., Oswalt C. (2022). ",
                         "Stand and environmental conditions drive functional shifts associated ",
                         "with mesophication in eastern US forests. ",
                         tags$i("Frontiers in Forests and Global Change"), ", 5, 991934."),
                 url = "https://doi.org/10.3389/ffgc.2022.991934",
                 url_label = "doi:10.3389/ffgc.2022.991934"),
               
               section_head("Ecological regions"),
               ref_entry(
                 tagList("Cleland D.T., Freeouf J.A., Keys J.E., Nowacki G.J., Carpenter C.A., ",
                         "McNab W.H. (2007). Ecological subregions: sections and subsections ",
                         "of the conterminous United States. USDA Forest Service."),
                 url = "https://doi.org/10.2737/WO-GTR-76D",
                 url_label = "doi:10.2737/WO-GTR-76D"),
               
               section_head("Key links"),
               div(style = "font-size:13px;",
                   tags$ul(style = "padding-left:18px; line-height:2;",
                           tags$li(tags$a(href = "https://doserlab.com/files/rfia/",
                                          target = "_blank",
                                          "rFIA R package documentation")),
                           tags$li(tags$a(href = "https://research.fs.usda.gov/understory/forest-inventory-and-analysis-database-user-guide-nfi",
                                          target = "_blank",
                                          "FIA Database User Guide")),
                           tags$li(tags$a(href = "https://research.fs.usda.gov/programs/fia",
                                          target = "_blank",
                                          "USDA Forest Service FIA National Program")),
                           tags$li(tags$a(href = "https://data.fs.usda.gov/geodata/edw/datasets.php?xmlKeyword=Ecomap",
                                          target = "_blank",
                                          "USFS ECOMAP ecological regions")),
                           tags$li(tags$a(href = "https://doserlab.com/",
                                          target = "_blank",
                                          "Statistical Ecology and Forest Science (SEFS) Lab"))))
        )
      )
    )
  )
}


# Server ------------------------------------------------------------------
# Landing page is purely informational — no reactive logic needed.
# Server function included for consistency with other modules.

mod_home_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # No server-side logic required
  })
}