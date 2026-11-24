# global.R
# Runs ONCE when the app starts (before any user session).
# Loads all pre-processed data, defines shared constants and helper objects.
# All objects created here are available in ui.R, server.R, and all modules.

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)
library(leaflet)
library(sf)
library(DT)
library(scales)
library(ggtext)
library(stringr)
library(glue)
library(patchwork)

# Works with any projected CRS (units in metres). Draws a filled rectangle
# scale bar in the bottom-right of the plot using ggplot2 annotation layers.
# target_km: desired bar length in km (rounded to a nice number).

annotation_scalebar <- function(sf_obj, target_km = 500,
                                x_frac = 0.98, y_frac = 0.03,
                                bar_h  = 0.012,
                                text_size = 3, colour = "grey30") {
  bb     <- st_bbox(sf_obj)
  xrange <- as.numeric(bb["xmax"] - bb["xmin"])
  yrange <- as.numeric(bb["ymax"] - bb["ymin"])
  
  # Convert target_km to CRS units (metres for EPSG:5070)
  bar_m  <- target_km * 1000
  # Snap to a round number
  bar_m  <- round(bar_m / 100000) * 100000
  if (bar_m == 0) bar_m <- 100000
  
  x_end  <- bb["xmin"] + x_frac * xrange
  x_start <- x_end - bar_m
  y_bar  <- bb["ymin"] + y_frac * yrange
  bar_height <- bar_h * yrange
  
  label  <- paste0(bar_m / 1000, " km")
  
  list(
    annotate("rect",
             xmin = x_start, xmax = x_end,
             ymin = y_bar,   ymax = y_bar + bar_height,
             fill = colour,  colour = colour, linewidth = 0.3),
    annotate("text",
             x = (x_start + x_end) / 2,
             y = y_bar + bar_height * 2.2,
             label = label, size = text_size,
             colour = colour, family = "Georgia", hjust = 0.5)
  )
}

# ── Data ──────────────────────────────────────────────────────────────────────

fsi_reg_df       <- readRDS("data/fsi_reg.rds")
fsi_size_df      <- readRDS("data/fsi_size.rds")
eco_fsi_sub      <- readRDS("data/eco_fsi_sub.rds")
eco_fsi_sub_wgs84 <- readRDS("data/eco_fsi_sub_wgs84.rds")
eco_fsi_sub_count <- readRDS("data/eco_fsi_sub_count.rds")
eco_fsi_prov     <- readRDS("data/eco_fsi_prov.rds")
east_us          <- readRDS("data/east_us.rds")
trait_df         <- readRDS("data/trait_df.rds")

# ── Derived lookup vectors (used across multiple panels) ───────────────────

# Species ordered by PERC_FSI descending (matches manuscript Figure 1 order)
species_order <- fsi_reg_df %>%
  arrange(desc(PERC_FSI)) %>%
  pull(species)

decline_species <- fsi_reg_df %>% filter(FSI_STATUS == "Decline") %>% pull(species)
expand_species  <- fsi_reg_df %>% filter(FSI_STATUS == "Expand")  %>% pull(species)
stable_species  <- fsi_reg_df %>% filter(FSI_STATUS == "Stable")  %>% pull(species)

all_species <- species_order  # convenience alias

# ── Colour palettes ───────────────────────────────────────────────────────────

# Status colours (consistent across all panels)
status_colours <- c(
  "Expand"  = "#08519C",
  "Stable"  = "darkgrey",
  "Decline" = "#A50F15"
)

# FSI group palette (panels 3 & 5 — matches manuscript)
fsi_group_palette <- c(
  ">2"   = "#08519C",
  "2"    = "#3182BD",
  "1.5"  = "#6BAED6",
  "1"    = "#9ECAE1",
  "0.5"  = "#BDD7E7",
  "0"    = "#D9D9D9",
  "-0.5" = "#FEE5D9",
  "-1"   = "#FCAE91",
  "-1.5" = "#FB6A4A",
  "-2"   = "#DE2D26",
  "<-2"  = "#A50F15"
)

fsi_group_levels <- c(">2", "2", "1.5", "1", "0.5", "0",
                      "-0.5", "-1", "-1.5", "-2", "<-2")

# Richness map palettes (panel 4)
expand_palette  <- c("white", "#08519C")
decline_palette <- c("white", "#A50F15")

# ── Helper functions ───────────────────────────────────────────────────────────

#' Return italic species label with colour for a given species name
#' @param sp character species name (e.g. "alba")
#' @param format "html" (for plotly/DT) or "plain"
species_label <- function(sp, format = "html") {
  status <- fsi_reg_df$FSI_STATUS[fsi_reg_df$species == sp]
  col <- status_colours[status]
  if (format == "html") {
    sprintf("<i style='color:%s'>Q. %s</i>", col, sp)
  } else {
    paste0("Q. ", sp)
  }
}

common_names <- c(
  "texana"       = "Nuttall oak",
  "shumardii"    = "Shumard oak",
  "margarettiae" = "Sand post oak",
  "phellos"      = "Willow oak",
  "imbricaria"   = "Shingle oak",
  "muehlenbergii"= "Chinkapin oak",
  "pagoda"       = "Cherrybark oak",
  "ellipsoidalis"= "Northern pin oak",
  "nigra"        = "Water oak",
  "laurifolia"   = "Laurel oak",
  "alba"         = "White oak",
  "macrocarpa"   = "Bur oak",
  "bicolor"      = "Swamp white oak",
  "lyrata"       = "Overcup oak",
  "rubra"        = "Northern red oak",
  "michauxii"    = "Swamp chestnut oak",
  "virginiana"   = "Live oak",
  "stellata"     = "Post oak",
  "palustris"    = "Pin oak",
  "prinus"       = "Chestnut oak (Q. montana)",
  "falcata"      = "Southern red oak",
  "coccinea"     = "Scarlet oak",
  "velutina"     = "Black oak",
  "marilandica"  = "Blackjack oak",
  "incana"       = "Bluejack oak",
  "laevis"       = "Turkey oak"
)

# ── Trait lookup tables (used for cross-panel filters) ────────────────────────

# Simplified habitat broad category for filtering
# mesic/xeric/generalist extracted from the full habitat_class string
trait_lookup <- trait_df %>%
  mutate(
    species = sub("Quercus ", "", species),
    habitat_broad = case_when(
      grepl("xeric",      habitat_class) ~ "Xeric / upland",
      grepl("bottomland", habitat_class) ~ "Mesic / bottomland",
      grepl("generalist", habitat_class) ~ "Generalist",
      TRUE                               ~ "Other"
    ),
    # Ensure tolerance columns are numeric (fire_tolerance had "NA" strings)
    fire_tolerance    = suppressWarnings(as.numeric(fire_tolerance)),
    shade_tolerance   = suppressWarnings(as.numeric(shade_tolerance)),
    drought_tolerance = suppressWarnings(as.numeric(drought_tolerance))
  ) %>%
  select(species, Subgenus, habitat_class, habitat_broad,
         fire_tolerance, shade_tolerance, drought_tolerance)

habitat_choices <- sort(unique(trait_lookup$habitat_broad))
subgenus_choices <- sort(unique(trait_lookup$Subgenus))

# ── Shared helper functions ────────────────────────────────────────────────────

theme_oak <- function(base_size = 13) {
  # Georgia: universally available serif — scientific-looking in plots
  # while the UI uses Lato (sans-serif) for a deliberate contrast
  theme_bw(base_size = base_size) +
    theme(
      text               = element_text(family = "Georgia"),
      axis.text          = element_text(size = base_size - 1, family = "Georgia"),
      axis.title         = element_text(size = base_size,     family = "Georgia"),
      legend.text        = element_text(size = base_size - 1, family = "Georgia"),
      legend.title       = element_text(size = base_size,     family = "Georgia"),
      strip.text         = element_text(size = base_size - 1, family = "Georgia"),
      plot.caption       = element_text(size = 9, family = "Georgia",
                                        colour = "grey40", hjust = 0,
                                        margin = margin(t = 8)),
      panel.grid.major.y = element_blank()
    )
}

download_plot_png <- function(plot, caption, width = 10, height = 7, wrap_width = NULL) {
  # Default wrap: ~13 chars per inch gives good line lengths
  if (is.null(wrap_width)) wrap_width <- as.integer(width * 13)
  tmp <- tempfile(fileext = ".png")
  p   <- plot +
    labs(caption = stringr::str_wrap(caption, width = wrap_width)) +
    theme(plot.caption = element_text(size = 11, family = "Georgia",
                                      colour = "grey30", hjust = 0,
                                      margin = margin(t = 10)),
          plot.margin  = margin(t = 5, r = 5, b = 5, l = 5))
  ggplot2::ggsave(tmp, p, width = width, height = height,
                  units = "in", dpi = 300, bg = "white")
  tmp
}