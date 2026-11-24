# global.R
# Loads all pre-processed data, defines shared constants and helper objects.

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
library(ggspatial)

# Data --------------------------------------------------------------------
# All .rds files are pre-processed by 03_prep_app_data.R and saved to data/.
fsi_reg_df <- readRDS("data/fsi_reg.rds")
fsi_size_df <- readRDS("data/fsi_size.rds")
eco_fsi_sub <- readRDS("data/eco_fsi_sub.rds")
# WGS84 version of eco_fsi_sub pre-computed for leaflet 
eco_fsi_sub_wgs84 <- readRDS("data/eco_fsi_sub_wgs84.rds")
eco_fsi_sub_count <- readRDS("data/eco_fsi_sub_count.rds")
# eco_fsi_prov has been cropped to each species' observed ecosub extent
eco_fsi_prov <- readRDS("data/eco_fsi_prov.rds")

# Infinite % FSI: species had zero relative density at the previous
# measurement (ingrowth/colonisation), so % FSI is undefined. Match the
# manuscript (code/02_summary.R), which sets these to NA and drops them from
# the per-species % FSI maps (filter(!is.na(FSI_group))). They still count in
# the richness maps (eco_fsi_sub_count), as in the manuscript.
drop_inf_perc_fsi <- function(df) {
  df[!is.infinite(df$PERC_FSI), ]
}
eco_fsi_sub       <- drop_inf_perc_fsi(eco_fsi_sub)
eco_fsi_sub_wgs84 <- drop_inf_perc_fsi(eco_fsi_sub_wgs84)
eco_fsi_prov      <- drop_inf_perc_fsi(eco_fsi_prov)

east_us <- readRDS("data/east_us.rds")
trait_df <- readRDS("data/trait_df.rds")


# Derived lookup vectors --------------------------------------------------

# Species ordered by PERC_FSI descending (matches manuscript Figure 1 order).
species_order <- fsi_reg_df %>%
  arrange(desc(PERC_FSI)) %>%
  pull(species)

decline_species <- fsi_reg_df %>%
  filter(FSI_STATUS == "Decline") %>%
  pull(species)

expand_species <- fsi_reg_df %>%
  filter(FSI_STATUS == "Expand") %>%
  pull(species)

all_species <- species_order


# Colour palettes ---------------------------------------------------------

status_colours <- c("Expand" = "#08519C",
                    "Stable" = "darkgrey",
                    "Decline" = "#A50F15")

# FSI group palette — matches manuscript colour scheme.
# "0" is #ABABAB (darker than the default #D9D9D9) so it remains visible against the Esri WorldGrayCanvas leaflet basemap (#D4D4D4).
fsi_group_palette <- c(">2" = "#08519C",
                       "2" = "#3182BD",
                       "1.5" = "#6BAED6",
                       "1" = "#9ECAE1",
                       "0.5" = "#BDD7E7",
                       "0" = "#ABABAB",
                       "-0.5" = "#FEE5D9",
                       "-1" = "#FCAE91",
                       "-1.5" = "#FB6A4A",
                       "-2" = "#DE2D26",
                       "<-2" = "#A50F15")


# Status implied by an FSI_group colour bin (blue bins = Expand, grey "0" =
# Stable, red bins = Decline). Used for pop-up status in "All FSI values" map
# mode, where colour reflects the % FSI bin rather than rFIA significance.
fsi_group_status <- function(g) {
  g <- as.character(g)
  dplyr::case_when(
    g %in% c(">2", "2", "1.5", "1", "0.5")      ~ "Expand",
    g == "0"                                    ~ "Stable",
    g %in% c("-0.5", "-1", "-1.5", "-2", "<-2") ~ "Decline",
    TRUE                                        ~ NA_character_
  )
}

# Footnote shown in map pop-ups in "All FSI values" mode
all_mode_status_note <- paste0(
  "'All FSI values': status/color reflects % FSI estimate (rounded to the ",
  "nearest 0.5%), and does not account for 95% CIs."
)

fsi_group_levels <- c(">2", "2", "1.5", "1", "0.5",
                      "0",
                      "-0.5", "-1", "-1.5", "-2", "<-2")


# Common names ------------------------------------------------------------

common_names <- c("texana" = "Nuttall oak",
                  "shumardii" = "Shumard oak",
                  "margarettiae" = "Sand post oak",
                  "phellos" = "Willow oak",
                  "imbricaria" = "Shingle oak",
                  "muehlenbergii" = "Chinkapin oak",
                  "pagoda" = "Cherrybark oak",
                  "ellipsoidalis" = "Northern pin oak",
                  "nigra" = "Water oak",
                  "laurifolia" = "Laurel oak",
                  "alba" = "White oak",
                  "macrocarpa" = "Bur oak",
                  "bicolor" = "Swamp white oak",
                  "lyrata" = "Overcup oak",
                  "rubra" = "Northern red oak",
                  "michauxii" = "Swamp chestnut oak",
                  "virginiana" = "Live oak",
                  "stellata" = "Post oak",
                  "palustris" = "Pin oak",
                  "prinus" = "Chestnut oak",
                  "falcata" = "Southern red oak",
                  "coccinea" = "Scarlet oak",
                  "velutina" = "Black oak",
                  "marilandica" = "Blackjack oak",
                  "incana" = "Bluejack oak",
                  "laevis" = "Turkey oak")


# Species label helper ----------------------------------------------------
# Converts a species epithet to a display label based on the global name mode
# name_mode: "scientific" -> "Q. alba"
#            "common" -> "White oak"

species_label <- function(sp, name_mode = "scientific") {
  if (name_mode == "common") {
    lbl <- common_names[sp]
    ifelse(is.na(lbl), paste0("Q. ", sp), lbl)
  } else {
    paste0("Q. ", sp)
  }
}

# HTML label for pop-ups / info boxes / tooltips: always
# "Common name (<i>Q. epithet</i>)" regardless of the sidebar name mode.
# Falls back to just the italic scientific name if no common name exists.
# Vectorised; returns a plain character string (wrap in HTML() for Shiny tags).
species_full_html <- function(sp) {
  cn  <- unname(common_names[sp])
  sci <- paste0("<i>Q. ", htmltools::htmlEscape(sp), "</i>")
  ifelse(is.na(cn), sci, paste0(htmltools::htmlEscape(cn), " (", sci, ")"))
}


# Trait lookup ------------------------------------------------------------

trait_lookup <- trait_df %>%
  mutate(species = sub("Quercus ", "", species),
         habitat_broad = case_when(
           grepl("xeric",      habitat_class) ~ "Xeric / upland",
           grepl("bottomland", habitat_class) ~ "Mesic / bottomland",
           grepl("generalist", habitat_class) ~ "Generalist",
           TRUE                               ~ "Other"),
         fire_tolerance = suppressWarnings(as.numeric(fire_tolerance)),
         shade_tolerance = suppressWarnings(as.numeric(shade_tolerance)),
         drought_tolerance = suppressWarnings(as.numeric(drought_tolerance))) %>%
  select(species, Subgenus, habitat_class, habitat_broad,
         fire_tolerance, shade_tolerance, drought_tolerance)

habitat_choices <- sort(unique(trait_lookup$habitat_broad))
subgenus_choices <- sort(unique(trait_lookup$Subgenus))


# Shared helper functions -------------------------------------------------

# Georgia serif for all downloaded figures; 
# Lato (loaded via Google Fonts inapp.R CSS) is used for the UI
theme_oak <- function(base_size = 13) {
  theme_bw(base_size = base_size) +
    theme(text = element_text(family = "Georgia"),
          axis.text = element_text(size = base_size - 1, family = "Georgia"),
          axis.title = element_text(size = base_size, family = "Georgia"),
          legend.text = element_text(size = base_size - 1, family = "Georgia"),
          legend.title = element_text(size = base_size, family = "Georgia"),
          strip.text = element_text(size = base_size - 1, family = "Georgia"),
          plot.caption = element_text(size = 9, family = "Georgia",
                                      colour = "grey40", hjust = 0,
                                      margin = margin(t = 8)),
          panel.grid.major.y = element_blank())
}

# Saves a ggplot as a high-res PNG with a wrapped caption. 
download_plot_png <- function(plot, caption, width = 10, height = 7, wrap_width = NULL) {
  if (is.null(wrap_width)) wrap_width <- as.integer(width * 13)
  tmp <- tempfile(fileext = ".png")
  p <- plot +
    labs(caption = stringr::str_wrap(caption, width = wrap_width)) +
    theme(plot.caption = element_text(size = 11, family = "Georgia",
                                      colour = "grey30", hjust = 0,
                                      margin = margin(t = 10)),
          plot.margin = margin(t = 5, r = 5, b = 5, l = 5))
  ggplot2::ggsave(tmp, p, width = width, height = height,
                  units = "in", dpi = 300, bg = "white")
  tmp
}