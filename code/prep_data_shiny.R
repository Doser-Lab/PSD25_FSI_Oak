# 00_prep_app_data.R
# Converts raw FSI results (.rda files) and spatial data into consolidated
# .rds files for fast loading in the Shiny app.
#
# Run this script ONCE from the manuscript project root (the same working
# directory you use for 02_summary.R). It writes into oak-fsi-app/data/.
#
# Author: Michelle Pretorius, Jeffrey Doser
# Adapted for Shiny app by: [your name]

rm(list = ls())
gc()

library(dplyr)
library(tidyr)
library(stringr)
library(sf)
library(purrr)
library(readxl)

sf_use_s2(FALSE)

app_data_dir <- "oak-fsi-app/data"
dir.create(app_data_dir, recursive = TRUE, showWarnings = FALSE)

message("── 1/6  Regional FSI ──────────────────────────────────────────────")

fsi_reg_df <- list.files("results/FSI-Regional", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]] %>%
      select(FSI, PERC_FSI, FSI_STATUS, FSI_VAR, PERC_FSI_VAR, PERC_FSI_INT,
             nPlots, FSI_INT) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

saveRDS(fsi_reg_df, file.path(app_data_dir, "fsi_reg.rds"))
message("   Saved fsi_reg.rds  (", nrow(fsi_reg_df), " rows)")

message("── 2/6  Size-class FSI ────────────────────────────────────────────")

fsi_size_df <- list.files("results/FSI-SizeClass/", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    df <- e[[ls(e)[1]]]
    # Diagnostic: print all column names from first file to verify CI source
    if (f == list.files("results/FSI-SizeClass/", "\\.rda$", full.names = TRUE)[1]) {
      message("   Size-class columns available: ", paste(names(df), collapse = ", "))
    }
    df %>%
      select(FSI, FSI_STATUS, PERC_FSI, SPSC, FSI_VAR, PERC_FSI_VAR,
             PERC_FSI_INT, nPlots,
             any_of("FSI_INT")) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

saveRDS(fsi_size_df, file.path(app_data_dir, "fsi_size.rds"))
message("   Saved fsi_size.rds  (", nrow(fsi_size_df), " rows)")

message("── 3/6  Ecological subsection spatial data ────────────────────────")

fsi_ecosub_df <- list.files("results/FSI-ECOSUB", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]] %>%
      # PERC_FSI_VAR is used to derive 95% CI: PERC_FSI ± 1.96*sqrt(PERC_FSI_VAR)
      select(ECOSUBCD, FSI, PERC_FSI, FSI_STATUS, FSI_VAR, PERC_FSI_VAR,
             PERC_FSI_INT, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(nPlots > 0 & !is.na(FSI))

# Pull MAP_UNIT_N (subsection name) alongside MAP_UNIT_S (code)
eco_sub_raw <- read_sf("data/USGS_Ecoregions/S_USA.Ecosys_EcomapSubsections_2007.shp") %>%
  st_transform(crs = 5070) %>%
  group_by(MAP_UNIT_S, MAP_UNIT_N) %>%
  summarize(geometry = st_union(geometry), .groups = "drop") %>%
  rename(ECOSUBCD   = MAP_UNIT_S,
         ECOSUB_NAME = MAP_UNIT_N)

# Helper: bin PERC_FSI the same way as in the manuscript
bin_fsi <- function(x) {
  g <- round(x * 2) / 2
  case_when(
    g >  2 ~ ">2",
    g < -2 ~ "<-2",
    TRUE   ~ as.character(g)
  )
}

eco_fsi_sub <- eco_sub_raw %>%
  left_join(fsi_ecosub_df, by = "ECOSUBCD") %>%
  filter(!is.na(species)) %>%
  mutate(
    FSI_clean  = if_else(is.na(PERC_FSI) | is.infinite(PERC_FSI), NA_real_, PERC_FSI),
    FSI_group  = bin_fsi(FSI_clean),
    FSI_STATUS = if_else(is.na(PERC_FSI), NA_character_, FSI_STATUS),
    # CI uses PERC_FSI_INT — the half-width rFIA uses for significance testing
    FSI_CI_lo  = round(PERC_FSI - PERC_FSI_INT, 2),
    FSI_CI_hi  = round(PERC_FSI + PERC_FSI_INT, 2),
    FSI_CI     = if_else(
      is.na(PERC_FSI_INT),
      NA_character_,
      paste0("[", FSI_CI_lo, "%, ", FSI_CI_hi, "%]")
    )
  )

saveRDS(eco_fsi_sub, file.path(app_data_dir, "eco_fsi_sub.rds"))
message("   Saved eco_fsi_sub.rds  (", nrow(eco_fsi_sub), " rows)")

# Species-count-per-subsection summary with contributing species lists
# Store Expand/Decline counts AND the actual species names for click info
eco_fsi_sub_species <- eco_fsi_sub %>%
  st_drop_geometry() %>%
  filter(!is.na(FSI_STATUS)) %>%
  group_by(ECOSUBCD, ECOSUB_NAME) %>%
  summarise(
    Expand       = sum(FSI_STATUS == "Expand",  na.rm = TRUE),
    Decline      = sum(FSI_STATUS == "Decline", na.rm = TRUE),
    Stable       = sum(FSI_STATUS == "Stable",  na.rm = TRUE),
    expand_spp   = paste(sort(species[FSI_STATUS == "Expand"]),  collapse = ", "),
    decline_spp  = paste(sort(species[FSI_STATUS == "Decline"]), collapse = ", "),
    .groups      = "drop"
  ) %>%
  mutate(
    expand_spp  = if_else(expand_spp  == "", NA_character_, expand_spp),
    decline_spp = if_else(decline_spp == "", NA_character_, decline_spp),
    Change      = Expand - Decline
  )

# Merge with geometry for the richness maps
eco_fsi_sub_count <- eco_sub_raw %>%
  inner_join(eco_fsi_sub_species, by = c("ECOSUBCD", "ECOSUB_NAME"))

saveRDS(eco_fsi_sub_count, file.path(app_data_dir, "eco_fsi_sub_count.rds"))
message("   Saved eco_fsi_sub_count.rds  (", nrow(eco_fsi_sub_count), " rows)")

message("── 4/6  Ecological province spatial data ──────────────────────────")

fsi_ecoprov_df <- list.files("results/FSI-ECOPROV", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]] %>%
      select(ECOPROVCD, FSI, PERC_FSI, FSI_STATUS, FSI_VAR,
             PERC_FSI_VAR, PERC_FSI_INT, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(nPlots > 0 & !is.na(FSI)) %>%
  mutate(ECOPROVCD = stringr::str_sub(ECOPROVCD, end = -2))  # drop trailing "p"

eco_prov_raw <- read_sf("data/USGS_Ecoregions/S_USA.Ecosys_EcoMapProvinces_2007.shp") %>%
  st_transform(crs = 5070) %>%
  group_by(MAP_UNIT_S, MAP_UNIT_N, DOMAIN_NAM, DIVISION_N) %>%
  summarize(geometry = st_union(geometry), .groups = "drop") %>%
  rename(ECOPROVCD    = MAP_UNIT_S,
         ECOPROV_NAME = MAP_UNIT_N)

eco_fsi_prov_full <- eco_prov_raw %>%
  left_join(fsi_ecoprov_df, by = "ECOPROVCD") %>%
  filter(!is.na(species)) %>%
  mutate(
    FSI_clean = if_else(is.na(PERC_FSI) | is.infinite(PERC_FSI), NA_real_, PERC_FSI),
    FSI_group = bin_fsi(FSI_clean),
    FSI_STATUS = if_else(is.na(PERC_FSI), NA_character_, FSI_STATUS)
  )

# Crop province polygons to each species' actual ecosub extent (expensive —
# done here once rather than reactively in the app).
# Use ALL subsections with a valid species record to define the extent —
# not just those with non-NA FSI_group, which would exclude stable/NA subs
# and produce an artificially small crop for some species (e.g. Q. incana).
message("   Cropping province polygons to species ecosub extents...")
species_ecosub_extent <- eco_fsi_sub %>%
  filter(!is.na(species)) %>%
  group_by(species) %>%
  summarise(.groups = "drop")

eco_fsi_prov <- sort(unique(eco_fsi_prov_full$species)) %>%
  purrr::map(function(sp) {
    prov_sp   <- eco_fsi_prov_full %>% filter(species == sp)
    extent_sp <- species_ecosub_extent %>% filter(species == sp)
    if (nrow(extent_sp) == 0 || nrow(prov_sp) == 0) return(NULL)
    tryCatch({
      # st_intersection shatters each province into one fragment per
      # intersecting subsection polygon — union them back to one row per
      # province so leaflet layerId works correctly
      result <- st_intersection(prov_sp, st_geometry(extent_sp)) %>%
        st_collection_extract("POLYGON")
      # Save attributes (one unique row per ECOPROVCD) before grouping
      attrs <- prov_sp %>%
        st_drop_geometry() %>%
        distinct(ECOPROVCD, .keep_all = TRUE)
      result %>%
        group_by(ECOPROVCD) %>%
        summarise(geometry = st_union(geometry), .groups = "drop") %>%
        left_join(attrs, by = "ECOPROVCD")
    },
    error = function(e) {
      message("   WARNING: st_intersection failed for ", sp, ": ", e$message)
      NULL
    })
  }) %>%
  bind_rows() %>%
  filter(!st_is_empty(geometry)) %>%
  st_transform(crs = 5070)

saveRDS(eco_fsi_prov, file.path(app_data_dir, "eco_fsi_prov.rds"))
message("   Saved eco_fsi_prov.rds  (", nrow(eco_fsi_prov), " rows)")

message("── 5/6  Eastern US state boundaries ──────────────────────────────")

states_list <- c(
  "texas", "oklahoma", "kansas", "minnesota", "iowa", "missouri",
  "arkansas", "louisiana", "wisconsin", "illinois", "michigan",
  "indiana", "ohio", "kentucky", "tennessee", "mississippi",
  "alabama", "maine", "new hampshire", "vermont", "massachusetts",
  "rhode island", "connecticut", "new york", "pennsylvania",
  "new jersey", "delaware", "maryland", "west virginia", "virginia",
  "north carolina", "south carolina", "georgia", "florida",
  "nebraska", "south dakota", "north dakota"
)

east_us <- sf::st_as_sf(maps::map("state", fill = TRUE, plot = FALSE)) %>%
  filter(ID %in% states_list) %>%
  st_transform(crs = 5070)

saveRDS(east_us, file.path(app_data_dir, "east_us.rds"))
message("   Saved east_us.rds")

# WGS84 version of eco_fsi_sub for leaflet (includes ECOSUB_NAME and FSI_CI)
message("   Reprojecting eco_fsi_sub to WGS84 for leaflet...")
eco_fsi_sub_wgs84 <- eco_fsi_sub %>%
  st_transform(crs = 4326)
saveRDS(eco_fsi_sub_wgs84, file.path(app_data_dir, "eco_fsi_sub_wgs84.rds"))
message("   Saved eco_fsi_sub_wgs84.rds")

message("── 6/6  Trait table ───────────────────────────────────────────────")

trait_df <- readxl::read_excel(
  "data/trait_summary_workbook.xlsx",
  sheet = 1
) %>%
  # Drop the Sources section and any row without a real species name
  filter(!is.na(Genus) & !is.na(Species) & Genus != "Sources") %>%
  rename(
    fire_tolerance    = `Fire Tolerance Metric`,
    shade_tolerance   = `Shade Tolerance Metric`,
    drought_tolerance = `Drought Tolerance Metric`,
    fsi_status        = FSI_Status,
    habitat_class     = `Habitat Class`,
    notes             = Notes
  ) %>%
  mutate(
    species       = paste(Genus, Species),
    species_label = paste0("Q. ", Species),
    # Clean "NA" strings → real NA, then convert to numeric
    fire_tolerance    = suppressWarnings(
      as.numeric(ifelse(fire_tolerance == "NA", NA, fire_tolerance))
    ),
    shade_tolerance   = suppressWarnings(as.numeric(shade_tolerance)),
    drought_tolerance = suppressWarnings(as.numeric(drought_tolerance)),
    # Trim whitespace from notes
    notes = trimws(ifelse(is.na(notes), "", notes)),
    notes = ifelse(notes == "", NA_character_, notes)
  ) %>%
  select(species, species_label, Subgenus, fire_tolerance,
         shade_tolerance, drought_tolerance, fsi_status,
         habitat_class, notes)

saveRDS(trait_df, file.path(app_data_dir, "trait_df.rds"))
message("   Saved trait_df.rds  (", nrow(trait_df), " species)")

message("── Done ───────────────────────────────────────────────────────────")
message("All data files written to: ", normalizePath(app_data_dir))
message(
  "Files created:\n",
  paste0("  • ", list.files(app_data_dir), collapse = "\n")
)
