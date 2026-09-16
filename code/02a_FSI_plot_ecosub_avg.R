# 02a_FSI_plot_ecosub_avg.R: alternative approach to summarizing FSI at the
#                            ECOSUBCD level. Rather than using rFIA::fsi()
#                            with grpBy = ECOSUBCD (which pools plot-level
#                            numerator/denominator components within each
#                            ecosubsection before computing FSI; see
#                            01d_run_FSI_ECOSUBCD.R and Figure_3.png), this
#                            script takes the plot-level FSI values in
#                            results/FSI-Plot (see 01b_run_FSI_plot.R) and
#                            simply averages PERC_FSI across the plots that
#                            fall within each ECOSUBCD. Produces a figure
#                            directly comparable to Figure_3.png so the two
#                            approaches can be compared.
# Author: Jeffrey W. Doser
rm(list = ls())
gc()

# Load in packages --------------------------------------------------------

library(rFIA)
library(dplyr)
library(tidyr)
library(stringr)
library(sf)
library(ggplot2)
library(forcats)
library(ggtext)
library(ggspatial)
library(ragg)

font_name <- "LMRoman10"
cores <- 5

# Check computer and set directory appropriately. Change as needed
machine.name <- Sys.info()['nodename']
if (machine.name %in% c('pop-os', 'FLANNEL')) { # Jeff's computers
  data_dir <- '~/Dropbox/FIA_Data/'
} else if (machine.name == "FIZZY") { # Michelle's computer
  data_dir <- 'C:/Users/mpretor/Dropbox/NCSU/Ongoing_Projects/Oak_FSI_Maya/Github/Code/data/FIA_Data/'
} else { # Hazel
  data_dir <- "/share/doserlab/jwdoser/PSD25/data/"
}

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL',
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA',
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

# Crosswalk: PLT_CN -> ECOSUBCD --------------------------------------------
# The byPlot FSI output does not carry ECOSUBCD, so pull it from PLOTGEOM.

plt_ecosub <- readFIA(dir = data_dir, states = states,
                      tables = c('PLOTGEOM'), nCores = cores)$PLOTGEOM %>%
  select(PLT_CN = CN, ECOSUBCD) %>%
  distinct(PLT_CN, .keep_all = TRUE)

# Average plot-level FSI within each ECOSUBCD ------------------------------

fsi_plot_ecosub_df <- list.files("results/FSI-Plot", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)

    e[[ls(e)[1]]] %>%
      select(PLT_CN, PLOT_STATUS_CD, FSI, PERC_FSI) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(PLOT_STATUS_CD == 1) %>% # Forested plots only, matching fsi()'s default
  left_join(plt_ecosub, by = "PLT_CN") %>%
  filter(!is.na(PERC_FSI) & !is.infinite(PERC_FSI)) %>%
  group_by(species, ECOSUBCD) %>%
  summarize(FSI = mean(FSI, na.rm = TRUE),
            PERC_FSI = mean(PERC_FSI, na.rm = TRUE),
            nPlots = n(),
            .groups = "drop")

# Species ordering/coloring from the regional FSI results, so the figure ---
# is directly comparable to Figure_3.png ------------------------------------

fsi_reg_df <- list.files("results/FSI-Regional", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)

    e[[ls(e)[1]]] %>%
      select(FSI, PERC_FSI, FSI_STATUS, FSI_VAR, PERC_FSI_VAR, nPlots, FSI_INT) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

species_order <- fsi_reg_df %>%
  arrange(-PERC_FSI) %>%
  mutate(formatted_species = case_when(
    FSI_STATUS == "Decline" ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    FSI_STATUS == "Expand" ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*"))) %>%
  pull(formatted_species)

decline_species <- fsi_reg_df %>%
  filter(FSI_STATUS == "Decline") %>%
  pull(species)

expand_species <- fsi_reg_df %>%
  filter(FSI_STATUS == "Expand") %>%
  pull(species)

# Merge with ECOSUBCD polygons ---------------------------------------------

eco <- read_sf('data/USGS_Ecoregions/S_USA.Ecosys_EcomapSubsections_2007.shp')
sf_use_s2(FALSE) # needed as some of the geometries are "invalid" under new sf calc

eco <- eco %>%
  group_by(MAP_UNIT_S) %>%
  summarize(geometry = st_union(geometry)) %>%
  rename(ECOSUBCD = MAP_UNIT_S)

eco_fsi <- eco %>%
  left_join(fsi_plot_ecosub_df, by = "ECOSUBCD") %>%
  filter(!is.na(species)) %>%
  mutate(FSI_clean = if_else(is.na(PERC_FSI) | is.infinite(PERC_FSI),
                             NA,
                             PERC_FSI),
         FSI_group = round(FSI_clean * 2) / 2, # round to nearest 0.5
         FSI_group = case_when(FSI_group >  2 ~ ">2",
                               FSI_group < -2 ~ "<-2",
                               TRUE ~ as.character(FSI_group)))

# Crop ecoregions to East US for quicker plotting
eco_East <- st_crop(eco, st_bbox(eco_fsi))
eco_east_merge <- st_union(eco_East)

# FSI by species ECOSUB, averaged from plot-level values --------------------

fsi_ecosub <- eco_fsi %>%
  filter(!is.na(FSI_group)) %>%
  mutate(Species = case_when(
    species %in% decline_species ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*")),
    Species = factor(Species, levels = species_order))

fsi_ecosub_plot_avg <- ggplot() +
  geom_sf(data = eco_east_merge,
          color = "lightgrey",
          linewidth = 0.25,
          fill = NA) +
  geom_sf(data = fsi_ecosub,
          aes(fill = FSI_group),
          color = NA) +
  coord_sf(datum = NULL) +
  facet_wrap(~ Species, ncol = 4) +
  scale_fill_manual(values = c(
    ">2"  = "#08519C",
    "2"   = "#3182BD",
    "1.5" = "#6BAED6",
    "1"   = "#9ECAE1",
    "0.5" = "#BDD7E7",
    "0"   = "lightgrey",
    "-0.5" = "#FEE5D9",
    "-1"  = "#FCAE91",
    "-1.5" = "#FB6A4A",
    "-2"  = "#DE2D26",
    "<-2" = "#A50F15"),
    na.value = NA,
    breaks = c(">2", "2", "1.5", "1", "0.5", "0", "-0.5", "-1", "-1.5", "-2", "<-2")) +
  theme_bw() +
  theme(strip.text = element_textbox_simple(halign = 0.5, size = 12, family = "LMRoman10"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.text = element_text(size = 12, family = "LMRoman10"),
        legend.title = element_text(size = 12, family = "LMRoman10")) +
  labs(fill = "FSI (%)")

ggsave(filename = "figures/Figure_3_PlotAvg.png", fsi_ecosub_plot_avg,
       width = 10, height = 10, units = "in", device = ragg::agg_png)
