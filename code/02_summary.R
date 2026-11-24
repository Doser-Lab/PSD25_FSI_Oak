# 02_summary.R: script to summarize the FSI calculations (with the exception of 
#               the plot-level calculations) and generate all figures shown in 
#               the manuscript. 
# Author: Michelle Pretorius, Jeffrey Doser
# NOTE: some plotting code was generated via Claude Code and verified by Jeff Doser.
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
library(patchwork)
library(purrr)
library(ragg)

# Specify the font name here, which can slightly differ across machines
font_name <- "LM Roman 10"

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

# FSI-Regional ------------------------------------------------------------

# Read in regional FSI per species
fsi_reg_df <- list.files("results/FSI-Regional", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(FSI, PERC_FSI, FSI_STATUS, FSI_VAR, PERC_FSI_VAR, nPlots, FSI_INT, 
             PERC_FSI_INT) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

# Extract species order for subsequent plots
species_order <- fsi_reg_df %>%
  arrange(-PERC_FSI) %>% 
  mutate(species = common_names[species],
         formatted_species = case_when(
    FSI_STATUS == "Decline" ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    FSI_STATUS == "Expand" ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*"))) %>%
  pull(formatted_species)

# Declining species for later filtering
decline_species <- fsi_reg_df %>%
  filter(FSI_STATUS=="Decline") %>%
  mutate(species = common_names[species]) %>%
  pull(species)

expand_species <- fsi_reg_df %>%
  filter(FSI_STATUS=="Expand") %>%
  mutate(species = common_names[species]) %>%
  pull(species)

# FSI regional plot
fsi_reg_plot <- fsi_reg_df %>%
  mutate(species = common_names[species],
         species = fct_reorder(species, PERC_FSI)) %>%
  ggplot(aes(x = PERC_FSI, 
             y = species, 
             color = FSI_STATUS)) +
  theme_bw() +
  theme(axis.text = element_text(size = 12, family = font_name),
        axis.title = element_text(size = 12, family = font_name),
        axis.text.y = element_text(size = 12, face = "italic"),
        panel.grid.major.x = element_line(color = "grey80"),
        panel.grid.major.y = element_blank(),
        legend.text = element_text(size = 12, family = font_name), 
        legend.title = element_text(family = font_name, size = 12)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey", linewidth = 1) +
  geom_linerange(aes(xmin = PERC_FSI - PERC_FSI_INT,
                     xmax = PERC_FSI + PERC_FSI_INT),
                 linewidth = 0.7) +
  geom_point(size = 3) +
  scale_color_manual(values = c("Decline" = "#A50F15",
                                "Stable" = "darkgrey",
                                "Expand" = "#08519C"),
                     na.value = "white",
                     breaks = c("Expand", "Stable", "Decline"),
                     name = "Status", 
                     ) +
  xlab("% Forest Stability Index") +
  ylab("Species")

# Save/export plot
ggsave(filename = "figures/Figure_1.png", fsi_reg_plot, width = 8, height = 6, units = "in", device = ragg::agg_png)

# FSI by SizeClass --------------------------------------------------------

fsi_size_df <- list.files( "results/FSI-SizeClass/", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]] %>%
      select(FSI, FSI_STATUS, PERC_FSI, SPSC, FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

# Plot FSI per size class 
fsi_sc_plot <- fsi_size_df %>%
  mutate(species = common_names[species],
    formatted_species = case_when(
    species %in% decline_species ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*"))) %>%
  ggplot(aes(x = SPSC, y = PERC_FSI, color = FSI_STATUS)) +
  geom_hline(yintercept = 0, 
             linetype = "dashed", 
             color = "grey", 
             linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(~factor(formatted_species, 
                     levels=species_order), ncol = 4) +
  scale_color_manual(values = c("Decline" = "#A50F15",
                                "Stable" = "darkgrey",
                                "Expand" = "#08519C"),
                     breaks = c("Expand","Stable", "Decline"),
                     name = "") +
  theme_bw() +
  scale_x_continuous(breaks = seq(from = 0.05, to = 0.95, by = 0.2)) +
  theme(strip.text=element_textbox_simple(halign = 0.5, size = 12, family = font_name,
                                          margin = margin(t = 3, unit = "pt")),
        axis.text = element_text(size = 12, family = font_name),
        axis.title = element_text(size = 12, family = font_name),
        legend.text = element_text(size = 12, family = font_name)) +
  xlab("Tree Size (Percentile)") +
  ylab("% Forest Stability Index")

ggsave(filename = "figures/Figure_2.png", fsi_sc_plot, width = 10, height = 10, units = "in", device = ragg::agg_png)

# FSI by ECOSUB -----------------------------------------------------------

fsi_ecosub_df <- list.files("results/FSI-ECOSUB", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(ECOSUBCD, FSI, PERC_FSI, FSI_STATUS, FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(nPlots>0 & !is.na(FSI))

# Read in USGS Ecoregions
eco <- read_sf('data/USGS_Ecoregions/S_USA.Ecosys_EcomapSubsections_2007.shp')
sf_use_s2(FALSE) #needed as some of the geometries are "invalid" under new sf calc

eco <- eco %>%
  st_transform(crs = 5070)

# Simplify polygons
eco <- eco %>%
  group_by(MAP_UNIT_S) %>%
  summarize(geometry = st_union(geometry)) %>%
  rename(ECOSUBCD = MAP_UNIT_S)

# Merge FSI xdata with eco polygons
eco_fsi <- eco %>%
  left_join(fsi_ecosub_df, by = "ECOSUBCD") %>%
  filter(!is.na(species)) %>%
  mutate(FSI_clean = if_else(is.na(PERC_FSI) | is.infinite(PERC_FSI), 
                             NA, 
                             PERC_FSI),
         FSI_group = round(FSI_clean * 2) / 2,  # round to nearest 0.5
         FSI_group = case_when(FSI_group >  2 ~ ">2",
                               FSI_group < -2 ~ "<-2",
                               TRUE ~ as.character(FSI_group))) %>%
  mutate(FSI_STATUS = if_else(is.na(PERC_FSI),
                              NA,
                              FSI_STATUS))

# Change in oak species per ecoregion
eco_fsi_count <- eco_fsi %>% 
  group_by(ECOSUBCD, FSI_STATUS) %>%
  summarise(Count = n()) %>%
  pivot_wider(names_from = FSI_STATUS,
              values_from = Count,
              values_fill = 0) %>%
  filter(!`NA` == 27) %>%
  mutate(Change = Expand - Decline)


## FSI net change ECOSUB ---------------------------------------------------

states <- c('texas', 'oklahoma', 'kansas', 'minnesota', 'iowa', 'missouri', 
            'arkansas', 'louisiana', 'wisconsin', 'illinois', 
            'michigan', 'indiana', 'ohio', 'kentucky', 'tennessee', 'mississippi', 
            'alabama', 'maine', 'new hampshire', 'vermont',
            'massachusetts', 'rhode island', 'connecticut', 'new york', 
            'pennsylvania', 'new jersey', 'delaware', 'maryland', 
            'west virginia', 'virginia', 'north carolina', 'south carolina', 
            'georgia', 'florida', 'nebraska', 'south dakota', 'north dakota')


usa <- st_as_sf(maps::map("state", fill = TRUE, plot = FALSE))
usa_no_states <- st_as_sf(maps::map("usa", fill = TRUE, plot = FALSE))
east_us <- usa %>% 
  filter(ID %in% states)
# Full data

east_us <- east_us %>%
  st_transform(crs = 5070)

## Plot the NUMBER of species per ecoregion with a significant positive
## (Expand) and significant negative (Decline) FSI, as two side-by-side panels
fsi_eco_pos_plot <- ggplot() +
  geom_sf(data = eco_fsi_count,
          aes(fill = Expand), 
          col = NA)+
  geom_sf(data = east_us, alpha = 0, col = 'grey40') +
  theme_bw(base_size = 18) +
  annotation_north_arrow(location = "bl",
                         which_north = "true",
                         height = unit(0.5, "cm"),
                         width = unit(0.5, "cm"),
                         pad_y = unit(0.8, "cm"),) +
  annotation_scale(location = "bl", text_family = font_name, text_cex = 1.4) +
  scale_fill_gradient(low = "white", high = "#08519C") +
  theme(strip.text = element_text(size = 12, face = "bold.italic", family = font_name),
        text = element_text(family = font_name), 
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.background = element_blank(), 
        legend.position = "inside",
        legend.position.inside = c(0.9, 0.25)) +
  labs(fill = "Number of\nspecies", title = "(a) Significant positive FSI")

fsi_eco_neg_plot <- ggplot() +
  geom_sf(data = eco_fsi_count,
          aes(fill = Decline),
          color = NA)+
  geom_sf(data = east_us, alpha = 0, col = 'grey40') +
  theme_bw(base_size = 18) +
  annotation_north_arrow(location = "bl",
                         which_north = "true",
                         height = unit(0.5, "cm"),
                         width = unit(0.5, "cm"),
                         pad_y = unit(0.8, "cm"),) +
  annotation_scale(location = "bl", text_family = font_name, text_cex = 1.4) +
  scale_fill_gradient(low = "white", high = "#A50F15") +
  theme(text = element_text(family = font_name), 
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.position = "inside",
        legend.background = element_blank(), 
        legend.position.inside = c(0.9, 0.25)) +
  labs(fill = "Number of\nspecies", title = "(b) Significant negative FSI")

fsi_eco_net_plot <- fsi_eco_pos_plot + fsi_eco_neg_plot

ggsave(filename = "figures/Figure_5.png", fsi_eco_net_plot, width = 16, height = 8, units = "in", device = ragg::agg_png)

## FSI by species ECOSUB -----------------------------------------------

fsi_ecosub <- eco_fsi %>%
  filter(!is.na(FSI_group)) %>%
  mutate(species = common_names[species],
    Species = case_when(
    species %in% decline_species ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*")),
    Species = factor(Species, levels = species_order))

fsi_ecosub_plot <- ggplot() +
  geom_sf(data = fsi_ecosub,
          aes(fill = FSI_group),
          color = NA) +
  geom_sf(data = east_us, alpha = 0, col = 'grey70', linewidth = 0.1) +
  facet_wrap(~ Species, ncol=5) +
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
  theme(strip.text = element_textbox_simple(halign = 0.5, size = 12, family = font_name, margin = margin(t = 3, unit = "pt")),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.text = element_text(size = 12, family = font_name),
        legend.title = element_text(size = 12, family = font_name)) +
  labs(fill = "FSI (%)")

ggsave(filename = "figures/Figure_4.png", fsi_ecosub_plot, width = 10, height = 10, units = "in", device = ragg::agg_png)


# FSI by ECOPROV -----------------------------------------------------------

fsi_ecoprov_df <- list.files("results/FSI-ECOPROV", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(ECOPROVCD, FSI, PERC_FSI, FSI_STATUS, FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(nPlots>0 & !is.na(FSI))
# Drop the "p" from the ecoprovince label for proper joining later on. 
fsi_ecoprov_df <- fsi_ecoprov_df |> 
  mutate(ECOPROVCD = stringr::str_sub(ECOPROVCD, end = -2))

# Read in USGS Ecoregions
eco <- read_sf('data/USGS_Ecoregions/S_USA.Ecosys_EcoMapProvinces_2007.shp')
sf_use_s2(FALSE) #needed as some of the geometries are "invalid" under new sf calc

eco <- eco %>%
  st_transform(crs = 5070)

# Simplify polygons
eco <- eco %>%
  group_by(MAP_UNIT_S) %>%
  summarize(geometry = st_union(geometry)) %>%
  rename(ECOPROVCD = MAP_UNIT_S)

# Merge FSI xdata with eco polygons
eco_fsi <- eco %>%
  left_join(fsi_ecoprov_df, by = "ECOPROVCD") %>%
  filter(!is.na(species)) %>%
  mutate(FSI_clean = if_else(is.na(PERC_FSI) | is.infinite(PERC_FSI), 
                             NA, 
                             PERC_FSI),
         FSI_group = round(FSI_clean * 2) / 2,  # round to nearest 0.5
         FSI_group = case_when(FSI_group >  2 ~ ">2",
                               FSI_group < -2 ~ "<-2",
                               TRUE ~ as.character(FSI_group))) %>%
  mutate(FSI_STATUS = if_else(is.na(PERC_FSI),
                              NA,
                              FSI_STATUS))


# Change in oak species per ecoregion
eco_fsi_count <- eco_fsi %>% 
  group_by(ECOPROVCD, FSI_STATUS) %>%
  summarise(Count = n()) %>%
  pivot_wider(names_from = FSI_STATUS,
              values_from = Count,
              values_fill = 0) %>%
  filter(!`NA` == 27) %>%
  mutate(Change = Expand - Decline)


## FSI by species ECOPROV -----------------------------------------------

fsi_ecoprov_full <- eco_fsi %>%
  filter(!is.na(FSI_group)) %>%
  mutate(species = common_names[species],
         Species = case_when(
    species %in% decline_species ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*")),
    Species = factor(Species, levels = species_order))

# Ecoprovinces are coarser than ecosubsections and can extend well beyond a
# species' observed range, so crop each species' ecoprovince polygons down to
# the union of ecosubsections (from the ECOSUB-level results above) in which
# that species actually occurred.
species_ecosub_extent <- fsi_ecosub %>%
  group_by(species) %>%
  summarise(.groups = "drop")

fsi_ecoprov <- sort(unique(fsi_ecoprov_full$species)) %>%
  purrr::map(function(sp) {
    prov_sp <- fsi_ecoprov_full %>% filter(species == sp)
    extent_sp <- species_ecosub_extent %>% filter(species == sp)
    if (nrow(extent_sp) == 0 || nrow(prov_sp) == 0) return(NULL)
    st_intersection(prov_sp, st_geometry(extent_sp)) %>%
      st_collection_extract("POLYGON")
  }) %>%
  bind_rows() %>%
  filter(!st_is_empty(geometry))

fsi_ecoprov <- fsi_ecoprov |> 
  st_transform(crs = 5070)

fsi_ecoprov_plot <- ggplot() +
  geom_sf(data = east_us, alpha = 0, col = 'grey70', linewidth = 0.1) +
  geom_sf(data = fsi_ecoprov, 
          aes(fill = FSI_group), 
          color = NA) +
  facet_wrap(~ Species, ncol=5) +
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
  theme(strip.text = element_textbox_simple(halign = 0.5, size = 12, family = font_name, margin = margin(t = 3, unit = "pt")),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.text = element_text(size = 12, family = font_name),
        legend.title = element_text(size = 12, family = font_name)) +
  labs(fill = "FSI (%)")

ggsave(filename = "figures/Figure_3.png", fsi_ecoprov_plot, width = 10, height = 10, units = "in", device = ragg::agg_png)
