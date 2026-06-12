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
library(extrafont)
library(ggtext)
library(ggspatial)
library(patchwork)
library(purrr)

# Read in FIA data ---------------------------------------------------------

fia_dir <- ('data/FIA_Data/')

# Eastern USA states
states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

fia_data <- readFIA(dir = fia_dir, states = states,inMemory = FALSE)
fia_data$PLOT$PLT_CN <- fia_data$PLOT$CN

# FSI-Regional ------------------------------------------------------------

# Read in regional FSI per species
fsi_reg_df <- list.files("results/FSI-Regional", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]]$results %>%
      select(FSI, PERC_FSI, FSI_STATUS, FSI_VAR) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

# Extract species order for subsequent plots
species_order <- fsi_reg_df %>%
  arrange(-PERC_FSI) %>% 
  mutate(formatted_species = ifelse(FSI_STATUS == "Decline",
                                    paste0("<span style = 'color:red;'>*", species, "*</span>"),
                                    paste0("*", species, "*"))) %>%
  pull(formatted_species)

decline_species <- fsi_reg_df %>%
  filter(FSI_STATUS=="Decline") %>%
  pull(species)


# FSI regional plot
fsi_reg_plot <- fsi_reg_df %>%
  mutate(species = fct_reorder(species, PERC_FSI)) %>%
  ggplot(aes(x = PERC_FSI, 
             y = species, 
             color = FSI_STATUS)) +
  theme_bw() +
  theme(axis.text = element_text(size = 12, family = "LM Roman 10"),
        axis.title = element_text(size = 12, family = "LM Roman 10"),
        axis.text.y = element_text(size = 12, face = "italic"),
        panel.grid.major.x = element_line(color = "grey80"),
        panel.grid.major.y = element_blank(),
        legend.text = element_text(size = 12, family = "LM Roman 10")) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey", linewidth = 1) +
  geom_segment(aes(y=species, yend=species, x=0, xend=PERC_FSI), color = "lightgrey")+
  geom_point(size = 3) +
  scale_color_manual(values = c("Decline" = "#A50F15",
                                "Expand" = "#08519C"),
                     na.value = "white",
                     breaks = c("Expand","Decline"),
                     name = "") +
  xlab("% Forest Stability Index") +
  ylab("") +
  xlim(-4, 4)

# Save/export plot
png(filename = "figures/fsi_reg_plot.png", width = 8, height = 6, units = "in", res = 300) 
fsi_reg_plot
dev.off()

# FSI by SizeClass --------------------------------------------------------

fsi_size_df <- list.files( "results/FSI-SizeClass/", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]] %>%
      select(FSI, FSI_STATUS, PERC_FSI, SPSC, FSI_VAR) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

# Plot FSI per size class 
fsi_sc_plot <- fsi_size_df %>%
  mutate(formatted_species = if_else(species %in% decline_species,
                           paste0("<span style = 'color:red;'>*", species, "*</span>"), 
                           paste0("*", species, "*"))) %>%
  ggplot(aes(x = SPSC, y = PERC_FSI, color = FSI_STATUS)) +
  geom_hline(yintercept = 0, 
             linetype = "dashed", 
             color = "grey", 
             size = 1) +
  geom_point(size = 3) +
  facet_wrap(~factor(formatted_species, 
                     levels=species_order)) +
  scale_color_manual(values = c("Decline" = "#A50F15",
                                "Stable" = "darkgrey",
                                "Expand" = "#08519C"),
                     breaks = c("Expand","Stable", "Decline"),
                     name = "") +
  theme_bw() +
  scale_x_continuous(breaks = seq(from = 0.05, to = 0.95, by = 0.2)) +
  theme(strip.text=element_textbox_simple(halign = 0.5, size = 12, family = "LM Roman 10"),
        axis.text = element_text(size = 12, family = "LM Roman 10"),
        axis.title = element_text(size = 12, family = "LM Roman 10"),
        legend.text = element_text(size = 12, family = "LM Roman 10")) +
  xlab("Tree Size (Percentile)") +
  ylab("% Forest Stability Index")

png(filename = "figures/fsi_sc_plot.png", 
    width = 14, height = 8, units = "in", res = 600) 
fsi_sc_plot
dev.off()

# Something weird going on with Q. ellipsoidalis....

fsi_size_df %>%
  filter(species == "ellipsoidalis")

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

# Crop ecoregions to East US for quicker plotting
eco_East <- st_crop(eco, st_bbox(eco_fsi))
eco_east_merge <- st_union(eco_East) # again for quicker/simpler plotting

# Change in oak species per ecoregion
eco_fsi_count <- eco_fsi %>% 
  group_by(ECOSUBCD, FSI_STATUS) %>%
  summarise(Count = n()) %>%
  pivot_wider(names_from = FSI_STATUS,
              values_from = Count,
              values_fill = 0) %>%
  filter(!`NA` == 27) %>%
  mutate(Change = Expand - Decline)
str(eco_fsi_count)

min(eco_fsi_count$Change)
## Plot changes in the NUMBER of oak species per ecoregion

fsi_eco_net_plot <- ggplot() +
  geom_sf(data = eco_east_merge, 
          color = "lightgrey", 
          linewidth = 0.25, 
          fill = NA) + 
  geom_sf(data = eco_fsi_count, 
          aes(fill = Change),  
          color = NA)+
  theme_bw() +
  coord_sf(datum = NULL) +
  annotation_north_arrow(location = "bl", 
                         which_north = "true",
                         height = unit(0.5, "cm"),
                         width = unit(0.5, "cm"),
                         pad_y = unit(0.8, "cm"),) +
  annotation_scale(location = "bl", text_family = "LM Roman 10") +
  scale_fill_gradient2(low = "#A50F15", mid = "white", high = "#08519C",
                       limits = c(-13, 13))+
  theme(strip.text = element_text(size = 12, face = "bold.italic", family = "LM Roman 10"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.text = element_text(size = 12, family = "LM Roman 10"),
        legend.title = element_text(size = 12, family = "LM Roman 10")) +
  labs(fill = "Net change in \noak presence") 

png(filename = "figures/fsi_eco_net_plot.png", 
    width = 10, height = 8, units = "in", res = 300) 
fsi_eco_net_plot
dev.off()

fsi_ecosub <- eco_fsi %>%
  filter(!is.na(FSI_group)) %>%
  mutate(Species = if_else(species %in% decline_species, 
                           paste0("<span style = 'color:red;'>*", species, "*</span>"), 
                           paste0("*", species, "*")),
         Species = factor(Species, levels = species_order))

fsi_ecosub_plot <- ggplot() +
  geom_sf(data = eco_east_merge, 
          color = "lightgrey", 
          linewidth = 0.25, 
          fill = NA) + 
  geom_sf(data = fsi_ecosub, 
          aes(fill = FSI_group), 
          color = NA) +
  coord_sf(datum = NULL) +
  facet_wrap(~ Species, nrow=4) +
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
  theme(strip.text = element_textbox_simple(halign = 0.5, size = 12, family = "LM Roman 10"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.text = element_text(size = 12, family = "LM Roman 10"),
        legend.title = element_text(size = 12, family = "LM Roman 10")) +
  labs(fill = "FSI (%)")

png(filename = "figures/fsi_ecosub_plot.png", 
    width = 12, height = 6, units = "in", res = 300) 
fsi_ecosub_plot
dev.off()

# FSI by ECOPROV and SizeClass -----------------------------------------------

# Find top 5 ECOPROVs per species based on abundance 

tpa_ecoprov_df <- list.files("results/TPA-ECOPROV", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(ECOPROVCD, YEAR, TPA, BAA) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  mutate(ECOPROVCD = str_remove(ECOPROVCD, "P")) %>%
  group_by(species, ECOPROVCD) %>%
  slice_max(YEAR) %>%
  filter(!ECOPROVCD=="")

top_baa_ecoprov <- tpa_ecoprov_df %>%
  group_by(species) %>%
  slice_max(BAA, n=5) %>%
  ungroup()

fsi_ecoprov_sc_df <- list.files("results/FSI-SizeClass-ECOPROV", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(ECOPROVCD, SPSC, FSI, PERC_FSI, FSI_STATUS, FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(nPlots>0 & !is.na(FSI)) %>%
  mutate(ECOPROVCD = str_remove(ECOPROVCD, "P"))

filtered_fsi_df <- fsi_ecoprov_sc_df %>%
  semi_join(top_baa_ecoprov, by = c("species", "ECOPROVCD")) %>%
  group_by(ECOPROVCD, species) %>%
  mutate(num_plots = sum(nPlots)) %>%
  filter(!any(is.na(PERC_FSI) | is.infinite(PERC_FSI)) &
           all(num_plots >= 30)) %>%
  ungroup()

fsi_ecoprov_sc_plot <- ggplot(filtered_fsi_df, aes(x = SPSC, y = PERC_FSI, color = ECOPROVCD)) +
  facet_wrap(~species, scales = "free_y") +
  geom_hline(yintercept = 0,
             linetype = "dashed",
             color = "grey",
             linewidth = 1) +
  geom_line(linewidth = 0.7) +
  theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank()) +
  labs(x = "Size class",
       y = "% FSI",
       title = "% FSI change by size class for top 5 ecoprovinces (based on BAA and FIA plots > 30) per oak species" )

png(filename = "figures/fsi_ecoprov_sc_plot.png", 
    width = 12, height = 8, units = "in", res = 300) 
fsi_ecoprov_sc_plot
dev.off()

ggplot(filtered_fsi_df %>% filter(species %in% c("alba", "coccinea", "rubra", "velutina")), aes(x = SPSC, y = PERC_FSI, color = ECOPROVCD)) +
  facet_wrap("species") +
  geom_hline(yintercept = 0,
             linetype = "dashed",
             color = "grey",
             linewidth = 1) +
  geom_line(linewidth = 0.7) +
  theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank()) 

prov <- read_sf('data/USGS_Ecoregions/S_USA.Ecosys_EcoMapProvinces_2007.shp')
sf_use_s2(FALSE) 

ecoprov_sf <- prov %>%
  mutate(ECOPROVCD = str_trim(as.character(MAP_UNIT_S))) %>% 
  filter(!ECOPROVCD %in% c("Water")) %>% 
  group_by(ECOPROVCD) %>%
  summarize(geometry = st_union(geometry)) %>%
  st_transform(crs = 5070) %>%
  filter(st_coordinates(st_centroid(geometry))[, "X"] >= 0)

eastern_us_bounds <- st_bbox(ecoprov_sf)

filtered_fsi_df <- filtered_fsi_df %>% 
  mutate(ECOPROVCD = str_trim(as.character(ECOPROVCD)))

prov_counts <- filtered_fsi_df %>%
  filter(species %in% c("alba", "coccinea", "rubra", "velutina")) %>%
  distinct(species, ECOPROVCD) %>%
  count(ECOPROVCD, sort = TRUE)

palette <- c("#D55E00", "#0072B2", "#E69F00", "#009E73", "#CC79A7",
             "#56B4E9", "#F0E442", "#999999", "#A6CEE3")

prov_colors <- setNames(palette[1:nrow(prov_counts)], prov_counts$ECOPROVCD)

build_map_components <- function(sp_name, data, shp, bounds) {
  
  sp_data <- data %>% filter(species == sp_name)
  sp_provinces <- unique(sp_data$ECOPROVCD)
  
  # A. Main Line Plot
  p_line <- ggplot(sp_data, aes(x = SPSC,
                                y = PERC_FSI, 
                                color = ECOPROVCD, 
                                group = ECOPROVCD)) +
    geom_hline(yintercept = 0, 
               linetype = "dashed", 
               color = "grey70", 
               linewidth = 0.8) +
    geom_line(linewidth = 0.8) +
    scale_color_manual(values = prov_colors, 
                       drop = FALSE) +
    labs(title = paste("Q. ", sp_name),
         x = "Size class",
         y = "% FSI") +
    theme_bw() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          plot.title = element_text(face = "italic"),
          legend.position = "none" ) + 
    ylim(-6, 7)
  
  sp_shp <- shp %>%
    filter(ECOPROVCD %in% sp_provinces)
  
  p_map <- ggplot() +
    geom_sf(data = shp, 
            fill = NA, 
            color = "lightgrey", 
            linewidth = 0.1) + 
    geom_sf(data = sp_shp, aes(fill = ECOPROVCD), 
            color = NA) +
    scale_fill_manual(values = prov_colors, 
                      drop = FALSE) +
    coord_sf(xlim = c(bounds["xmin"], bounds["xmax"]), 
             ylim = c(bounds["ymin"], bounds["ymax"]), 
             datum = NA) +
    theme_void() +
    theme(legend.position = "none")
  
  return(list(line = p_line, map = p_map))
}

alba_plots <- build_map_components("alba", 
                                       filtered_fsi_df, 
                                       ecoprov_sf, 
                                       eastern_us_bounds)
coccinea_plots <- build_map_components("coccinea", 
                                       filtered_fsi_df, 
                                       ecoprov_sf, 
                                       eastern_us_bounds)
rubra_plots <- build_map_components("rubra", 
                                       filtered_fsi_df, 
                                       ecoprov_sf, 
                                       eastern_us_bounds)
velutina_plots <- build_map_components("velutina", 
                                       filtered_fsi_df, 
                                       ecoprov_sf, 
                                       eastern_us_bounds)

fsi_ecoprov_sc_plot_sub <- ((alba_plots$line | alba_plots$map | coccinea_plots$line | coccinea_plots$map) /
            (rubra_plots$line | rubra_plots$map | velutina_plots$line | velutina_plots$map)) + 
  plot_layout(widths = c(5, 1, 5, 1)) +
  plot_annotation(title = "% FSI change by size class for top 5 ecoprovinces (based on BAA) for four commercially important oak species")

png(filename = "figures/fsi_ecoprov_sc_plot_sub.png", 
    width = 12, height = 7, units = "in", res = 300) 
fsi_ecoprov_sc_plot_sub
dev.off()

# Simplify polygons
prov <- prov %>%
  group_by(MAP_UNIT_S) %>%
  summarize(geometry = st_union(geometry)) %>%
  rename(ECOPROVCD = MAP_UNIT_S)

# Merge FSI xdata with eco polygons
prov_sc_fsi <- prov %>%
  left_join(fsi_ecoprov_sc_df, by = "ECOPROVCD") %>%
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

# Crop ecoregions to East US for quicker plotting
prov_East <- st_crop(prov, st_bbox(prov_sc_fsi))
prov_east_merge <- st_union(prov_East) # again for quicker/simpler plotting


fsi_alba_ecoprov_sc_plot <- ggplot() +
  geom_sf(data = eco_east_merge, 
          color = "lightgrey", 
          linewidth = 0.25, 
          fill = NA) + 
  geom_sf(data = prov_sc_fsi %>%
            filter(species=="alba"), 
          aes(fill = FSI_group), 
          color = NA) +
  coord_sf(datum = NULL) +
  facet_wrap(~ SPSC) +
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
  theme(strip.text = element_textbox_simple(halign = 0.5, size = 12, family = "LM Roman 10"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.text = element_text(size = 12, family = "LM Roman 10"),
        legend.title = element_text(size = 12, family = "LM Roman 10"),
        plot.title = element_text(face = "bold.italic", size = 14, family = "LM Roman 10")) +
  labs(fill = "FSI (%)",
       title = "Q. alba")

png(filename = "figures/fsi_alba_ecoprov_sc_plot.png", 
    width = 10, height = 6, units = "in", res = 300) 
fsi_alba_ecoprov_sc_plot
dev.off()

# FSI by ECOPROV -----------------------------------------------

fsi_ecoprov_df <- list.files("results/FSI-ECOPROV", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(ECOPROVCD, FSI, PERC_FSI, FSI_STATUS, FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  filter(nPlots>0 & !is.na(FSI)) %>%
  mutate(ECOPROVCD = str_remove(ECOPROVCD, "P"))

# Read in USGS Ecoregions
prov <- read_sf('data/USGS_Ecoregions/S_USA.Ecosys_EcoMapProvinces_2007.shp')
sf_use_s2(FALSE) #needed as some of the geometries are "invalid" under new sf calc

# Simplify polygons
prov <- prov %>%
  group_by(MAP_UNIT_S) %>%
  summarize(geometry = st_union(geometry)) %>%
  rename(ECOPROVCD = MAP_UNIT_S)

# Merge FSI xdata with eco polygons
prov_fsi <- prov %>%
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

# Crop ecoregions to East US for quicker plotting
prov_East <- st_crop(prov, st_bbox(prov_fsi))
prov_east_merge <- st_union(prov_East) # again for quicker/simpler plotting
plot(prov_East)

ggplot() + 
  geom_sf(data = prov_east_merge, 
        color = "lightgrey", 
        linewidth = 0.25, 
        fill = NA) + 
  geom_sf(data = prov_fsi, 
          aes(fill = FSI_group), 
          color = NA) +
  coord_sf(datum = NULL) +
  facet_wrap(~ species) +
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
  theme(strip.text = element_textbox_simple(halign = 0.5, size = 12),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank()) +
  labs(fill = "FSI (%)")


png(filename = "figures/fsi_alba_ecoprov_sc_plot.png", 
    width = 10, height = 6, units = "in", res = 300) 
fsi_alba_ecoprov_sc_plot
dev.off()

