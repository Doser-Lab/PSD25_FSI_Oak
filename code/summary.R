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
loadfonts(device = "win")

# FSI-Regional ------------------------------------------------------------

# Read in regional FSI per species
fsi_reg_df <- list.files("results/FSI-Regional", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(FSI, PERC_FSI, FSI_STATUS, FSI_VAR, PERC_FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()

# Extract species order for subsequent plots
species_order <- fsi_reg_df %>%
  arrange(-PERC_FSI) %>% 
  mutate(formatted_species = case_when(
    FSI_STATUS == "Decline" ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    FSI_STATUS == "Expand" ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*"))) %>%
  pull(formatted_species)

# Declining species for later filtering
decline_species <- fsi_reg_df %>%
  filter(FSI_STATUS=="Decline") %>%
  pull(species)

expand_species <- fsi_reg_df %>%
  filter(FSI_STATUS=="Expand") %>%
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
        legend.text = element_text(size = 12, family = "LM Roman 10"), 
        legend.title = element_text(family = "LM Roman 10", size = 12)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey", linewidth = 1) +
  geom_segment(aes(y=species, yend=species, x=0, xend=PERC_FSI), color = "lightgrey")+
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
png(filename = "figures/fsi_reg_plot.png", width = 8, height = 6, units = "in", res = 300) 
fsi_reg_plot
dev.off()

# Run posthoc linear regression with trait variables.  
trait_dat <- read.csv("data/Oak_Species_Notes.csv")
# Woodbridge trait data
w_trait_dat <- read.csv("data/woodbridge_trait_summary.csv")

model_dat <- left_join(fsi_reg_df, w_trait_dat, by = join_by(species)) 

model_dat <- model_dat |> 
  select(FSI, FSI_VAR, Fire.metric, Shade.tolerance, Drought.tolerance)

out <- lm(formula = FSI ~ Fire.metric + Shade.tolerance + Drought.tolerance, 
          data = model_dat, weights = 1 / FSI_VAR)
summary(out)

# Visualize the weighted relationship in a weighted least squares approach. 
ggplot(data = model_dat, aes(x = Drought.tolerance, y = FSI, size = 1/FSI_VAR)) + 
  geom_point() + 
  theme_bw() + 
  theme(text = element_text(family = "LM Roman 10", size = 12))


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
  mutate(formatted_species = case_when(
    species %in% decline_species ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*"))) %>%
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

# Something weird going on with Q. ellipsoidalis.... seems like highly variable for "rare" species (see later for BAA)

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

wo_tmp <- eco_fsi %>% filter(species == "alba")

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

## Plot changes in the NUMBER of oak species per ecoregion
fsi_eco_net_plot <- ggplot() +
  geom_sf(data = eco_fsi_count, 
          aes(fill = Change),  
          color = NA)+
  geom_sf(data = eco_east_merge, 
          color = "lightgrey", 
          linewidth = 0.25, 
          fill = NA) + 
  theme_bw() +
  coord_sf(datum = NULL) +
  annotation_north_arrow(location = "bl", 
                         which_north = "true",
                         height = unit(0.5, "cm"),
                         width = unit(0.5, "cm"),
                         pad_y = unit(0.8, "cm"),) +
  annotation_scale(location = "bl", text_family = "LM Roman 10") +
  scale_fill_gradient2(low = "#A50F15", mid = "white", high = "#08519C")+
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

## FSI by species ECOSUB -----------------------------------------------

fsi_ecosub <- eco_fsi %>%
  filter(!is.na(FSI_group)) %>%
  mutate(Species = case_when(
    species %in% decline_species ~ paste0("<span style = 'color:red;'>*", species, "*</span>"),
    species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", species, "*</span>"),
    TRUE ~ paste0("*", species, "*")),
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

## TPA-ECOPROV for BAA -----------------------------------------------------
# Find top 5 ECOPROVs per species based on abundance 

# Load TPA data
load("results/tpa_by_species.rda")
# Need the species names for proper linking. 
oak_spcd <- c("alba" = 802, "bicolor" = 804, "coccinea" = 806, 
              "ellipsoidalis" = 809, "falcata" = 812, "pagoda" = 813, 
              "imbricaria" = 817, "laevis" = 819, "laurifolia" = 820, 
              "lyrata" = 822, "macrocarpa" = 823, "marilandica" = 824, 
              "michauxii" = 825, "muehlenbergii" = 826, "nigra" = 827, 
              "texana" = 828, "palustris" = 830, "phellos" = 831, 
              "prinus" = 832, "rubra" = 833, "shumardii" = 834, 
              "stellata" = 835, "velutina" = 837, "virginiana" = 838, 
              "margarettiae" = 840, "incana" = 842)
tmp_df <- data.frame(species = names(oak_spcd), 
                     SPCD = oak_spcd)
tpa.ecoprov <- left_join(tpa.ecoprov, tmp_df, by = join_by(SPCD))
tpa_ecoprov_df <- tpa.ecoprov %>%
  mutate(ECOPROVCD = str_remove(ECOPROVCD, "P")) %>%
  group_by(species, ECOPROVCD) %>%
  slice_max(YEAR) %>%
  filter(!ECOPROVCD=="")

top_baa_ecoprov <- tpa_ecoprov_df %>%
  group_by(species) %>%
  slice_max(BAA, n=5) %>%
  ungroup()

alba_baa <- tpa_ecoprov_df %>%
  filter(species=="alba") %>%
  arrange(BAA)

## FSI-SizeClass-ECOPROV by species -----------------------------------------

fsi_ecoprov_sc_df <- list.files("results/FSI-SizeClass-ECOPROV", "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    
    e[[ls(e)[1]]] %>%
      select(ECOPROVCD, SPSC, FSI, PERC_FSI, FSI_STATUS, FSI_VAR, nPlots) %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows() %>%
  #filter(nPlots>0 & !is.na(FSI)) %>%
  mutate(ECOPROVCD = str_remove(ECOPROVCD, "P"))

filtered_fsi_df <- fsi_ecoprov_sc_df %>%
  semi_join(top_baa_ecoprov, by = c("species", "ECOPROVCD")) %>%
  group_by(ECOPROVCD, species) %>%
  mutate(num_plots = sum(nPlots)) %>%
  filter(!any(is.na(PERC_FSI) | is.infinite(PERC_FSI)) &
           all(num_plots >= 30)) %>%
  ungroup()

<<<<<<< HEAD
eco_sc_alba <- fsi_ecoprov_sc_df %>%
  filter(species=="alba") %>%
  distinct(ECOPROVCD)
  
=======
# Debug the above
wo_full <- fsi_ecoprov_sc_df |> 
  filter(species == "alba")
top_ba_wo <- top_baa_ecoprov |> filter(species == "alba")
wo_full |> group_by(ECOPROVCD) |> summarize(val = max(nPlots))

unique(wo_full$ECOPROVCD)
unique(top_ba_wo$ECOPROVCD)


>>>>>>> d3b70402997676dc1e36373b217769dc12ba6c47
### Line plots for all species ----------------------------------------------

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


### Line plots with map reference/legend ------------------------------------

# Read in ecoprovinces
prov <- read_sf('data/USGS_Ecoregions/S_USA.Ecosys_EcoMapProvinces_2007.shp')
sf_use_s2(FALSE) 

ecoprov_sf <- prov %>%
  mutate(ECOPROVCD = str_trim(as.character(MAP_UNIT_S))) %>% 
  filter(!ECOPROVCD %in% c("Water")) %>% 
  group_by(ECOPROVCD) %>%
  summarize(geometry = st_union(geometry)) %>%
  st_transform(crs = 5070) %>%
  filter(st_coordinates(st_centroid(geometry))[, "X"] >= -100000) # filter for just east

eastern_us_bounds <- st_bbox(ecoprov_sf)

filtered_fsi_df <- filtered_fsi_df %>% 
  mutate(ECOPROVCD = str_trim(as.character(ECOPROVCD))) %>%
  mutate(species = case_when(
  species %in% decline_species ~ paste0("<span style = 'color:red;'>*", "Q. ", species, "*</span>"),
  species %in% expand_species ~ paste0("<span style = 'color:blue;'>*", "Q. ", species, "*</span>"),
  TRUE ~ paste0("<i>Q. ", species, "</i>")))
  
prov_counts <- filtered_fsi_df %>%
  distinct(species, ECOPROVCD) %>%
  count(ECOPROVCD, sort = TRUE)

# Hideous palette but difficult with so many colours needed
palette <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", 
             "#CC79A7", "#999999", "#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", 
             "#FF7F00", "maroon", "#A65628", "#F781BF", "#999933", "#666666")

prov_colors <- setNames(palette[1:nrow(prov_counts)], prov_counts$ECOPROVCD)

# Function to create line+map plots for all species
build_map_components <- function(sp_name, data, shp, bounds) {
  
  sp_data <- data %>% filter(species == sp_name)
  sp_provinces <- unique(sp_data$ECOPROVCD)
  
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
    scale_x_continuous(breaks = seq(from = 0.05, to = 0.95, by = 0.2)) +
    labs(title = paste(sp_name),
         x = "Size class",
         y = "% FSI") +
    theme_bw() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text = element_text(size = 12, family = "LM Roman 10"),
          axis.title = element_text(size = 12, family = "LM Roman 10"),
          plot.title = element_textbox_simple(size = 12, family = "LM Roman 10"),
          legend.position = "none" )
  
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

all_species <- unique(filtered_fsi_df$species)
species_chunks <- split(all_species, ceiling(seq_along(all_species) / 4)) # groups of 4 species
final_plots_list <- list()

for (i in seq_along(species_chunks)) {
  
  current_chunk <- species_chunks[[i]]
  chunk_plots <- list()
  
  for (sp in current_chunk) {
    sp_plots <- build_map_components(sp_name = sp, 
                                     data = filtered_fsi_df, 
                                     shp = ecoprov_sf, 
                                     bounds = eastern_us_bounds)
    
    chunk_plots <- c(chunk_plots, list(sp_plots$line, sp_plots$map))
  }
 
  composite_plot <- wrap_plots(chunk_plots, ncol = 4) + 
    plot_layout(widths = c(4, 2, 4, 2)) +
    plot_annotation(title = "% FSI change by size class for top 5 ecoprovinces (based on BAA and FIA plots > 30) per oak species") & 
    theme(title = element_text(size = 12, family = "LM Roman 10", face = "bold"))
  
  final_plots_list[[i]] <- composite_plot
}

final_plots_list[[1]]
final_plots_list[[2]]

# Export/save
for (i in seq_along(final_plots_list)) {
  png(filename = paste0("figures/fsi_ecoprov_sc_plots_", i, ".png"), 
      width = 12, height = 8, units = "in", res = 300) 
  print(final_plots_list[[i]])
  dev.off()
}

# Facet by size class - just alba  

prov <- prov %>%
  group_by(MAP_UNIT_S) %>%
  summarize(geometry = st_union(geometry)) %>%
  rename(ECOPROVCD = MAP_UNIT_S)

# Merge FSI data with eco polygons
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

