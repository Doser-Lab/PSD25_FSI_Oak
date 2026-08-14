# Set-up ------------------------------------------------------------------

rm(list = ls())
gc()

library(dplyr)
library(sf)
library(tidyverse)
library(ggplot2)
library(rFIA)
library(terra)
library(magrittr)
library(mapview)
library(tigris)
library(prism)
library(stringr)
library(data.table)

fia_dir <- ('Code/data/FIA_Data_raw/')

# Eastern USA states
states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

# FIA PLOT tables ---------------------------------------------

fia.PLOT.info <- vector('list', length(states)) 

for (i in 1:length(states)) {
  print(paste0("Currently on state ", i, " out of ", length(states)))
  # Read in data for current state
  dat <- readFIA(dir = fia_dir, states = states[i],
                 tables = c('PLOT'))
  dat$PLOT <- dat$PLOT %>%
    mutate(pltID = paste(UNITCD, STATECD, COUNTYCD, PLOT, sep = '_')) %>%
    distinct(CN, .keep_all = TRUE) %>%
    ungroup()
  fia.PLOT.info[[i]] <- dat$PLOT
  rm(dat)
  gc()
}

# Extract needed info per unique plot ID for ALL FIA plots
unique_plots_info <- bind_rows(fia.PLOT.info) %>%
  select(pltID, LAT, LON, ELEV, DESIGNCD) %>%
  distinct(pltID, .keep_all = TRUE)

# Check for any duplicate plot IDs
unique(duplicated(unique_plots_info$pltID))

# FIA COND tables ---------------------------------------------------------

fia.COND.info <- vector('list', length(states)) 

for (i in 1:length(states)) {
  print(paste0("Currently on state ", i, " out of ", length(states)))
  # Read in data for current state
  dat <- readFIA(dir = fia_dir, states = states[i],
                 tables = c('COND'),
                 common = TRUE)
  dat$COND <- dat$COND %>%
    mutate(pltID = paste(UNITCD, STATECD, COUNTYCD, PLOT, sep = '_')) %>%
    distinct(CN, .keep_all = TRUE) %>%
    ungroup() %>%
    select(PLT_CN, INVYR, pltID, PHYSCLCD, OWNCD, OWNGRPCD, STDAGE, 
           DSTRBCD1, DSTRBCD2, DSTRBCD3, TRTCD1, TRTCD2, TRTCD3)
  fia.COND.info[[i]] <- dat$COND
  rm(dat)
  gc()
}

# Extract needed info per unique plot ID for ALL FIA plots
unique_cond_info <- bind_rows(fia.COND.info) %>%
  group_by(pltID) %>%
  mutate(STDAGE = na_if(STDAGE, -999)) %>% # make NA (i.e., ignore)
  mutate(MEAN_STDAGE = mean(STDAGE, na.rm = TRUE)) %>% #calculate mean stand age across REMPER
  arrange(is.na(OWNCD), desc(INVYR), .by_group = TRUE) %>% # take most recent (non-NA) COND data per pltID
  slice_head(n = 1) %>%
  ungroup()

# Check there are no duplicate plot IDs
unique(duplicated(unique_cond_info$pltID))

# FIA PLOTGEOM tables ---------------------------------------------------------

fia.PLOTGEOM.info <- vector('list', length(states)) 

for (i in 1:length(states)) {
  print(paste0("Currently on state ", i, " out of ", length(states)))
  # Read in data for current state
  dat <- readFIA(dir = fia_dir, states = states[i],
                 tables = c('PLOTGEOM'))
  dat$PLOTGEOM <- dat$PLOTGEOM %>%
    mutate(pltID = paste(UNITCD, STATECD, COUNTYCD, PLOT, sep = '_')) %>%
    distinct(CN, .keep_all = TRUE) %>%
    ungroup()
  fia.PLOTGEOM.info[[i]] <- dat$PLOTGEOM
  rm(dat)
  gc()
}

# Extract needed info per unique plot ID for ALL FIA plots
unique_plotgeom_info <- bind_rows(fia.PLOTGEOM.info) %>%
  select(pltID, ECOSUBCD) %>%
  distinct(pltID, .keep_all = TRUE)

# Check there are no duplicate plot IDs
unique(duplicated(unique_plotgeom_info$pltID))

## Read in FSI byPlot data -----------------------------------------

fsi_plot_path <- "Code/data/FSI-Plot"

fsi_plot_df <- list.files(fsi_plot_path, "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]]$results %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()
str(fsi_plot_df)

# Calculate mean FSI across REMPER
mean_fsi_df <- fsi_plot_df %>%
  filter(!is.na(FSI), PLOT_STATUS_CD == 1) %>% # Sampled - at least one accessible forest land condition present on plot. 
  mutate(cut = if_else(CURR_TPA == 0 & PREV_BAA == 0, 1, 0)) %>%
  filter(cut < 1) %>%
  group_by(pltID, species) %>%
  summarise(FSI_mean = mean(FSI)) %>%
  ungroup()

# Join FSI and FIA plot/cond info
combined_df <- mean_fsi_df %>%
  left_join(unique_plots_info, by = "pltID") %>%
  left_join(unique_cond_info %>%
              select(pltID, PHYSCLCD, OWNCD, OWNGRPCD,STDAGE, MEAN_STDAGE, 
                     DSTRBCD1, DSTRBCD2, DSTRBCD3, TRTCD1, TRTCD2, TRTCD3), 
            by = "pltID") %>%
  left_join(unique_plotgeom_info %>%
              select(pltID, ECOSUBCD), by = "pltID") %>%
  mutate(across(DSTRBCD1:DSTRBCD3, ~ if_else(.x %in% c(70,80), 0, .x)), # remove 'unknown' and 'human' disturbance
         across(DSTRBCD1:DSTRBCD3, ~ if_else(.x > 0, 1, 0)), # recode to binary
         across(TRTCD1:TRTCD3, ~ if_else(.x > 0, 1, 0))) %>%
  mutate(DISTURB = rowSums(across(DSTRBCD1:DSTRBCD3)), # count repeat disturb/treat
         TREAT = rowSums(across(TRTCD1:TRTCD3))) %>%
  replace_na(list(DISTURB = 0, TREAT = 0)) %>% # Make NAs = no disturb/treat
  select(-c(DSTRBCD1, DSTRBCD2, DSTRBCD3, TRTCD1, TRTCD2, TRTCD3))

# Turn into spatial object for spatial covariate extraction
plot_coords <- combined_df %>%
  group_by(pltID) %>%
  slice_head() %>%
  select(pltID, LAT, LON) %>%
  st_as_sf(coords = c("LON", "LAT"), crs = 4269) %>%
  st_transform(crs = 5070)

# Extract sf data for US states
us_states <- states(cb = TRUE, 
                    year = 2022, 
                    class = "sf") %>% 
  st_transform(crs = 5070)

# Remove any points that dont have state code = off coast (only 1)
fia_with_state <- plot_coords %>% 
  st_join(us_states %>% select(STUSPS)) %>%
  filter(!is.na(STUSPS))

# Look at points without state code (1)
fia_with_NOstate <- plot_coords %>% 
  st_join(us_states %>% select(STUSPS)) %>%
  filter(is.na(STUSPS))

mapview(fia_with_NOstate) # plot

# Store the pltID that needs to be removed
exclude_plt <- fia_with_NOstate$pltID

# Generate soil data: Soil Properties -------------------------------------
# Downloaded: https://casoilresource.lawr.ucdavis.edu/soil-properties/download.php

# Aggregated from current USDA-NCSS soil survey data (SSURGO back-filled with 
#     STATSGO where SSURGO is not available) within 800m grid cells
# Mean across all profiles used

pH_raster <- rast("Code/data/Soil_Properties/ph.tif")
water_storage_raster <- rast("Code/data/Soil_Properties/water_storage.tif")

# Check matching crs
print(crs(pH_raster) == crs(fia_with_state)) 
print(crs(water_storage_raster) == crs(fia_with_state)) 

# Extract soils at points
extracted_pH <- terra::extract(pH_raster, vect(fia_with_state))
extracted_water_storage <- terra::extract(water_storage_raster, vect(fia_with_state))

pH_plt <- bind_cols(fia_with_state, extracted_pH %>% 
                          select(-ID)) %>%
  filter(!is.na(ph)) #NA pH = generally in water bodies (lakes)

# Find points with NA soil - generally in small water bodies 
# (too few to come up with protocol so just going to remove)
pH_NA <- bind_cols(fia_with_state, extracted_pH %>% 
                      select(-ID)) %>%
  filter(is.na(ph)) # (33)
# mapview(pH_NA)

# Add to the pltIDs that must be removed
exclude_plt <- c(exclude_plt, pH_NA$pltID)

# Do the same for Avail. Water Holding Capacity (water_storage)
water_storage_plt <- bind_cols(fia_with_state, extracted_water_storage %>% 
                                 select(-ID)) %>%
  filter(!(pltID %in% exclude_plt))

# Combine soil data
soil_plt <- pH_plt %>%
  select(-STUSPS) %>%
  st_join(water_storage_plt) %>%
  select(-pltID.y) %>%
  select(-STUSPS) %>%
  rename(pH = ph,
         pltID = pltID.x) %>%
  st_drop_geometry() %>%
  distinct(pltID, .keep_all = TRUE)

# Check for duplicate plot IDs
unique(duplicated(soil_plt$pltID)) 

# Save
write.csv(soil_plt, "Code/data/Soil_Properties/soil_points_all.csv", row.names = F)

# Final plot locations/coords --------------------------------------------------

fia_plot_coords <- plot_coords %>%
  filter(!(pltID %in% exclude_plt)) %>% #exclude the "invalid" plots found above
  ungroup() %>%
  mutate(X = st_coordinates(.)[,1],
         Y = st_coordinates(.)[,2]) %>%
  st_drop_geometry() %>%
  select(pltID, X, Y)

# Generate climate data: PRISM ------------------------------------------------

layers <- c("vpdmin", "vpdmax", "ppt") #"ppt", "tmean", "tmin", "tmax", "tdmean"

base_dir <- "Code/data/PRISM/"

# Create a list to store the final growing season rasters
gs_results <- list()

for(layer in layers) {
  all_folders <- list.dirs(base_dir, recursive = FALSE)
  
  # Filter for folders matching the current layer AND months 04-10
  gs_folders <- all_folders[grepl(layer, all_folders) & grepl("2020(0[4-9]|10)", all_folders)]
  
  # Find the .tif file inside each of those filtered folders
  gs_files <- sapply(gs_folders, function(d) {
    list.files(d, pattern = "\\.tif$", full.names = TRUE)
  })
  
  # Load as rast and calculate the mean over growing season
  gs_stack <- rast(as.character(gs_files))
  gs_mean <- mean(gs_stack)
  
  # Add to list
  gs_results[[layer]] <- gs_mean
}

# Combine both growing season means into one SpatRaster/stack
final_gs_stack <- rast(gs_results)

# Extract point value for each layer (and keep point info)
coord_pts <- plot_coords %>%
  filter(!(pltID %in% exclude_plt)) #exclude the "invalid" plots

# NB specify terra:: as dplyr also has an extract function!
prism_pts <- terra::extract(final_gs_stack, vect(coord_pts), bind=T) 
prism_plt = as.data.frame(prism_pts, geom="XY") %>%
  select(-x, -y) %>%
  distinct(pltID, .keep_all = TRUE)

# Check for duplicate plot IDs
unique(duplicated(prism_plt$pltID))

# Save
write.csv(prism_plt, "Code/data/PRISM/FIA_PRISM_Points.csv", row.names = F)

# Percentage cover of Mesophyte species -----------------------------------

mesocd <- c(316, 318, 531, 371, 372, 373, 375, 379, 762, 621, 693)

load("Code/data/TPA-byPlot-ALL/tpa_byPlot_ALL.rda")
mean_tpa_byPlot <- output.tpa.all.bySpecies %>%
  filter(pltID %in% unique(combined_df$pltID)) %>%
  group_by(pltID) %>%
  summarise(Mean_TPA = mean(TPA, na.rm=T),
            Mean_BAA = mean(BAA, na.rm=T))

meso_tpa_byPlot <- output.tpa.all.bySpecies %>%
  filter(pltID %in% unique(combined_df$pltID)) %>%
  mutate(MESO = if_else(SPCD %in% mesocd, 1, 0)) %>%
  filter(MESO == 1) %>%
  group_by(pltID) %>%
  summarise(Mean_MESO_TPA = mean(TPA, na.rm=T),
            Mean_MESO_BAA = mean(BAA, na.rm=T))

meso_byPlot <- combined_df %>%
  filter(!(pltID %in% exclude_plt)) %>%
  left_join(mean_tpa_byPlot, by = "pltID") %>%
  left_join(meso_tpa_byPlot, by = "pltID") %>%
  replace_na(list(Mean_MESO_TPA  = 0, Mean_MESO_BAA = 0)) %>%
  mutate(Prop_Meso_TPA = Mean_MESO_TPA/Mean_TPA,
         Prop_Meso_BAA = Mean_MESO_BAA/Mean_BAA)

meso_na <- meso_byPlot %>%
  filter(is.na(Mean_TPA)) %>%
  group_by(pltID) %>% 
  left_join(fsi_plot_df %>%
              select(pltID, PLT_CN) %>%
              group_by(pltID) %>%
              slice_head(), by = "pltID")

write.csv(meso_na, "Code/data/Missing_TPA_byPlot.csv", row.names = F)

fsi_plot_df %>%
  select(pltID, PLT_CN)

meso_byPlot %>%
filter(if_any(everything(), is.na))

meso_na_coords <- meso_na %>%
  st_as_sf(coords = c("LON", "LAT"), crs = 4269)
mapview(meso_na_coords)

# Bring all covs together -------------------------------------------------

fsi_plot_covs <- combined_df %>%
  filter(!(pltID %in% exclude_plt)) %>%
  left_join(soil_plt, by = c("pltID")) %>%
  left_join(prism_plt, by = c("pltID")) %>%
  ungroup() %>%
  mutate(MEAN_STDAGE = round(MEAN_STDAGE, 0)) %>%
  filter(!if_any(everything(), is.na)) # some plots had NA for ELEV

str(fsi_plot_covs)

any(is.na(fsi_plot_covs))

# Save
write.csv(fsi_plot_covs, "Code/data/FSI_plot_covs.csv")
save(fsi_plot_covs, file = 'Code/data/FSI-covariate-data.rda')
