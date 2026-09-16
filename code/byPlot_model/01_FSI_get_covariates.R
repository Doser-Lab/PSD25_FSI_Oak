# 01_FSI_get_covariates.R: script to extract covariates for plot-level 
#                          modeling of FSI. 
# Author: Michelle Pretorius, Jeffrey W. Doser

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

# Set directories up front
fia_dir <- 'C://Users/jwdoser/Dropbox/FIA_Data/'
# Research directory
drive_dir <- "Z://"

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
                 tables = c('COND'))
  dat$COND <- dat$COND |>
    mutate(pltID = paste(UNITCD, STATECD, COUNTYCD, PLOT, sep = '_')) |>
    select(PLT_CN, INVYR, pltID, CONDID, COND_STATUS_CD, CONDPROP_UNADJ, PHYSCLCD)
  fia.COND.info[[i]] <- dat$COND
  rm(dat)
  gc()
}

# Get the predominant PHYSCLCD for each plot measurement. 
full_cond <- bind_rows(fia.COND.info) |> 
  filter(COND_STATUS_CD == 1) |>  # Only grab the forested conditions
  group_by(PLT_CN, pltID) |> 
  slice_max(CONDPROP_UNADJ) |> # Determine the largest forested condition. 
  ungroup()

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

fsi_plot_path <- "results/FSI-Plot/"

fsi_plot_df <- list.files(fsi_plot_path, "\\.rda$", full.names = TRUE) %>%
  lapply(function(f) {
    e <- new.env()
    load(f, envir = e)
    e[[ls(e)[1]]] %>%
      mutate(species = sub("_.*", "", tools::file_path_sans_ext(basename(f))))
  }) %>%
  bind_rows()
str(fsi_plot_df)

# Grab the most recent FSI measurement which is a weighted average of all previous
# FSI measurements at each site, with the weights indicated by REMPER.
mr_fsi_df <- fsi_plot_df %>%
  filter(!is.na(FSI)) %>% 
  mutate(cut = if_else(CURR_TPA == 0 & PREV_BAA == 0, 1, 0)) %>%
  filter(cut < 1) %>%
  group_by(pltID, species) %>%
  slice_max(YEAR) %>%
  ungroup()

# Join FSI and FIA plot/cond info
combined_df <- mr_fsi_df %>%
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

pH_raster <- rast(paste0(drive_dir, "oak_fsi/Soil_Properties/ph.tif"))
water_storage_raster <- rast(paste0(drive_dir, "oak_fsi/Soil_Properties/water_storage.tif"))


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
# (minimal number, so just removing)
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
write.csv(soil_plt, paste0(drive_dir, "oak_fsi/Soil_Properties/soil_points_all.csv"), row.names = F)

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

# Create a list to store the final growing season rasters
gs_results <- list()

for(layer in layers) {
  all_folders <- list.dirs(paste0(drive_dir, "oak_fsi/PRISM/"), recursive = FALSE)
  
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
write.csv(prism_plt, paste0(drive_dir, "oak_fsi/PRISM/FIA_PRISM_Points.csv"), row.names = F)

# Percentage cover of Mesophyte species -----------------------------------

mesocd <- c(316, 318, 531, 371, 372, 373, 375, 379, 762, 621, 693)

load(paste0(drive_dir, "oak_fsi/TPA-byPlot-ALL/tpa_byPlot_ALL.rda"))
sum_tpa_byPlot <- ests %>%
  filter(pltID %in% unique(combined_df$pltID)) %>%
  group_by(pltID) %>%
  summarise(Sum_TPA = sum(TPA, na.rm=T),
            Sum_BAA = sum(BAA, na.rm=T))

meso_tpa_byPlot <- ests %>%
  filter(pltID %in% unique(combined_df$pltID)) %>%
  mutate(MESO = if_else(SPCD %in% mesocd, 1, 0)) %>%
  filter(MESO == 1) %>%
  group_by(pltID) %>%
  summarise(Sum_MESO_TPA = sum(TPA, na.rm=T),
            Sum_MESO_BAA = sum(BAA, na.rm=T))

meso_byPlot <- combined_df %>%
  filter(!(pltID %in% exclude_plt)) %>%
  left_join(sum_tpa_byPlot, by = "pltID") %>%
  left_join(meso_tpa_byPlot, by = "pltID") %>%
  replace_na(list(Sum_MESO_TPA  = 0, Sum_MESO_BAA = 0)) %>%
  mutate(Prop_Meso_TPA = Sum_MESO_TPA/Sum_TPA,
         Prop_Meso_BAA = Sum_MESO_BAA/Sum_BAA)

meso_na <- meso_byPlot %>%
  filter(is.na(Sum_TPA)) %>%
  group_by(pltID) %>% 
  left_join(fsi_plot_df %>%
              select(pltID, PLT_CN) %>%
              group_by(pltID) %>%
              slice_head(), by = "pltID")

fsi_plot_df %>%
  select(pltID, PLT_CN)

meso_byPlot %>%
filter(if_any(everything(), is.na))

meso_na_coords <- meso_na %>%
  st_as_sf(coords = c("LON", "LAT"), crs = 4269)

mapview(meso_na_coords)


meso_plt <- meso_byPlot %>%
  select(pltID, Prop_Meso_BAA) |> 
  distinct()

# Bring all covs together -------------------------------------------------
# First get coordinates in the necessary matrix format
coords_df <- coord_pts |> 
  st_coordinates() |> 
  as.data.frame() |> 
  mutate(pltID = coord_pts$pltID)

# Next get the covariates
covs <- meso_plt |> 
  left_join(soil_plt, by = "pltID") |> 
  left_join(prism_plt, by = "pltID") |> 
  left_join(coords_df, by = "pltID") |> 
  filter(!if_any(everything(), is.na))

coords <- covs |> 
  select(X, Y) |> 
  as.matrix() 

# Now need to get the FSI species-specific data formatted in the right way.  
y_df_long <- combined_df |> 
  select(pltID, FSI, species)
y_df_wide <- y_df_long |> 
  pivot_wider(names_from = species, values_from = FSI) |> 
  filter(pltID %in% covs$pltID)

# Make sure order is correct
all.equal(y_df_wide$pltID, covs$pltID)

y <- y_df_wide |> 
  select(-pltID) |> 
  as.matrix()
# Create the z matrix, which is used to trick sfMsAbund into working for the ZI model.  
z <- y
z[z != 0] <- 1

# Get physiographic class for each plot -----------------------------------
find_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Determine the most common physiographic class for COND
phys_df <- full_cond |> 
  group_by(pltID) |> 
  summarize(PHYSCLCD = find_mode(PHYSCLCD)) |> 
  ungroup()


tmp <- full_cond |> 
  filter(pltID == covs$pltID[5])

covs <- covs |> 
  left_join(phys_df, by = 'pltID')

# Convert to a simple metric of mesic, xeric, or hydric
covs <- covs |> 
  mutate(PHYSCLCD = str_sub(as.character(PHYSCLCD), start = 1, end = 1)) |> 
  mutate(PHYSCLCD = case_when(PHYSCLCD == "1" ~ "xeric", 
                              PHYSCLCD == "2" ~ "mesic", 
                              PHYSCLCD == "3" ~ "hydric"))

# Format data for spAbundance ---------------------------------------------
data.list <- list(y = y * 100, 
                  covs = covs, 
                  coords = coords, 
                  z = z)

data.list$y <- t(data.list$y)
data.list$z <- t(data.list$z)

# Reorganize latent factors for better convergence and estimation of the spatial 
# factors. 
# Reorder species to aid in mixing of MCMC chains.
# Using 5 factors
sp.names <- dimnames(data.list$y)[[1]]
# 
start.sp <- c('rubra', 'virginiana', 'coccinea')
# Other species codes
indices <- rep(NA, length(start.sp))
for (i in 1:length(start.sp)) {
  indices[i] <- which(sp.names == start.sp[i])
}
indices.other <- 1:nrow(data.list$y)
indices.other <- indices.other[-indices]
# Create the ordered y data frame
data.list$y <- data.list$y[c(indices, indices.other), ]
data.list$z <- data.list$z[c(indices, indices.other), ]

# Remove plots with repeat coordinates 
bad.indices <- which(duplicated(data.list$coords))
data.list$y <- data.list$y[, -bad.indices]
data.list$coords <- data.list$coords[-bad.indices, ]
data.list$z <- data.list$z[, -bad.indices]
data.list$covs <- data.list$covs[-bad.indices, ]

save(data.list, file = 'data/spAbundance_data.rda')
