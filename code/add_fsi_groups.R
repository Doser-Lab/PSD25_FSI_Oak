# Set-up ------------------------------------------------------------------

rm(list = ls())
gc()

library(rFIA)
library(data.table)
library(dplyr)
library(tidyr)
library(stringr)

# FIA data ----------------------------------------------------------------

options(timeout = 7200)
cores = 1
fia_dir <- ('data/FIA_Data/')

# US states of interest
states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL',
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT', 
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA',
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

# List of species
oak_spcd <- c(alba = (802), bicolor = (804), coccinea = (806),
              ellipsoidalis = (809), falcata = (812), pagoda = (813),
              imbricaria = (817), laevis = (819), laurifolia = (820),
              lyrata = (822), macrocarpa = (823), marilandica = (824),
              michauxii = (825), muehlenbergii = (826), nigra = (827),
              texana = (828), palustris = (830), phellos = (831),
              prinus = (832), rubra = (833), shumardii = (834),
              stellata = (835), velutina = (837), virginiana = (838),
              margarettiae = (840), minima = (841), incana = (842))


# Create size classes -----------------------------------------------------

## Step 1: Get the relevant trees and conditions ---------------------------

small.fia.COND <- vector('list', length(states)) 
small.fia.TREE <- vector('list', length(states)) 

for (i in 1:length(states)) {
  print(paste0("Currently on state ", i, " out of ", length(states)))
  # Read in data for current state, only read in TREE and COND tables
  dat <- readFIA(dir = fia_dir, 
                 states = states[i], 
                 nCores = cores, 
                 tables = c('TREE', 'COND'))
  # Filter TREE to only include species of interest
  dat$TREE <- dat$TREE %>%
    filter(SPCD %in% oak_spcd)
  # Remove unnecessary columns
  dat$TREE <- dat$TREE %>%
    select(PLT_CN, DIA, CONDID, STATUSCD, SPCD, CN)
  dat$COND <- dat$COND %>%
    select(PLT_CN, CONDID, SITECLCD)
  small.fia.COND[[i]] <- dat$COND
  small.fia.TREE[[i]] <- dat$TREE
  rm(dat)
  gc()
}

# Make one big COND table and one big TREE table
TREE <- do.call('rbind', small.fia.TREE)
COND <- do.call('rbind', small.fia.COND)

## Step 2: Calculate size class percentiles for all the trees --------------

spPercentiles <- TREE %>%
  left_join(COND, by = c('PLT_CN', 'CONDID')) %>%
  filter(!is.na(DIA)) %>% # Only trees with a diameter measurement
  filter(STATUSCD == 1) %>% # Only live trees
  group_by(SPCD, SITECLCD) %>%
  mutate(SPSC = percent_rank(DIA), 
         SPSC = case_when(SPSC >= 1 ~ .9999, 
                          TRUE ~ SPSC)) %>%
  ungroup() %>%
  select(CN, SPSC)

# Make the size classes
spPercentiles$SPSC <- makeClasses(spPercentiles$SPSC,
                                  lower = 0, 
                                  interval = .1, numLabs = TRUE) + .05

## Step 3: Connect the size classes to the FIA database tables -------------
for (i in 1:length(states)) {
  print(paste0("Currently on state ", i, " out of ", length(states)))
  # Read in data for current state, only read in TREE table
  dat <- readFIA(dir = fia_dir, 
                 states = states[i], 
                 nCores = cores, 
                 tables = c('TREE'))
  if ('SPSC' %in% names(dat$TREE)) next
  dat$TREE <- left_join(dat$TREE, spPercentiles, by = 'CN')
  fwrite(dat$TREE, file = paste0('data/FIA_Data/',
                                 states[i], '_TREE.csv'))
  rm(dat)
  gc()
}

# Create ECOPROV groupings ------------------------------------------------

# Add in "DIVISION" column to PLOTGEOM + PLOTSNAP tables for each state
for (i in 1:length(states)) {
  print(paste0("Currently on state ", i, " out of ", length(states)))
  
  # Read in PLOTSNAP + PLOTSNAPGEOM tables
  dat <- readFIA(dir = fia_dir, 
                 states = states[i],
                 tables = c('PLOTGEOM', 'PLOTSNAP'))
  
  # provinces and divisions codes are just "rounded" versions of subsections:
  # i.e., subsection < province < division
  dat$PLOTGEOM <- dat$PLOTGEOM %>%
    mutate(ECOPROVCD = as.character(str_sub(ECOSUBCD, end = -3)), #trim subsection letters
           ECODIVCD = str_replace(ECOPROVCD, ".$", "0"), #round down to division
           ECOPROVCD = paste0(ECOPROVCD, "P"), #add letters to end to force CD to be character
           ECODIVCD = paste0(ECODIVCD, "D")) %>% 
    mutate(across(c(ECOPROVCD, ECODIVCD), as.character))
  
  # save as new $PLOTGEOM csv for each state
  fwrite(dat$PLOTGEOM, file = paste0('data/FIA_Data/',
                                     states[i], '_PLOTGEOM.csv'))
  
  # Repeat for PLOTSNAP tables (don't think this is necessary... but being extra careful)
  dat$PLOTSNAP <- dat$PLOTSNAP %>%
    mutate(ECOPROVCD = as.character(str_sub(ECOSUBCD, end = -3)),
           ECODIVCD = str_replace(ECOPROVCD, ".$", "0"),
           ECOPROVCD = paste0(ECOPROVCD, "P"),
           ECODIVCD = paste0(ECODIVCD, "D")) %>% 
    mutate(across(c(ECOPROVCD, ECODIVCD), as.character))
  
  # save as new $PLOTSNAP csv for each state
  fwrite(dat$PLOTSNAP, file = paste0('data/FIA_Data/',
                                     states[i], '_PLOTSNAP.csv'))
  rm(dat) # to save RAM
  gc()
}

