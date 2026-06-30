# Clear environment and free up unused memory
rm(list = ls())
gc()

# Load in packages
library(rFIA)
library(dplyr)
library(parallel)

cores <- 1

# Download and read FIA data ----------------------------------------------

options(timeout = 7200)

data_dir <- 'C:/Users/mpretor/Dropbox/NCSU/Ongoing_Projects/Oak_FSI_Maya/Github/Code/data/FIA_Data/'

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

fia_data <- readFIA(dir = data_dir, 
                    states = states,
                    inMemory = FALSE)

# fia_data$PLOT$PLT_CN <- fia_data$PLOT$CN

# FSI ---------------------------------------------------------------------

# Oak species used for study
oak_spcd <- list(
  alba = (802),
  bicolor = (804),
  coccinea = (806),
  ellipsoidalis = (809),
  falcata = (812),
  pagoda = (813),
  imbricaria = (817),
  laevis = (819),
  laurifolia = (820),
  lyrata = (822),
  macrocarpa = (823),
  marilandica = (824),
  michauxii = (825),
  muehlenbergii = (826),
  nigra = (827),
  texana = (828),
  palustris = (830),
  phellos = (831),
  prinus = (832),
  rubra = (833),
  shumardii = (834),
  stellata = (835),
  velutina = (837),
  virginiana = (838),
  margarettiae = (840),
  minima = (841),
  incana = (842))

results <- vector("list", length(oak_spcd)) # initialize list
oak_codes_vector <- unlist(oak_spcd) # convert to vector

# FSI across the entire region for each species ----------------
for(value in seq_along(oak_spcd)) {
  print(paste0('Regional FSI: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  fsi_total <- fsi(db = fia_data,
                   nCores = cores,
                   method = "ti",
                   scaleBy = c(FORTYPCD), 
                   useSeries = TRUE, 
                   mostRecent = TRUE, 
                   returnBetas = TRUE, 
                   treeDomain = SPCD == oak_codes_vector[value])
  
  betas <- fsi_total$betas
  
  saveRDS(betas, 
          file = paste0("results/FSI-Regional/", 
                        names(oak_spcd)[value], '_betas.rds'))
  
  save(fsi_total, 
       file = paste0("results/FSI-Regional/", 
                     names(oak_spcd)[value], '_fsi_reg.rda'))
  
  rm(betas)
  rm(fsi_total)
  gc()
}

# FSI by size class for each species ----------------
for(value in seq_along(oak_spcd)) {
  print(paste0('FSI by size class: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  
  current_betas <- readRDS(paste0("results/FSI-Regional/", 
                                  names(oak_spcd)[value], '_betas.rds'))
  
  fsi_sc <- fsi(db = fia_data,
                nCores = cores,
                method = "ti",
                scaleBy = c(FORTYPCD),
                useSeries = TRUE,
                mostRecent = TRUE,
                betas = current_betas,
                grpBy = (SPSC),
                treeDomain = SPCD == oak_codes_vector[value])
  
  save(fsi_sc, 
       file = paste0("results/FSI-SizeClass/", 
                     names(oak_spcd)[value], '_fsi_sc.rda'))
  
  rm(current_betas)
  rm(fsi_sc)
  gc()
}

# FSI grouped by ECOSUBCD for each species ---------------------
for(value in seq_along(oak_spcd)) {
  print(paste0('FSI by ECOSSUB: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  
  current_betas <- readRDS(paste0("results/FSI-Regional/", 
                                  names(oak_spcd)[value], '_betas.rds'))
  
  fsi_ecosub <- fsi(db = fia_data,
                    nCores = cores,
                    method = "ti",
                    scaleBy = c(FORTYPCD),
                    useSeries = TRUE,
                    mostRecent = TRUE,
                    betas = current_betas,
                    grpBy = (ECOSUBCD),
                    treeDomain = SPCD == oak_codes_vector[value])
  
  save(fsi_ecosub,
       file = paste0("results/FSI-ECOSUB/",
                     names(oak_spcd)[value], '_fsi_ecosub.rda'))
  
  rm(current_betas)
  rm(fsi_ecosub)
  gc()
}

# FSI for each species for each plot ---------------------------
for(value in seq_along(oak_spcd)) {
  print(paste0('FSI byPlot: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  
  current_betas <- readRDS(paste0("results/FSI-Regional/", 
                                  names(oak_spcd)[value], '_betas.rds'))
  
  fsi_plot <- fsi(db = fia_data,
                  nCores = cores,
                  method = "ti",
                  scaleBy = c(FORTYPCD),
                  byPlot = TRUE,
                  useSeries = TRUE,
                  mostRecent = TRUE,
                  betas = current_betas,
                  treeDomain = SPCD == oak_codes_vector[value])
  
  save(fsi_plot,
       file = paste0("results/FSI-Plot/",
                     names(oak_spcd)[value], '_fsi_plot.rda'))
  
  rm(current_betas)
  rm(fsi_plot)
  gc()
}

# FSI by ECOPROVCD AND size class for each species ----------------
for(value in seq_along(oak_spcd)) {
  print(paste0('FSI by ECOPROV and size class: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  
  current_betas <- readRDS(paste0("results/FSI-Regional/", 
                                  names(oak_spcd)[value], '_betas.rds'))
  
  fsi_ecoprov <- fsi(db = fia_data,
                     method = "ti",
                     scaleBy = c(FORTYPCD),
                     useSeries = TRUE,
                     mostRecent = TRUE,
                     betas = current_betas,
                     grpBy = c(ECOPROVCD, SPSC),
                     treeDomain = SPCD == oak_codes_vector[value],
                     nCores = cores)
  
  save(fsi_ecoprov, 
       file = paste0("results/FSI-SizeClass-ECOPROV/", 
                     names(oak_spcd)[value], '_fsi_sc_ecoprov.rda'))
  
  rm(current_betas)
  rm(fsi_ecoprov)
  gc()
}

# FSI by ECOPROVCD for each species ----------------
for(value in seq_along(oak_spcd)) {
  print(paste0('FSI by ECOPROV: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  
  current_betas <- readRDS(paste0("results/FSI-Regional/", 
                                  names(oak_spcd)[value], '_betas.rds'))
  
  fsi_ecoprov <- fsi(db = fia_data,
                     method = "ti",
                     scaleBy = c(FORTYPCD),
                     useSeries = TRUE,
                     mostRecent = TRUE,
                     betas = current_betas,
                     grpBy = c(ECOPROVCD),
                     nCores = cores)
  
  save(fsi_ecoprov, 
       file = paste0("results/FSI-ECOPROV/", 
                     names(oak_spcd)[value], '_fsi_ecoprov.rda'))
  
  rm(current_betas)
  rm(fsi_ecoprov)
  gc()
}
