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

data_dir <- 'data/FIA_Data/'

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

fia_data <- readFIA(dir = data_dir, 
                    states = states,
                    inMemory = FALSE)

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

# Abundance per ECOPROV for each species ----------------------------------

for(value in seq_along(oak_spcd)) {
  print(paste0('Currently on species ', value, 
               ' out of ', length(oak_spcd)))
  tpa.ecoprov <- tpa(db = fia_data,
                    grpBy = ECOPROVCD,
                    method = "ti", #default
                    treeDomain = SPCD == oak_codes_vector[value])
  
  #save data for each species to computer
  save(tpa.ecoprov,
       file = paste0("results/TPA-ECOPROV/",
                     names(oak_spcd)[value], '_tpa_ECOPROV.rda'))
  rm(tpa.ecoprov)
}