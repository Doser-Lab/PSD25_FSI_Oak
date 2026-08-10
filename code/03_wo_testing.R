rm(list = ls())
library(rFIA)

# Calculate FSI for white oak for a specific ecoregion that is giving problems in the 
# ecoregion/size-class estimation

# Check computer and set directory appropriately. Change as needed
machine.name <- Sys.info()['nodename']
if (machine.name %in% c('pop-os', 'FLANNEL')) { # Jeff's computers
  data_dir <- '~/Dropbox/FIA_Data/'
} else { # Michelle's computer
  data_dir <- 'C:/Users/mpretor/Dropbox/NCSU/Ongoing_Projects/Oak_FSI_Maya/Github/Code/data/FIA_Data/'
}

states <- c('AR','OK', 'KS', 'MS')

fia_data <- readFIA(dir = data_dir,
                    states = states,
                    inMemory = TRUE)

# FSI ---------------------------------------------------------------------
# Ecoprovince to test: M223
betas <- readRDS("results/FSI-Regional/alba_betas.rds")
wo_spcd <- 802

tpa_ests <- tpa(db = fia_data, treeDomain = SPCD == wo_spcd, 
                areaDomain = ECOPROVCD == "M223P") 

tpa_total_ests <- tpa(db = fia_data,
                      areaDomain = ECOPROVCD == "M223P") 

# FSI is taking way longer than tpa for some reason.... 
fsi_ests <- fsi(db = fia_data, treeDomain = SPCD == wo_spcd, 
                areaDomain = ECOPROVCD == "M223P", 
                scaleBy = FORTYPCD, useSeries = TRUE, betas = betas, 
                nCores = 5)
