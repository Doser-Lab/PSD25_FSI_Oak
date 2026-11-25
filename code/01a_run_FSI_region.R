# 01a_run_FSI_region.R: script to calculate regional FSI values for all 
#                       26 oak species. 
# Authors: Michelle Pretorius, Maya Shaver, Jeffrey W. Doser
rm(list = ls())

library(rFIA)

cores <- 1

# Download and read FIA data ----------------------------------------------

options(timeout = 7200)

# Check computer and set directory appropriately. Change as needed
machine.name <- Sys.info()['nodename']
if (machine.name %in% c('pop-os', 'FLANNEL')) { # Jeff's computers
  data_dir <- '~/Dropbox/data/fia/'
  out_dir <- 'results/'
} else if (machine.name == "FIZZY") { # Michelle's computer
  data_dir <- 'C:/Users/mpretor/Dropbox/NCSU/Ongoing_Projects/Oak_FSI_Maya/Github/Code/data/FIA_Data/'
} else { # Hazel
  data_dir <- "/share/doserlab/jwdoser/PSVD25/data/"
  out_dir <- "/share/doserlab/jwdoser/PSVD25/results/"
}

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')
# TODO: testing
# states <- c('KY', 'NC', 'NY', 'SD', 'OK')

fia_data <- readFIA(dir = data_dir, 
                    states = states,
                    inMemory = FALSE)

# FSI ---------------------------------------------------------------------

# Oak species used for study
oak_spcd <- c("alba" = 802, "bicolor" = 804, "coccinea" = 806, 
              "ellipsoidalis" = 809, "falcata" = 812, "pagoda" = 813, 
              "imbricaria" = 817, "laevis" = 819, "laurifolia" = 820, 
              "lyrata" = 822, "macrocarpa" = 823, "marilandica" = 824, 
              "michauxii" = 825, "muehlenbergii" = 826, "nigra" = 827, 
              "texana" = 828, "palustris" = 830, "phellos" = 831, 
              "prinus" = 832, "rubra" = 833, "shumardii" = 834, 
              "stellata" = 835, "velutina" = 837, "virginiana" = 838, 
              "margarettiae" = 840, "incana" = 842)

# FSI across the entire region for each species ----------------
# TODO: note the start point here. 
for (value in 2:length(oak_spcd)) {
  print(paste0('Regional FSI: currently on species ', value, 
               ' out of ', length(oak_spcd)))

  # Run FSI and export betas for use in all subsequent FSI calculations. 
  # Only need to determine betas once. 
  if (value == 1) {
    fsi_total <- fsi(db = fia_data,
                     nCores = cores,
                     method = "TI",
                     scaleBy = c(FORTYPCD), 
                     useSeries = TRUE, 
                     mostRecent = TRUE, 
                     treeDomain = SPCD == oak_spcd[value], 
                     returnBetas = TRUE, normalFilter = FALSE, 
                     disturbFilter = TRUE)
    # Export betas
    betas <- fsi_total$betas
    saveRDS(betas, 
            file = paste0(out_dir, "betas.rds"))
    # Export regional FSI values. 
    vals <- fsi_total$results
    save(vals, 
         file = paste0(out_dir, "FSI-Regional/", 
                       names(oak_spcd)[value], '_fsi_reg.rda'))
  } else {

    betas <- readRDS(paste0(out_dir, 'betas.rds'))

    fsi_total <- fsi(db = fia_data,
                     nCores = cores,
                     method = "TI",
                     scaleBy = c(FORTYPCD), 
                     useSeries = TRUE, 
                     mostRecent = TRUE, 
                     treeDomain = SPCD == oak_spcd[value], 
                     betas = betas, normalFilter = FALSE, 
                     disturbFilter = TRUE)
    save(fsi_total, 
         file = paste0(out_dir, "FSI-Regional/", 
                       names(oak_spcd)[value], '_fsi_reg.rda'))

  }
  rm(fsi_total)
  gc()
}

