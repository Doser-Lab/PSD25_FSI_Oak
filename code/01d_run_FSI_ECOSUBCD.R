# 01d_run_FSI_ECOSUBCD.R: script to calculate ecosubsection-specific FSI values 
#                     for all 26 oak species. 
# Authors: Michelle Pretorius, Maya Shaver, Jeffrey W. Doser
rm(list = ls())

library(rFIA)

cores <- 5

# Download and read FIA data ----------------------------------------------

options(timeout = 7200)

# Check computer and set directory appropriately. Change as needed
machine.name <- Sys.info()['nodename']
if (machine.name %in% c('pop-os', 'FLANNEL')) { # Jeff's computers
  data_dir <- '~/Dropbox/FIA_Data/'
  out_dir <- 'results/'
} else if (machine.name == "FIZZY") { # Michelle's computer
  data_dir <- 'C:/Users/mpretor/Dropbox/NCSU/Ongoing_Projects/Oak_FSI_Maya/Github/Code/data/FIA_Data/'
} else { # Hazel
  data_dir <- "/share/doserlab/jwdoser/PSD25/data/"
  out_dir <- "/share/doserlab/jwdoser/PSD25/results/"
}

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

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
              "margarettiae" = 840, "incana" = 842, "hemisphaerica" = 8449, 
              "buckleyi" = 8513)

# FSI grouped by ECOSUBCD for each species ---------------------
for (value in 1:length(oak_spcd)) {
  print(paste0('FSI by ECOSSUB: currently on species ', value, 
               ' out of ', length(oak_spcd)))
  
  current_betas <- readRDS(paste0(out_dir, "FSI-Regional/", 
                                  names(oak_spcd)[value], '_betas.rds'))
  
  fsi_ecosub <- fsi(db = fia_data,
                    nCores = cores,
                    method = "TI",
                    scaleBy = c(FORTYPCD),
                    useSeries = TRUE,
                    mostRecent = TRUE,
                    betas = current_betas,
                    grpBy = (ECOSUBCD),
                    treeDomain = SPCD == oak_spcd[value])
  
  save(fsi_ecosub,
       file = paste0(out_dir, "FSI-ECOSUB/",
                     names(oak_spcd)[value], '_fsi_ecosub.rda'))
  
  rm(current_betas)
  rm(fsi_ecosub)
  gc()
}

