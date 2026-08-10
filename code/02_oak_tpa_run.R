# Clear environment and free up unused memory
rm(list = ls())
gc()

# Load in packages
library(rFIA)
library(dplyr)

cores <- 5

# Download and read FIA data ----------------------------------------------

# Check computer and set directory appropriately. Change as needed
machine.name <- Sys.info()['nodename']
if (machine.name %in% c('pop-os', 'FLANNEL')) { # Jeff's computers
  data_dir <- '~/Dropbox/FIA_Data/'
} else { # Michelle's computer
  data_dir <- 'C:/Users/mpretor/Dropbox/NCSU/Ongoing_Projects/Oak_FSI_Maya/Github/Code/data/FIA_Data/'
}

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

fia_data <- readFIA(dir = data_dir, 
                    states = states,
                    inMemory = FALSE)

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

# Abundance per ECOPROV for each species ----------------------------------
tpa.ecoprov <- tpa(db = fia_data,
                    grpBy = ECOPROVCD,
                    method = "ti", #default
                    bySpecies = TRUE, 
                    treeDomain = SPCD %in% oak_spcd)
save(tpa.ecoprov, file = "results/tpa_by_species.rda")
