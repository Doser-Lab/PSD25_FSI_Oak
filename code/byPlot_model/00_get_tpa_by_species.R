# 00_get_tpa_by_species.R: script to calculate TPA by species at the individual 
#                          plot-level for use in generating covariates for the 
#                          plot-level model. 

rm(list = ls())
library(rFIA)
library(dplyr)
library(stringr)

fia_data_dir <- "C://Users/jwdoser/Dropbox/FIA_Data/"

cores <- 5

states <- c('TX', 'OK', 'KS', 'MN', 'IA', 'MO', 'AR', 'LA', 'WI', 'IL', 
            'MI', 'IN', 'OH', 'KY', 'TN', 'MS', 'AL', 'ME', 'NH', 'VT',
            'MA', 'RI', 'CT', 'NY', 'PA', 'NJ', 'DE', 'MD', 'WV', 'VA', 
            'NC', 'SC', 'GA', 'FL', 'NE', 'SD', 'ND')

fia_data <- readFIA(dir = fia_data_dir, 
                    states = states,
                    inMemory = FALSE)

# Only grab the most recent remeasurements. 
fia_data <- clipFIA(fia_data)

ests <- tpa(db = fia_data, bySpecies = TRUE, nCores = 5)


# Save to hard drive. 
save(ests, file = "results/tpa_by_species.rda")

# Filter for only Quercus
keep_indx <- which(str_starts(ests$SCIENTIFIC_NAME, pattern = "Quercus"))
oak_ests <- ests |> 
  slice(keep_indx) |> 
  arrange(desc(TPA))

oak_ests |> 
  arrange(desc(nPlots_TREE)) |> 
  print(n = 45)

# Technically, hemisphaerica and buckleyi fall in the scope of the TPA threshold, 
# but both resulted in instability of the FSI calculation due to insufficient 
# numbers of observations across multiple time periods and so those two species 
# were removed from the analysis. 

oak_spcd <- c("alba" = 802, "bicolor" = 804, "coccinea" = 806, 
              "ellipsoidalis" = 809, "falcata" = 812, "pagoda" = 813, 
              "imbricaria" = 817, "laevis" = 819, "laurifolia" = 820, 
              "lyrata" = 822, "macrocarpa" = 823, "marilandica" = 824, 
              "michauxii" = 825, "muehlenbergii" = 826, "nigra" = 827, 
              "texana" = 828, "palustris" = 830, "phellos" = 831, 
              "prinus" = 832, "rubra" = 833, "shumardii" = 834, 
              "stellata" = 835, "velutina" = 837, "virginiana" = 838, 
              "margarettiae" = 840, "incana" = 842)

keep_ests <- oak_ests |> 
  filter(SPCD %in% oak_spcd)

non_ests <- oak_ests |> 
  filter(!(SPCD %in% oak_spcd))
