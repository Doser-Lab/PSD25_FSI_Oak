# fsi_testing.R: script to test that FSI is working properly
rm(list = ls())
library(dplyr)
library(rFIA)

db <- readFIA(dir = "C:/Users/jwdoser/Dropbox/FIA_Data/", states = "Nc")

curr_spcd <- 802

db_mr <- clipFIA(db)

ests <- fsi(db = db, bySpecies = TRUE, useSeries = TRUE, mostRecent = TRUE)


ests_2 <- fsi(db = db, useSeries = TRUE, mostRecent = TRUE, treeDomain = SPCD == curr_spcd)

tpa_ests <- tpa(db = db_mr, treeDomain = SPCD == curr_spcd)

tpa_plots <- tpa(db = db_mr, treeDomain = SPCD == curr_spcd, byPlot = TRUE)

fsi_plots <- fsi(db = db_mr, useSeries = TRUE, mostRecent = TRUE, treeDomain = SPCD == curr_spcd, 
                 byPlot = TRUE)

fsi_plots <- fsi_plots |> 
  filter(!is.na(PERC_FSI))

tpa_plots <- tpa_plots |> 
  filter(TPA > 0)

# Which PLT_CNss are not in FSI that are in TPA. 
bad_plots <- which(!(tpa_plots$PLT_CN %in% fsi_plots$PLT_CN))

plot_data <- db$PLOT |> 
  filter(CN %in% tpa_plots$PLT_CN[bad_plots]) 

# Differences between the number of plots TPA shows vs. fsi appears to strictly be 
# because some plots used in TPA were not a remeasurement of any plot. 