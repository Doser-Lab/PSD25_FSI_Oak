# 03_summary.R: script to assess the results of the byPlot model. 
rm(list = ls())

library(dplyr)
library(MCMCvis)
library(ggplot2)
library(sf)
library(coda)

# Load in model data and results ------------------------------------------
load("data/spAbundance_data.rda")
sp.names <- dimnames(data.list$y)[[1]]
n.sp <- length(sp.names)
load("results/out_small_sfMsAbund_chain_1_3_factors_25000_samples_2026-09-07.rda")

# Basic convergence and model fit assessment ------------------------------
summary(beta.comm.samples)
plot(beta.comm.samples, density = FALSE)
plot(beta.samples, density = FALSE)

MCMCplot(beta.samples, ref_ovl = TRUE)

beta.quants <- apply(beta.samples, 2, quantile, c(0.025, 0.5, 0.975))
t(beta.quants)

summary(tau.sq.samples)

# Fitted vs. true
for (i in 1:n.sp) {
  keep_indx <- which(!is.na(data.list$y[i, ]))
  tmp <- y.rep.quants[2, i, keep_indx]
  plot(data.list$y[i, keep_indx], tmp, pch = 19)
  abline(0, 1)
  print(paste0("Species ", sp.names[i], ": ", cor(data.list$y[i, keep_indx], tmp)))
  Sys.sleep(1)
}

# Residuals vs. fitted values
for (i in 1:n.sp) {
  keep_indx <- which(!is.na(data.list$y[i, ]))
  fitted_vals <- y.rep.quants[2, i, keep_indx]
  resids <- data.list$y[i, keep_indx] - fitted_vals
  plot(fitted_vals, resids, pch = 19)
  abline(0, 0)
  Sys.sleep(1)
}
# Residuals vs. fitted values are somewhat variable across the different species, 
# but the general pattern is a common pattern observed when modeling forest inventory
# data: large values are underpredicted and small values are overpredicted. This 
# relates to the fact that the extremes of the FSI data distribution are greater 
# than what is expected of the Gaussian model. However, the general pattern for 
# the bulk of the data is quite good. 

# Plotting the spatial factors --------------------------------------------
coords_sf <- st_as_sf(as.data.frame(data.list$coords), 
                      coords = c("X", "Y"), 
                      crs = 5070)

plot_sf <- coords_sf
plot_sf$w.1 <- w.means[1, ]
plot_sf$w.2 <- w.means[2, ]
plot_sf$w.3 <- w.means[3, ]


ggplot(data = plot_sf) + 
  geom_sf(aes(col = w.3)) + 
  scale_color_binned(type = "viridis")
