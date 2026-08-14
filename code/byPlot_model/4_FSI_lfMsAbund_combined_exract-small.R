rm(list = ls())
gc()
library(spAbundance)
library(coda)

set.seed(123)

# Directories
out.dir <- '/share/doserlab/mpretor/PSD25/results/'
data.dir <- '/share/doserlab/mpretor/PSD25/data/'

load(paste0(out.dir, 'FSI_lfMsAbund_scaled-full-combined.rda'))
print(str(out.non.sp))

beta_all <- out.non.sp$beta.samples
beta.comm_all <- out.non.sp$beta.comm.samples
tau.sq_all <- out.non.sp$tau.sq.samples
tau.sq.beta_all <- out.non.sp$tau.sq.beta.samples

message(paste("w.samples random sample"))
print(dim(out.non.sp$w.samples))
random_indices <- sample(1:dim(out.non.sp$w.samples)[2], size = 1000, replace = FALSE)
w_subset <- out.non.sp$w.samples[, random_indices]

y.rep.quants <- apply(out.non.sp$y.rep.samples^2, 2, quantile, c(0.025, 0.5, 0.975))
y.rep.means <- apply(out.non.sp$y.rep.samples^2, 2, mean)
y.rep.sd <- apply(out.non.sp$y.rep.samples^2, 2, sd)

message(paste("Save subset"))
save(beta_all, beta.comm_all, tau.sq_all, tau.sq.beta_all, 
     y.rep.quants, y.rep.means, y.rep.sd, 
     w_subset,
     file = paste0(out.dir, 'FSI_lfMsAbund_Combined_Full_Scaled-small', 
                   Sys.Date(), '.rda'))