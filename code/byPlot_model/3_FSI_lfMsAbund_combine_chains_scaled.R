# Set-up ------------------------------------------------------------------

rm(list = ls())
gc()
library(spAbundance)
library(coda)

set.seed(123)

# Directories
out.dir <- '/share/doserlab/mpretor/PSD25/results/'
data.dir <- '/share/doserlab/mpretor/PSD25/data/'

# Load spAbund formatted data and chains
load(paste0(data.dir, 'FSI_sfMsAbund_Data.rda'))
data$y <- data$y *100

load(paste0(out.dir, 'FSI_lfMsAbund_scaled_InitialRun-Chain-1-3-factors-150000-samples-2026-02-20.rda'))
out.1 <- out
load(paste0(out.dir, 'FSI_lfMsAbund_scaled_InitialRun-Chain-2-3-factors-150000-samples-2026-02-20.rda'))
out.2 <- out
load(paste0(out.dir, 'FSI_lfMsAbund_scaled_InitialRun-Chain-3-3-factors-150000-samples-2026-02-20.rda'))
out.3 <- out
rm(out)

# Function ----------------------------------------------------------------

combine.chains <- function(out.1, out.2, out.3) {
  out <- list()
  message(paste("MCMC beta"))
  beta.samples <- mcmc.list(out.1$beta.samples, 
                            out.2$beta.samples,
                            out.3$beta.samples)
  message(paste("MCMC beta.com"))
  beta.comm.samples <- mcmc.list(out.1$beta.comm.samples,
                                 out.2$beta.comm.samples,
                                 out.3$beta.comm.samples)
  message(paste("MCMC tau.sq"))
  tau.sq.samples <- mcmc.list(out.1$tau.sq.samples, 
                              out.2$tau.sq.samples,
                              out.3$tau.sq.samples)
  message(paste("MCMC tau.sq.beta"))
  tau.sq.beta.samples <- mcmc.list(out.1$tau.sq.beta.samples,
                                   out.2$tau.sq.beta.samples,
                                   out.3$tau.sq.beta.samples)
  
  message(paste("Rhats"))
  out$rhat$beta <- gelman.diag(beta.samples)$psrf[, 2]
  out$rhat$beta.comm <- gelman.diag(beta.comm.samples)$psrf[, 2]
  out$rhat$tau.sq <- gelman.diag(tau.sq.samples)$psrf[, 2]
  out$rhat$tau.sq.beta <- gelman.diag(tau.sq.beta.samples)$psrf[, 2]
  
  message(paste("Binding samples"))
  out$beta.samples <- rbind(out.1$beta.samples, 
                            out.2$beta.samples, 
                            out.3$beta.samples)
  out$beta.comm.samples <- rbind(out.1$beta.comm.samples, 
                                 out.2$beta.comm.samples, 
                                 out.3$beta.comm.samples)
  out$tau.sq.samples <- rbind(out.1$tau.sq.samples, 
                              out.2$tau.sq.samples, 
                              out.3$tau.sq.samples)
  out$tau.sq.beta.samples <- rbind(out.1$tau.sq.beta.samples, 
                                   out.2$tau.sq.beta.samples, 
                                   out.3$tau.sq.beta.samples)
  out$y.rep.samples <- rbind(out.1$y.rep.samples, 
                             out.2$y.rep.samples, 
                             out.3$y.rep.samples)
  out$like.samples <- rbind(out.1$like.samples, 
                            out.2$like.samples, 
                            out.3$like.samples)
  out$mu.samples <- rbind(out.1$mu.samples, 
                          out.2$mu.samples, 
                          out.3$mu.samples)
  out$w.samples <- rbind(out.1$w.samples, 
                         out.2$w.samples, 
                         out.3$w.samples)
  
  out$X <- out.1$X
  out$X.re <- out.1$X.re
  out$y <- out.1$y
  out$re.level.names <- out.1$re.level.names
  
  message(paste("ESS beta"))
  out$ESS$beta <- effectiveSize(out$beta.samples)
  message(paste("ESS beta.comm"))
  out$ESS$beta.comm <- effectiveSize(out$beta.comm.samples)
  message(paste("ESS tau.sq"))
  out$ESS$tau.sq <- effectiveSize(out$tau.sq.samples)
  message(paste("ESS tau.sq.beta"))
  out$ESS$tau.sq.beta <- effectiveSize(out$tau.sq.beta.samples)
  
  out$coords <- out.1$coords
  out$n.neighbors <- out.1$n.neighbors
  out$cov.model.indx <- out.1$cov.model.indx
  out$type <- out.1$type
  out$call <- out.1$call
  out$n.samples <- out.1$n.samples
  out$n.post <- out.1$n.post
  out$n.thin <- out.1$n.thin
  out$n.burn <- out.1$n.burn
  out$n.chains <- 3
  out$re.cols <- out.1$re.cols
  out$dist <- out.1$dist
  out$muRE <- out.1$muRE
  out$run.time <- out.1$run.time
  class(out) <- class(out.1)
  out
}

# Combine chains ----------------------------------------------------------

out.non.sp <- combine.chains(out.1, out.2, out.3)

# Save summary output for combined chains
message(paste("Save summary"))
sink(paste0(out.dir, "FSI_lfMsAbund_Full_Scaled-combined-chains-summary-",
            Sys.Date(), ".txt"))
summary(out.non.sp)
sink()

message(paste("Save full"))
# Save full model - will be too large for local use but if need on HPC later
save(out.non.sp, file = paste0(out.dir,'FSI_lfMsAbund_scaled-full-combined.rda'))

# Remove large items for RAM
rm(out.1, out.3, out.2)
gc()

# Extract subset of posteriors for local testing --------------------------
message(paste("Extract subset"))
beta_all <- out.non.sp$beta.samples
beta.comm_all <- out.non.sp$beta.comm.samples
tau.sq_all <- out.non.sp$tau.sq.samples
tau.sq.beta_all <- out.non.sp$tau.sq.beta.samples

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