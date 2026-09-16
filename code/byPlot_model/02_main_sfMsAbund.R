# 02_main_sfMsAbund.R: runs the spatially-explicit joint species distribution 
#                      model for the 28 oak species.  
# Author: Jeffrey W. Doser and Michelle Pretorius

rm(list = ls())
library(spAbundance)

# HPC indexing for 3 independent chains
args <- commandArgs(trailingOnly = TRUE)

if (length(args) == 0) {
  chain_idx <- 1  # Default for local testing
} else {
  chain_idx <- as.numeric(args[1])
}

# Set seed based on chain index
set.seed(123 + chain_idx)

# Directories -------------------------------------------------------------

# Check computer and set directory appropriately. Change as needed
machine.name <- Sys.info()['nodename']
if (machine.name %in% c('FLANNEL')) { # Jeff's computers
  data_dir <- 'C://Users/jwdoser/Dropbox/PSD25/data/'
  out_dir <- 'C://Users/jwdoser/Dropbox/PSD25/results/'
} else { # Hazel
  data_dir <- "/share/doserlab/jwdoser/PSD25/data/"
  out_dir <- "/share/doserlab/jwdoser/PSD25/results/"
}


# Load spOccupancy formatted data -----------------------------------------

load(paste0(data_dir, 'spAbundance_data.rda'))
# Set NAs to 0s as needed for the ZI function to work properly. 
data.list$y[is.na(data.list$y)] <- 0
data.list$z[is.na(data.list$z)] <- 0

# Number of factors
n.factors <- 3

# Number of species
n.sp <- dim(data.list$y)[1]

# Model formula
formula <- ~ 
  scale(Prop_Meso_BAA) + 
  scale(pH) + 
  scale(water_storage) + 
  scale(ppt) +
  scale(vpdmax) + 
  scale(vpdmin) + 
  factor(PHYSCLCD)

# Priors 
# Convert coordinates to km for model fitting (currently in m)
data.list$coords <- data.list$coords / 1000
high.dist <- 2000
low.dist <- 50
priors.list <- list(beta.comm.normal = list(mean = 0, var = 10),
                    tau.sq.beta.ig = list(a = 0.1, b = 0.1),
                    tau.sq.ig = list(a = 0.001, b = 0.001), 
                    phi.unif = list(a = 3 / high.dist, b = 3 / low.dist)) 

# Tuning parameters. 
tuning.list <- list(phi = 0.5)

# Initial values
lambda.inits <- matrix(0, n.sp, n.factors) 
diag(lambda.inits) <- 1 
lambda.inits[lower.tri(lambda.inits)] <- rnorm(sum(lower.tri(lambda.inits)))

w.inits <- matrix(0, n.factors, ncol(data.list$y))

inits.list <- list(beta.comm = 0,               
                   tau.sq.beta = 1,
                   tau.sq = 0.5,
                   lambda = lambda.inits,       
                   w = w.inits)

# Quick Check Setup
n.chains     <- 1
n.batch      <- 1000   
batch.length <- 25     
n.burn       <- 10000
n.thin       <- 15   
# TODO: testing
# n.chains     <- 1
# n.batch      <- 10   
# batch.length <- 25     
# n.burn       <- 0
# n.thin       <- 1   
cov.model <- "exponential"
n.samples <- n.batch * batch.length

# Run the model -----------------------------------------------------------
out <- sfMsAbund(formula = formula,
                 data = data.list, priors = priors.list, inits = inits.list,
                 family = 'zi-Gaussian', cov.model = cov.model, n.batch = n.batch,
                 batch.length = batch.length, n.burn = n.burn, n.factors = n.factors,
                 accept.rate = 0.43, n.thin = n.thin, n.chains = n.chains,
                 n.neighbors = 5, n.report = 1, n.omp.threads = 1, verbose = TRUE)

# Save the results --------------------------------------------------------

save(out, file = paste0(out_dir, 'out_sfMsAbund_chain_', chain_idx, '_',
                        n.factors, '_factors_', n.samples, '_samples_', 
                        Sys.Date(), '.rda'))

# Save a small subset -----------------------------------------------------
beta.samples <- out$beta.samples
theta.samples <- out$theta.samples
lambda.samples <- out$lambda.samples
beta.comm.samples <- out$beta.comm.samples
tau.sq.samples <- out$tau.sq.samples
tau.sq.beta.samples <- out$tau.sq.beta.samples
mu.means <- apply(out$mu.samples, c(2, 3), mean)
mu.sds <- apply(out$mu.samples, c(2, 3), sd)
w.means <- apply(out$w.samples, c(2, 3), mean)
w.sds <- apply(out$w.samples, c(2, 3), sd)
y.rep.quants <- apply(out$y.rep.samples, c(2, 3), quantile, c(0.025, 0.5, 0.975))
save(beta.samples, theta.samples, lambda.samples, beta.comm.samples,
     tau.sq.beta.samples, mu.means, w.means, w.sds, mu.sds, y.rep.quants,
     tau.sq.samples, file = paste0(out_dir, 'out_small_sfMsAbund_chain_', chain_idx, '_', 
                                   n.factors, '_factors_', n.samples, '_samples_',
                                   Sys.Date(), '.rda'))
