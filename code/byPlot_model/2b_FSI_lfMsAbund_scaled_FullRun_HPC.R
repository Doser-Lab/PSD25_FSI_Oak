# Set up ------------------------------------------------------------------

rm(list = ls())
library(spAbundance)
library(spOccupancy)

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

out.dir <- '/share/doserlab/mpretor/PSD25/results/'
data.dir <- '/share/doserlab/mpretor/PSD25/data/'

# Load spOccupancy formatted data -----------------------------------------

load(paste0(data.dir, 'FSI_sfMsAbund_Data.rda'))

# Prep the model ----------------------------------------------------------

# Scale 
data$y <- data$y *100

# Number of factors
n.factors <- 3

# Number of species
n.sp <- dim(data$y)[1]

# Model formula
formula <- ~ 
  DISTURB_PRES + 
  TREAT_PRES + 
  scale(pH) + 
  scale(ppt) +
  scale(vpdmax)

priors.list <- list(beta.comm.normal = list(mean = 0, var = 10),
                    tau.sq.beta.ig = list(a = 0.1, b = 0.1),
                    tau.sq.ig = list(a = 0.001, b = 0.001)) 

# TODO: update with new initial values
load(paste0(out.dir, "lsMsAbund_scaled_model-inits-2026-02-19.rda"))

# Quick Check Setup
n.chains     <- 1
n.batch      <- 3000   # 3000 * 50 = 150,000 total iterations
batch.length <- 50     # Longer batches = more stable spatial tuning
n.burn       <- 100000 # Large burn-in to ensure continental patterns settle
n.thin       <- 50     # (150,000 - 100,000) / 50 = 1,000 samples
cov.model <- "exponential"
n.samples <- n.batch * batch.length

# Run the model -----------------------------------------------------------

out <- lfMsAbund(formula = formula,
               data = data, priors = priors.list, inits = inits.list,
               family = 'zi-Gaussian', cov.model = cov.model, n.batch = n.batch,
               batch.length = batch.length, n.burn = n.burn, n.factors = n.factors,
               accept.rate = 0.43, n.thin = n.thin, n.chains = n.chains,
               n.report = 100, n.omp.threads = 1, verbose = TRUE)

# Save the results --------------------------------------------------------

save(out, file = paste0(out.dir, 'FSI_lfMsAbund_scaled_FullRun_chain_', chain_idx, '_',
                        n.factors, '_factors_', n.samples, '_samples_', Sys.Date(), '.rda'))

sink(paste0(out.dir, "FSI_lfMsAbund_scaled_FullRun_summary_chain_", chain_idx, '_',
            n.factors, '_factors_', n.samples, '_samples_', Sys.Date(), ".txt"))
summary(out)
sink()