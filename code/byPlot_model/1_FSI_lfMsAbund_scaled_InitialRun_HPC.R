# Set up ------------------------------------------------------------------

rm(list = ls())
library(spAbundance)
library(spOccupancy)
set.seed(123)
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

# Start with some basic uninformed initial values
lambda.inits <- matrix(0, n.sp, n.factors) 
diag(lambda.inits) <- 1 
lambda.inits[lower.tri(lambda.inits)] <- rnorm(sum(lower.tri(lambda.inits)))

w.inits <- matrix(0, n.factors, ncol(data$y))

inits.list <- list(beta.comm = 0,               
                   tau.sq.beta = 10,
                   tau.sq = 0.5,
                   lambda = lambda.inits,       
                   w = w.inits)

# Quick Check Setup
n.chains     <- 3
n.batch      <- 40  
batch.length <- 25    
n.burn       <- 500 
n.thin       <- 1     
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

save(out, file = paste0(out.dir, 'FSI_lfMsAbund_scaled_InitialRun-out-', n.samples, '-samples-',
                        n.factors, '-factors-', Sys.Date(), '.rda'))

sink(paste0(out.dir, "FSI_lfMsAbund_Initial_Scaled-summary-", Sys.Date(), ".txt"))
summary(out)
sink()

# Save a small subset -----------------------------------------------------
beta.samples <- out$beta.samples
beta.comm.samples <- out$beta.comm.samples
tau.sq.samples <- out$tau.sq.samples
tau.sq.beta.samples <- out$tau.sq.beta.samples
lambda.samples <- out$lambda.samples

w.summary <- list(mean = apply(out$w.samples, c(2, 3), mean),
                  sd   = apply(out$w.samples, c(2, 3), sd),
                  min  = apply(out$w.samples, c(2, 3), min),
                  max  = apply(out$w.samples, c(2, 3), max))

n.factors <- dim(out$w.samples)[2]
n.sites   <- dim(out$w.samples)[3]
n.w.total <- n.factors * n.sites
w_subset_idx <- sort(sample(1:n.w.total, size = 500))
w_flat <- matrix(out$w.samples, nrow = dim(out$w.samples)[1])
w.samples.sub <- w_flat[, w_subset_idx]

y.rep.quants <- apply(out$y.rep.samples, c(2, 3), quantile, c(0.025, 0.5, 0.975))

save(accept.rate, beta.samples, beta.comm.samples, tau.sq.samples, tau.sq.beta.samples, 
     lambda.samples, w.summary, w.samples.sub, y.rep.quants,
     file = paste0(out.dir, 'FSI_lfMsAbund_Initial_Scaled-small-', n.samples, '-samples-',
                   n.factors, '-factors-', Sys.Date(), '.rda'))


# Save initial values -----------------------------------------------------

beta.comm.inits <- apply(beta.comm.samples, 2, median)
lambda.inits <- matrix(apply(lambda.samples, 2, median), nrow = N)
tau.sq.beta.inits <- apply(tau.sq.beta.samples, 2, median)
tau.sq.inits <- apply(tau.sq.samples, 2, median)
beta.inits <- matrix(apply(beta.samples, 2, median), nrow = N)
w.inits <- w.summary$mean

inits.list <- list(beta.comm = beta.comm.inits, 
                   lambda = lambda.inits, tau.sq.beta = tau.sq.beta.inits,
                   beta = beta.inits, w = w.inits)

# Save initial values
save(inits.list, file = paste0(out.dir, 'FSI_lsMsAbund_scaled_model-inits-',
                               Sys.Date(), '.rda'))
