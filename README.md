# PSD25_FSI_Oak

### Spatial variation in oak population dynamics across the eastern United States

### Michelle Pretorius, Maya Shaver, Jeffrey W. Doser

Note: FIA data is too large for GitHub and has been shared via Dropbox. Tables already contain size class (`SPSC`) and `ECOPROVCD` columns needed for grouping. 

#### Rerunning FSI with updated function

All FSI calculations were rerun using `rFIA` v1.1.4, which provides proper uncertainty estimation.  

+ [x] Calculate FSI across the entire region for each species
+ [x] Calculate FSI for each size class (`SPSC`), for each species
+ [x] Calculate FSI grouping by the variable `ECOSUBCD`
+ [x] Calculate FSI grouping by the variable `ECOPROVCD` and `SPSC`
+ [x] Calculate FSI grouping by just `ECOPROVCD`


## Repository Directory

### [code/byPlot_model](./code/byPlot_model/)

+ `1_FSI-get-covariates.R`: reads in covariate data and binds them into model data for next script(s)
+ `2a_FSI_lfMsAbund_scaled_InitialRun_HPC.R`: initial smaller run of model to extract initial values
+ `2b_FSI_lfMsAbund_scaled_FullRun_HPC.R`: full `lfMsAbund` run, 3 independent chains on HPC
+ `2c_FSI_lfMsAbund_combine_chains_scaled.R`: combine independent chains 
+ `2d_FSI_lfMsAbund_combined_exract-small.R`: extract subsample of combined chains for further analysis

> Covariate data on shared Research Storage drive (`doserlab_usca_26/oak_fsi`) for now. 