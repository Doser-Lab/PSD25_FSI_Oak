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
