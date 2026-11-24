#!/bin/bash
#BSUB -n 5
#BSUB -W 7200
#BSUB -J 01e 
#BSUB -o out_ECOPROV_size.%J
#BSUB -e error_ECOPROV_size.%J
# #BSUB -x
#BSUB -R span[hosts=1]
#BSUB -R "rusage[mem=50]"
#BSUB -q cnr
module load openmpi-gcc
module load R
Rscript 01f_run_FSI_ECOPROV_size.R
