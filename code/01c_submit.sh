#!/bin/bash
#BSUB -n 5
#BSUB -W 7200
#BSUB -J 01c 
#BSUB -o out_size.%J
#BSUB -e error_size.%J
# #BSUB -x
#BSUB -R span[hosts=1]
#BSUB -R "rusage[mem=50]"
#BSUB -q cnr
module load openmpi-gcc
module load R
Rscript 01c_run_FSI_size.R
