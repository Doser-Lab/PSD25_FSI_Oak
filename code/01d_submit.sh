#!/bin/bash
#BSUB -n 5
#BSUB -W 7200
#BSUB -J 01d 
#BSUB -o out_ECOSUBCD.%J
#BSUB -e error_ECOSUBCD.%J
# #BSUB -x
#BSUB -R span[hosts=1]
#BSUB -R "rusage[mem=50]"
#BSUB -q cnr
module load openmpi-gcc
module load R
Rscript 01d_run_FSI_ECOSUBCD.R
