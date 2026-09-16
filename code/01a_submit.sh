#!/bin/bash
#BSUB -n 5
#BSUB -W 7200
#BSUB -J 01a 
#BSUB -o out_region.%J
#BSUB -e error_region.%J
# #BSUB -x
#BSUB -R span[hosts=1]
#BSUB -R "rusage[mem=40]"
#BSUB -q cnr
module load openmpi-gcc
module load R
Rscript 01a_run_FSI_region.R

