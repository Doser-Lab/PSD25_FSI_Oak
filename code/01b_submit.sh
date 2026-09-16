#!/bin/bash
#BSUB -n 5
#BSUB -W 7200
#BSUB -J 01b 
#BSUB -o out_plot.%J
#BSUB -e error_plot.%J
# #BSUB -x
#BSUB -R span[hosts=1]
#BSUB -R "rusage[mem=32]"
#BSUB -q cnr
module load openmpi-gcc
module load R
Rscript 01b_run_FSI_plot.R
