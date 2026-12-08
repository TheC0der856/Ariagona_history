#!/bin/bash
#SBATCH -t 1:00:00               # time limit: one  hour
#SBATCH --mem=8000               # 8 GB RAM reserved
#SBATCH -J populations
#SBATCH --mail-type=END
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=12
#SBATCH --partition=skylake-96

# go to my working directory
cd /scratch/utr_gronefeld/outgroup

# starte shell neu
source ~/.bashrc

# activate stacks
mamba activate Stacks

# calculation
# --fstats was not calculated here, because to many files
# --phylip was not calculated here, because it is better to use vcf2phylip
populations -M popmap/popmap.txt -P catalog -t 12 -O populations  --vcf --genepop --structure --plink -R 0.25 --write-single-snp --max-obs-het 0.65

# deactivate environment
mamba deactivate
