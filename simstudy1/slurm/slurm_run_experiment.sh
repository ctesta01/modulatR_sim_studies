#!/bin/bash
#SBATCH --job-name=simChef_example_job
#SBATCH --account=nhejazi_lab
#SBATCH --output=logs/%x_%A_%a.out
#SBATCH --error=logs/%x_%A_%a.err
#SBATCH --time=01:00:00
#SBATCH --cpus-per-task=1
#SBATCH --mem=4G
#SBATCH --array=1-100

module load R

Rscript ../R/01_run_on_cluster/05_run_experiment.R ${SLURM_ARRAY_TASK_ID}
