#!/bin/bash
#SBATCH --account=hps
#SBATCH --partition=milano
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem-per-cpu=2000
#SBATCH --time=12:00:00
#SBATCH --job-name=rad_mass_slice
#
# Run one job from jobs.json per array task, e.g. for 3 jobs:
#   sbatch --array=1-3 -o logs/%A_%a.log run_slurm.sh
# (MadGraph runs in multicore mode, so these must not run on interactive nodes.)
# Run from this example directory with the hps-mc environment sourced.

rundir=${LSCRATCH:-/tmp}/rad_mass_slice_${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID}
mkdir -p "$rundir"
hps-mc-job run -i "$SLURM_ARRAY_TASK_ID" -d "$rundir" rad_gen jobs.json
status=$?
rm -rf "$rundir"
exit $status
