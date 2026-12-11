#!/bin/bash
#SBATCH --output=output_%j.txt
#SBATCH --error=error_output_%j.txt
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=12  # R workers: setup_bpparam() uses SLURM_CPUS_ON_NODE
#SBATCH --time=24:00:00     # Default 24h time limit
#SBATCH --mem=96G           # About 8 GB per worker; the parallel fill peaks needs it

# Variables passed from lipidspipeline.sh:
# MODES, MAX_RUNS, APPTAINER, SCRATCH, IMAGE_LOCATION, CHAIN_RUN (1 = first job of the chain)

current_job=$SLURM_JOB_ID
CHAIN_RUN=${CHAIN_RUN:-1}

# Cancel the other jobs of the chain (written by lipidspipeline.sh)
cancel_rest() {
    for job in $(cat chain_jobs.txt 2>/dev/null); do
        [[ $job != $current_job ]] && scancel "$job"
    done
}

# Function to check if all OK files exist
all_results_exist() {
    for mode in ${MODES[*]}; do
        file="../../PreProcessing/Results/${mode}/xsetfinal_only_${mode}.Rdata"
        if [[ ! -f "$file" ]]; then
            return 1
        fi
    done
    return 0
}

# The first job always runs lipidspipeline.R, also when preprocessing is done, so
# the steps after it (EICs, html) run as well; the next jobs only start it again
# while preprocessing is not done (a failure after preprocessing is not retried)
if [[ "$CHAIN_RUN" != 1 ]] && all_results_exist; then
    echo "All mode result files already exist - cancelling remaining jobs."
    cancel_rest
    exit 0
fi

# --- Run pipeline ---
$APPTAINER exec --bind "${SCRATCH}:/scratch" \
                "${IMAGE_LOCATION}" \
                Rscript lipidspipeline.R

# After run, check again
if all_results_exist; then
    echo "All mode result files found - cancelling remaining jobs."
    cancel_rest
fi
