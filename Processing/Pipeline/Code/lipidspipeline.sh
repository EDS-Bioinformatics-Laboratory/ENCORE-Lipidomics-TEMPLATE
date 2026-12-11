#!/bin/bash
# =============================================================================
# Run lipidspipeline.R under Linux in the Apptainer image.
#
# Run it from Processing/Pipeline/Code:
#
#   bash ./lipidspipeline.sh
#
# The script detects where it runs:
#
# - HPC cluster with Slurm (sbatch is available): submits a chain of MAX_RUNS
#   Slurm jobs (run_once.sh). Each job starts when the previous one has ended.
#   The first job always runs lipidspipeline.R (also when preprocessing is
#   done, for the steps after it); the chain stops once preprocessing is done.
#   Output per job in output_<jobid>.txt and error_output_<jobid>.txt.
#
# - Linux PC or WSL (no Slurm): runs in the background, so the terminal is free
#   and the run can be followed with top. All output goes to
#   output_local_<date>_<time>.txt. A run that fails before preprocessing is
#   done is started again, at most MAX_RUNS times in all.
#
# Options (Linux PC or WSL only):
#   --foreground   run in this terminal instead of in the background
#   --status       show whether a background run is active and its output file
#   --stop         stop the background run (all its processes)
#
# On an HPC cluster an optional argument names the job script
# (default run_once.sh):
#   bash ./lipidspipeline.sh run_once.sh
#
# The image can be set with the environment variable IMAGE, e.g.
#   IMAGE=/data/images/cfmbiolab_v01_bioconductor_3_24.sif bash ./lipidspipeline.sh
# =============================================================================

# ========= CONFIGURABLE VARIABLES =========
MODES=("NP_Neg" "NP_Pos" "RP_Neg" "RP_Pos")  # Default modes (see detect_modes)
MAX_RUNS=5                                   # Max number of sequential runs
IMAGE_NAME="cfmbiolab_v01_bioconductor_3_24.sif"

# HPC cluster (Helios)
SCRATCH="/scratch/users/$USER"
HPC_IMAGE_DIR="/net/beegfs/groups/cfm/sif"

# Linux PC or WSL: image in the Linux file system (WSL: not on /mnt/c or /mnt/d)
LOCAL_IMAGE_DIR="$HOME/images"

APPTAINER="apptainer"
PIDFILE="lipidspipeline_local.pid"

# ========= ARGUMENTS =========
ACTION="start"
JOBNAME="run_once.sh"
for arg in "$@"; do
    case "$arg" in
        --foreground) ACTION="foreground" ;;
        --status)     ACTION="status" ;;
        --stop)       ACTION="stop" ;;
        -h|--help)    sed -n '3,32p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
        -*)           echo "Unknown option: $arg (see bash ./lipidspipeline.sh --help)"; exit 1 ;;
        *)            JOBNAME="$arg" ;;
    esac
done

# ========= CHECK LOCATION =========
if [[ ! -f lipidspipeline.R ]]; then
    echo "ERROR: run this script from Processing/Pipeline/Code (lipidspipeline.R not found in $(pwd))"
    exit 1
fi

# ========= MODES =========
# The measurement modes are the directories in Data/Processed (one per mode,
# made by msconvert). Without them the default MODES above are used.
detect_modes() {
    local found=()
    local dir
    for dir in ../../../Data/Processed/*/; do
        [[ -d "$dir" ]] && found+=("$(basename "$dir")")
    done
    if (( ${#found[@]} > 0 )); then
        MODES=("${found[@]}")
    fi
}

# Preprocessing is done when the final xcms result exists for every mode
all_results_exist() {
    local mode
    for mode in "${MODES[@]}"; do
        [[ -f "../../PreProcessing/Results/${mode}/xsetfinal_only_${mode}.Rdata" ]] || return 1
    done
    return 0
}

# Process ID of a background run that is still active (empty if none)
active_pid() {
    local pid
    [[ -f "$PIDFILE" ]] || return 0
    pid=$(cat "$PIDFILE" 2>/dev/null)
    if [[ -n "$pid" ]] && kill -0 "$pid" 2>/dev/null; then
        echo "$pid"
    fi
}

detect_modes

# ========= HPC CLUSTER (SLURM) =========
if command -v sbatch >/dev/null 2>&1; then
    if [[ "$ACTION" != "start" ]]; then
        echo "Option for a Linux PC or WSL only; on the cluster use squeue --me and scancel."
        exit 1
    fi
    IMAGE_LOCATION="${IMAGE:-$HPC_IMAGE_DIR/$IMAGE_NAME}"

    declare -a jobs
    module load "$APPTAINER"

    # First job
    jid=$(sbatch --export=ALL,MODES="${MODES[*]}",MAX_RUNS="$MAX_RUNS",APPTAINER="$APPTAINER",SCRATCH="$SCRATCH",IMAGE_LOCATION="$IMAGE_LOCATION",CHAIN_RUN=1 "$JOBNAME" | awk '{print $4}')
    jobs+=($jid)

    # Chain remaining jobs
    for i in $(seq 2 $MAX_RUNS); do
        jid=$(sbatch --dependency=afterany:$jid \
                     --export=ALL,MODES="${MODES[*]}",MAX_RUNS="$MAX_RUNS",APPTAINER="$APPTAINER",SCRATCH="$SCRATCH",IMAGE_LOCATION="$IMAGE_LOCATION",CHAIN_RUN="$i" \
                     "$JOBNAME" | awk '{print $4}')
        jobs+=($jid)
    done

    # Store the job chain for run_once.sh, which cancels the rest once preprocessing
    # is done (Helios refuses "scontrol update" of the job comment)
    echo "${jobs[*]}" > chain_jobs.txt

    echo "Submitted jobs: ${jobs[*]}"
    echo "Modes: ${MODES[*]}"
    echo "Max runs: $MAX_RUNS"
    echo "Runner: $JOBNAME"
    echo "Apptainer command: $APPTAINER"
    echo "Image: $IMAGE_LOCATION"
    echo "Job status: squeue --me"
    exit 0
fi

# ========= LINUX PC OR WSL =========
IMAGE_LOCATION="${IMAGE:-$LOCAL_IMAGE_DIR/$IMAGE_NAME}"
pid=$(active_pid)

case "$ACTION" in
    status)
        if [[ -n "$pid" ]]; then
            echo "Running, process ID $pid"
            echo "Output: $(ls -t output_local_*.txt 2>/dev/null | head -1)"
        else
            echo "No run active"
            last=$(ls -t output_local_*.txt 2>/dev/null | head -1)
            [[ -n "$last" ]] && echo "Last output: $last"
        fi
        exit 0
        ;;
    stop)
        if [[ -z "$pid" ]]; then
            echo "No run active"
            exit 0
        fi
        # The run has its own process group: stop the loop, Apptainer and all R workers
        kill -TERM -- "-$pid" 2>/dev/null || kill -TERM "$pid"
        echo "Stopped run $pid"
        exit 0
        ;;
esac

if [[ -n "$pid" ]]; then
    echo "ERROR: a run is already active in this project (process ID $pid)."
    echo "Follow it in $(ls -t output_local_*.txt 2>/dev/null | head -1), or stop it with: bash ./lipidspipeline.sh --stop"
    exit 1
fi

if ! command -v "$APPTAINER" >/dev/null 2>&1; then
    echo "ERROR: $APPTAINER not found. Install Apptainer first (see 1_Manual.docx, Running lipidspipeline.R in WSL with Apptainer)."
    exit 1
fi
if [[ ! -f "$IMAGE_LOCATION" ]]; then
    echo "ERROR: image not found: $IMAGE_LOCATION"
    echo "Download $IMAGE_NAME from Zenodo (https://doi.org/10.5281/zenodo.24717796) into $LOCAL_IMAGE_DIR,"
    echo "or give its location: IMAGE=/path/to/$IMAGE_NAME bash ./lipidspipeline.sh"
    exit 1
fi

if [[ "$ACTION" == "start" ]]; then
    # Start this script again in the background, in its own process group, with
    # all output in one file; it keeps running when the terminal is closed.
    LOG="output_local_$(date +%Y%m%d_%H%M%S).txt"
    rm -f "$PIDFILE"
    IMAGE="$IMAGE_LOCATION" setsid nohup bash "$0" --foreground > "$LOG" 2>&1 < /dev/null &
    for i in $(seq 1 20); do
        pid=$(active_pid)
        [[ -n "$pid" ]] && break
        sleep 0.5
    done
    if [[ -z "$pid" ]]; then
        echo "ERROR: the run did not start, see $LOG"
        exit 1
    fi
    echo "Started in the background, process ID $pid"
    echo "Output:  $LOG"
    echo "Follow:  tail -f $LOG     (Ctrl+C stops following, not the run)"
    echo "Watch:   top              (R processes of the run)"
    echo "Status:  bash ./lipidspipeline.sh --status"
    echo "Stop:    bash ./lipidspipeline.sh --stop"
    exit 0
fi

# ----- foreground: the actual run -----
echo $$ > "$PIDFILE"
trap 'rm -f "$PIDFILE"' EXIT
trap 'echo; echo "===== Stopped: $(date)"; exit 143' TERM INT

# The whole project must be visible in the image (Apptainer otherwise only
# mounts the current directory and the home directory)
PROJECT_DIR=$(cd ../../.. && pwd)

echo "Date              = $(date)"
echo "Hostname          = $(hostname)"
echo "Working directory = $(pwd)"
echo "Project directory = $PROJECT_DIR"
echo "Modes             = ${MODES[*]}"
echo "Max runs          = $MAX_RUNS"
echo "Image             = $IMAGE_LOCATION"
echo "Processors        = $(nproc)"
echo "Memory            = $(free -g 2>/dev/null | awk '/^Mem:/ {print $2 " GB"}')"
echo "Process ID        = $$"

status=0
for run in $(seq 1 $MAX_RUNS); do
    echo
    echo "===== Run $run of $MAX_RUNS started: $(date)"
    "$APPTAINER" exec --bind "$PROJECT_DIR" "$IMAGE_LOCATION" Rscript lipidspipeline.R
    status=$?
    echo "===== Run $run of $MAX_RUNS ended: $(date), exit status $status"

    if [[ $status -eq 0 ]]; then
        echo "lipidspipeline.R finished without errors."
        break
    fi
    if all_results_exist; then
        # Same as the Slurm chain: a failure after preprocessing is not retried
        echo "lipidspipeline.R stopped with an error after preprocessing was done; not started again."
        break
    fi
    if [[ $run -lt $MAX_RUNS ]]; then
        echo "lipidspipeline.R stopped with an error before preprocessing was done; starting it again."
        echo "Results that are already present are not computed again."
    else
        echo "lipidspipeline.R stopped with an error $MAX_RUNS times; giving up."
    fi
done

if all_results_exist; then
    echo "Preprocessing results present for all modes (${MODES[*]})."
else
    echo "Preprocessing results missing for at least one mode (${MODES[*]})."
fi
echo "Finished: $(date)"
exit $status
