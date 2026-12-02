#!/bin/bash
#SBATCH --account=eae-users
#SBATCH --partition=compute-c1b
#SBATCH --nodes=1
#SBATCH --ntasks=18
#SBATCH --cpus-per-task=1
#SBATCH --exclusive
#SBATCH --time=03:00:00
#SBATCH --job-name=c48_atm_fcst
#SBATCH --output=/dev/null

# Usage: sbatch c48atm_fcst.sh [--pslot NAME] [--runtests DIR] [--homeglobal DIR]
#                              [--expdir DIR] [--comroot DIR]
# Run it after c48atm_stage_ic.sh has succeeded: the initial conditions that
# stage_ic links into COMROOT are the input of this job.
# Each option overrides the environment variable of the same name (pslot, RUNTESTS,
# HOMEglobal, EXPDIR, COMROOT), which in turn overrides the built-in default.
# If HOMEglobal is not given, it is read from the experiment XML (${EXPDIR}/${pslot}.xml),
# so the experiment must be created (setup_expt.py and setup_xml.py) before running this job.
while [[ $# -gt 0 ]]; do
    case "$1" in
        --pslot) pslot="$2" ;;
        --runtests) RUNTESTS="$2" ;;
        --homeglobal) HOMEglobal="$2" ;;
        --expdir) EXPDIR="$2" ;;
        --comroot) COMROOT="$2" ;;
        *)
            echo "Unknown option: $1" >&2
            exit 1
            ;;
    esac
    if [[ $# -lt 2 ]]; then
        echo "Missing value for $1" >&2
        exit 1
    fi
    shift 2
done

# Per-user output area (EXPDIR, COMROOT, RUNDIRS); same path as HOMEDIR in dev/workflow/hosts/nimbus.yaml
export RUNTESTS="${RUNTESTS:-/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}}"
export pslot="${pslot:-c48_atm}"
export EXPDIR="${EXPDIR:-${RUNTESTS}/EXPDIR/${pslot}}"
export COMROOT="${COMROOT:-${RUNTESTS}/COMROOT}"

# #SBATCH cannot expand variables, so send job output to COMROOT/<pslot>/logs from here
logdir="${COMROOT}/${pslot}/logs"
mkdir -p "${logdir}" || exit 1
exec > "${logdir}/${SLURM_JOB_NAME}.${SLURM_JOB_ID}.out" 2>&1

if [[ -z "${HOMEglobal:-}" ]]; then
    xml="${EXPDIR}/${pslot}.xml"
    if [[ ! -f "${xml}" ]]; then
        echo "HOMEglobal not given and ${xml} not found; use --homeglobal or create the experiment XML" >&2
        exit 1
    fi
    HOMEglobal="$(sed -n 's|.*<name>HOMEglobal</name><value>\(.*\)</value>.*|\1|p' "${xml}" | head -n 1)"
    if [[ -z "${HOMEglobal}" ]]; then
        echo "HOMEglobal not found in ${xml}; use --homeglobal" >&2
        exit 1
    fi
fi
export HOMEglobal

# Job variables for fcst (same cycle as the c48_atm_stage_ic job)
export RUN_ENVIR="emc"
export envir="para"
export NET="gfs"
export RUN="gfs"
export PDY="20210323"
export cyc="12"
export FCST_SEGMENT="0"

# Check what the forecast needs before spending time on the environment setup
stage_ic_dir="${COMROOT}/${pslot}/${RUN}.${PDY}/${cyc}/model/atmos/input"
if [[ ! -d "${stage_ic_dir}" ]]; then
    echo "${stage_ic_dir} not found; run c48atm_stage_ic.sh first" >&2
    exit 1
fi
if [[ ! -x "${HOMEglobal}/exec/ufs_model_gfs.x" ]]; then
    echo "${HOMEglobal}/exec/ufs_model_gfs.x not found; build the UFS model first (sorc/build_all.sh gfs)" >&2
    exit 1
fi

# Compute nodes (wcoss3-compute-*) are not matched by detect_machine.sh
export MACHINE_ID="nimbus"

# Set up the workflow environment (modules, PYTHONPATH)
source "${HOMEglobal}/dev/ush/gw_setup.sh"

# Runtime libraries of the UFS model; this is the oneapi stack the model was built with
module use "${HOMEglobal}/sorc/ufs_model.fd/modulefiles"
module load "ufs_${MACHINE_ID}.oneapi" || exit 1
module list

export PYTHONPATH="${HOMEglobal}/ush/python:${PYTHONPATH}"

export NIMBUS_UFS_EXACT_TASKS=YES

command -v cpreq > /dev/null || exit 127
command -v err_exit > /dev/null || exit 127
command -v setpdy.sh > /dev/null || exit 127

export DATAROOT="${RUNTESTS}/RUNDIRS/${pslot}/${RUN}.${PDY}${cyc}"
export job="fcst"
export jobid="${job}.$$"

forecast_dir="${DATAROOT}/${RUN}_forecast.${PDY}${cyc}"
if [[ -d "${forecast_dir}" ]]; then
    rm -rf -- "${forecast_dir}"
    echo "Removed previous forecast directory: ${forecast_dir}"
fi

mkdir -p "${DATAROOT}"

"${HOMEglobal}/dev/jobs/JGLOBAL_FCST"
