#!/bin/bash
#SBATCH --account=eae-users
#SBATCH --partition=compute-c1b
#SBATCH --nodes=1
#SBATCH --ntasks-per-node=1
#SBATCH --cpus-per-task=1
#SBATCH --time=15
#SBATCH --job-name=c48_atm_stage_ic
#SBATCH --output=/dev/null

# Usage: sbatch c48atm_stage_ic.sh [--pslot NAME] [--runtests DIR] [--homeglobal DIR]
#                                  [--expdir DIR] [--comroot DIR]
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

# #SBATCH cannot expand variables, so send job output to EXPDIR from here
mkdir -p "${EXPDIR}" || exit 1
exec > "${EXPDIR}/${SLURM_JOB_NAME}.${SLURM_JOB_ID}.out" 2>&1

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

# Compute nodes (wcoss3-compute-*) are not matched by detect_machine.sh
export MACHINE_ID="nimbus"

# Set up the workflow environment (modules, PYTHONPATH)
source "${HOMEglobal}/dev/ush/gw_setup.sh"

# Extra python modules used by the stage_ic task
module load py-packaging/26.2 py-six/1.17.0 py-python-dateutil/2.9.0.post0 py-pandas/3.0.3 \
    py-xarray/2022.3.0 py-f90nml/1.4.3 py-certifi/2026.2.25 py-cftime/1.6.4 py-netcdf4/1.7.2

export PYTHONPATH="${HOMEglobal}/ush/python:${HOMEglobal}/sorc/gdas.cd/sorc/jcb/src:${PYTHONPATH}"

# Job variables for stage_ic
export DATAROOT="${RUNTESTS}/stmp/RUNDIRS/${pslot}/gfs.2021032312"
export RUN_ENVIR="emc"
export envir="para"
export NET="gfs"
export RUN="gfs"
export PDY="20210323"
export cyc="12"
export job="stage_ic"
export jobid="${job}.$$"

mkdir -p "${DATAROOT}"

"${HOMEglobal}/dev/jobs/JGLOBAL_STAGE_IC"
