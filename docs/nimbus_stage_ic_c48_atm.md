# Running the `stage_ic` job for C48 ATM on Nimbus (WCOSS3)

This guide explains how to run the `stage_ic` job of the `C48_ATM` forecast-only
case (GFS, 2021-03-23 12Z) as a Slurm batch job on Nimbus. The job:

1. creates the experiment directories (`setup_expt.py` and `setup_workflow.py`,
   through `create_experiment.py`), and
2. runs `JGLOBAL_STAGE_IC`, which links the C48 initial conditions into
   `COMROOT`.

Each step states where it runs:

- **Submit node**: any of the `wcoss3-compute-c1b-01` ... `wcoss3-compute-c1b-15`
  nodes. Log in to one of them (for example
  `ssh <your user name>@wcoss3-compute-c1b-01`) and do all the setup steps and
  the `sbatch` submission there. These nodes see `/lfs-c1b`, have `sbatch`,
  `git` and network access, and your `eae-users` account. Do not use the
  `wcoss3-login-*` nodes: they mount a different `/work` filesystem than the
  `compute-c1b` batch nodes.
- **Batch job**: the Slurm job itself, which runs in the `compute-c1b`
  partition (`wcoss3-compute-h4d-c1b-*` nodes).

## 1. Check your Slurm access

Run on a submit node.

```bash
sacctmgr show assoc user=${USER} format=user,account,partition,qos
```

The output must list the account `eae-users` (QOS `normal`). If it does not, you
cannot submit jobs: ask a WCOSS3 administrator to add you to `eae-users`.

Useful Slurm commands:

| Command | Purpose |
| --- | --- |
| `sinfo -p compute-c1b` | State of the nodes in the partition used here |
| `sbatch <script>` | Submit a batch job |
| `squeue -u ${USER}` | Your pending and running jobs |
| `scancel <jobid>` | Cancel a job |
| `sacct -j <jobid> -o JobID,State,ExitCode,Elapsed` | Result of a finished job |

## 2. Create your work directory

Run on a submit node. Only `/lfs-c1b` is shared with the `compute-c1b` batch
nodes, so everything must live there. The `/work` seen from the `wcoss3-login-*`
nodes is a different filesystem (`wcoss3fs`) that the batch nodes cannot see.

The directory name is your user name without the `_hpc_noaa_gov` suffix.

```bash
export WORKDIR=/lfs-c1b/work/${USER%_hpc_noaa_gov}/c48_atm_stage_ic
ls -ld "$(dirname "${WORKDIR}")"
```

Check the permissions. The directory must be owned by you and writable by you,
for example `drwxr-xr-x ... <your user> ...`. If it is not, change the owner
(this needs `sudo`, or ask an administrator):

```bash
sudo chown "${USER}:" "/lfs-c1b/work/${USER%_hpc_noaa_gov}"
```

`/lfs-c1b/work` itself is owned by root. If `/lfs-c1b/work/<your name>` does not
exist, an administrator has to create it and change its owner to you.

Then create the work directory:

```bash
mkdir -p "${WORKDIR}"
cd "${WORKDIR}"
```

## 3. Check the shared input data

The fix files, observations and initial conditions are shared by everyone in
`/lfs-c1b/global_workflow_data`. You only need to read them. Do not copy them
into your own directory.

The output of the job (`EXPDIR`, `COMROOT` and `RUNDIRS`) goes to
`/lfs-c1b/global_workflow_exp_data/<your name>`. Check that you can write there:

```bash
ls -ld /lfs-c1b/global_workflow_exp_data
```

It should show `drwxrwxrwt` (writable by everyone, sticky bit). If the directory
does not exist, an administrator has to create it with
`mkdir /lfs-c1b/global_workflow_exp_data && chmod 1777 /lfs-c1b/global_workflow_exp_data`.

```bash
ls /lfs-c1b/global_workflow_data
ls /lfs-c1b/global_workflow_data/ICSDIR/C48/20250808/gfs.20210323/12/model/atmos/input
```

## 4. Clone this branch

Run on a submit node, in `${WORKDIR}`. Only the submodules the job needs are
initialized (`wxflow`, `ufs_model.fd` for the `parm/ufs` templates, and `jcb`
inside `gdas.cd`).

```bash
cd "${WORKDIR}"
git clone -b nimbus_fix_c48_atm https://github.com/AntonMFernando-NOAA/global-workflow
cd global-workflow
git submodule update --init sorc/wxflow sorc/ufs_model.fd sorc/gdas.cd
git -C sorc/gdas.cd submodule update --init sorc/jcb
(cd sorc && MACHINE_ID=nimbus ./link_workflow.sh)
```

`link_workflow.sh` creates the links in `parm/` and `fix/` (the `fix` links
point into `/lfs-c1b/global_workflow_data/fix`).

## 5. Create the three input files

Create these files in `${WORKDIR}` (not inside the clone). They use the
environment variables `WORKDIR` and `RUNTESTS`, which the batch script sets, so
they do not need to be edited.

`${WORKDIR}/C48_ATM.yaml`: the experiment definition.

```yaml
experiment:
  net: gfs
  mode: forecast-only
  pslot: {{ 'pslot' | getenv }}
  app: ATM
  resdetatmos: 48
  comroot: {{ 'RUNTESTS' | getenv }}/COMROOT
  expdir: {{ 'RUNTESTS' | getenv }}/EXPDIR
  idate: 2021032312
  edate: 2021032312
  gwrc: {{ 'WORKDIR' | getenv }}/gwrc
  yaml: {{ HOMEglobal }}/dev/ci/cases/yamls/gfs_defaults_ci.yaml

workflow:
  engine: rocoto
  rocoto:
    maxtries: 2
    cyclethrottle: 3
    taskthrottle: 25
    verbosity: 2
```

`${WORKDIR}/gwrc`: your user settings. The default `HOMEDIR` of the Nimbus host
file (`/work/${USER}`) does not exist for most users, and `setup_workflow.py`
requires it to be writable.

```yaml
user:
  HOMEDIR: '{{ 'WORKDIR' | getenv }}'
  STMP: '{{ 'RUNTESTS' | getenv }}/stmp'
  PTMP: '{{ 'RUNTESTS' | getenv }}/ptmp'
  NOSCRUB: 'default'
  HPSS_PROJECT: 'default'
```

`${WORKDIR}/stage_ic.sbatch`: the batch script.

```bash
#!/bin/bash
#SBATCH --account=eae-users
#SBATCH --partition=compute-c1b
#SBATCH --nodes=1
#SBATCH --ntasks-per-node=1
#SBATCH --cpus-per-task=1
#SBATCH --time=15
#SBATCH --job-name=c48_atm_stage_ic
#SBATCH --output=%x.%j.out

# Submit this script from WORKDIR; Slurm starts the job in the submit directory
export WORKDIR="${SLURM_SUBMIT_DIR}"
# Per-user output area (EXPDIR, COMROOT, RUNDIRS); /lfs-c1b/global_workflow_exp_data is writable by everyone
export RUNTESTS="/lfs-c1b/global_workflow_exp_data/${USER%_hpc_noaa_gov}"
mkdir -p "${RUNTESTS}" || exit 1
export HOMEglobal="${WORKDIR}/global-workflow"

# Compute nodes (wcoss3-compute-*) are not matched by detect_machine.sh
export MACHINE_ID="nimbus"

# Set up the workflow environment (modules, PYTHONPATH)
source "${HOMEglobal}/dev/ush/gw_setup.sh"

# Create the experiment. This must run before the job variables below are
# exported: setup_workflow ignores config.base values already set in the
# environment (HOMEglobal is therefore removed for this one command).
export pslot="c48_atm"
env -u HOMEglobal python "${HOMEglobal}/dev/workflow/create_experiment.py" \
  --yaml "${WORKDIR}/C48_ATM.yaml" --overwrite || exit 1

# Extra python modules used by the stage_ic task
module load py-packaging/26.2 py-six/1.17.0 py-python-dateutil/2.9.0.post0 py-pandas/3.0.3 \
  py-xarray/2022.3.0 py-f90nml/1.4.3 py-certifi/2026.2.25 py-cftime/1.6.4 py-netcdf4/1.7.2

export PYTHONPATH="${HOMEglobal}/ush/python:${HOMEglobal}/sorc/gdas.cd/sorc/jcb/src:${PYTHONPATH}"

# Job variables for stage_ic
export EXPDIR="${RUNTESTS}/EXPDIR/${pslot}"
export COMROOT="${RUNTESTS}/COMROOT"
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
```

## 6. Submit the job

Run on a submit node, from `${WORKDIR}` (the script uses the submit directory as
`WORKDIR`).

```bash
cd "${WORKDIR}"
sbatch stage_ic.sbatch
squeue -u ${USER}
```

`sbatch` prints `Submitted batch job <jobid>`. The output goes to
`${WORKDIR}/c48_atm_stage_ic.<jobid>.out`. The job takes under a minute once it
starts.

To run the same script interactively on a batch node, use
`srun -A eae-users -p compute-c1b -N1 -n1 -t 15 ./stage_ic.sbatch` instead of
`sbatch`. Do not run it directly on the submit node.

## 7. Check the result

```bash
sacct -j <jobid> -o JobID,State,ExitCode,Elapsed
grep -E "End JGLOBAL_STAGE_IC|Traceback" "${WORKDIR}"/c48_atm_stage_ic.<jobid>.out
ls "/lfs-c1b/global_workflow_exp_data/${USER%_hpc_noaa_gov}"/COMROOT/c48_atm/gfs.20210323/12/model/atmos/input
```

The job succeeded when `sacct` shows `COMPLETED 0:0`, the log contains
`End JGLOBAL_STAGE_IC ... with error code 0`, and the `input` directory contains
`gfs_ctrl.nc`, `gfs_data.tile[1-6].nc` and `sfc_data.tile[1-6].nc`.

Results are written under `/lfs-c1b/global_workflow_exp_data/<your name>` (your
user name without `_hpc_noaa_gov`). The batch script creates this directory;
`/lfs-c1b/global_workflow_exp_data` is writable by everyone, and the sticky bit
stops other users from deleting your directory.

| Path (under `<your name>`) | Content |
| --- | --- |
| `EXPDIR/c48_atm` | Experiment directory (`config.*`, `c48_atm.xml`) |
| `COMROOT/c48_atm` | Staged initial conditions (links to the shared data) |
| `stmp/RUNDIRS/c48_atm` | Job working directory |

Resubmitting the job recreates `EXPDIR/c48_atm` (`--overwrite`), so do not
keep manual edits there.

## Troubleshooting

| Symptom | Cause and fix |
| --- | --- |
| `sbatch` rejects the job because of the account | You are not in `eae-users`. See section 1. |
| Lmod `The following module(s) are unknown` | `MACHINE_ID` is not `nimbus`, so the WCOSS2 modules were requested. Keep `export MACHINE_ID="nimbus"` in the script. |
| `ModuleNotFoundError: No module named 'wxflow'` or `'jcb'` | A submodule is missing. Repeat the `git submodule update` commands in section 4. |
| `ufs.configure.atm.IN either doesn't exist` | `link_workflow.sh` was not run (section 4). |
| `The HOMEDIR path ... cannot be written to` | The `gwrc` file is missing or not found. It must be at `${WORKDIR}/gwrc`. |
| `Target file '/work/global_workflow_data/...' does not exist` | The experiment was created with old settings. Make sure you cloned this branch (data paths are `/lfs-c1b/global_workflow_data`) and resubmit. |
| `KeyError: 'EXPDIR'` or `'HOMEglobal'` from `setup_workflow.py` | `EXPDIR` or `HOMEglobal` was exported before `create_experiment.py` ran. Keep the order used in the batch script. |
