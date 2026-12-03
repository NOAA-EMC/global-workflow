# Running the C48 ATM case on Nimbus (WCOSS3), from scratch

This guide takes you from an empty directory to a successful `stage_ic` job and a
forecast run of the `C48_ATM` forecast-only case (GFS, 2021-03-23 12Z) on Nimbus.
You will:

1. clone this branch and its submodules,
2. build the workflow executables (optional for `stage_ic`, see section 5),
3. create an experiment with `generate_workflows.sh`,
4. submit the `stage_ic` job with `sbatch` and check the result, and
5. submit the forecast job (section 8).

The `stage_ic` job only links the C48 initial conditions into `COMROOT`, so it
does not need any executable. You need the build when you want to run the
forecast and the other tasks of the case. The forecast job needs `stage_ic` to
have run first.

Where each step runs:

- **Login node** (`wcoss3-login-*`): everything except the job itself, that is
  the clone, the build, `generate_workflows.sh` and `sbatch`. Builds must run
  here: the software stack the `compute-c1b` nodes see is only a partial copy of
  the login stack, so the builds fail there. `generate_workflows.sh` also needs
  a login node, because only the login nodes are recognized as Nimbus by
  `ush/detect_machine.sh`.
- **Batch job**: the Slurm job itself, which runs in the `compute-c1b` partition
  (`wcoss3-compute-h4d-c1b-*` nodes). The batch script sets `MACHINE_ID=nimbus`
  itself, so nothing else is needed.

Only `/lfs-c1b` is shared with the `compute-c1b` batch nodes, so the clone and
all output must live there.

## 1. Check your Slurm access

Run on a login node.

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

## 2. Check your work directory

Run on a login node. The clone must be in `/lfs-c1b/work/<your name>`, where
`<your name>` is your user name without the `_hpc_noaa_gov` suffix.

```bash
export WORKDIR=/lfs-c1b/work/${USER%_hpc_noaa_gov}
ls -ld "${WORKDIR}"
```

The directory must be owned by you and writable by you, for example
`drwxr-xr-x ... <your user> ...`. `/lfs-c1b/work` itself is owned by root, so
you cannot create `${WORKDIR}` there without administrator access.

If `${WORKDIR}` does not exist, create it and change the owner to your account:

```bash
sudo mkdir -p "${WORKDIR}"
sudo chown "${USER}:$(id -gn)" "${WORKDIR}"
ls -ld "${WORKDIR}"
```

If `${WORKDIR}` already exists but is owned by a different user or group, change
it to your account:

```bash
sudo chown "${USER}:$(id -gn)" "${WORKDIR}"
ls -ld "${WORKDIR}"
```

Do not change the ownership of `/lfs-c1b/work` itself. Use `sudo` only for
creating or correcting your own work directory.

## 3. Check the shared data

The fix files, observations and initial conditions are shared by everyone in
`/lfs-c1b/work/global-workflow-data/global_workflow_ics`. You only need to read
them. Do not copy them into your own directory.

The output of your experiments goes to
`/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/<your name>`.
`global_workflow_exp_data` is writable by everyone, and the sticky bit stops
other users from deleting your directory. Check both:

```bash
ls -ld /lfs-c1b/work/global-workflow-data/global_workflow_exp_data
ls /lfs-c1b/work/global-workflow-data/global_workflow_ics
ls /lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/C48/20250808/gfs.20210323/12/model/atmos/input
```

`global_workflow_exp_data` should show `drwxrwxrwt`. If it does not exist, an
administrator has to create it with
`mkdir /lfs-c1b/work/global-workflow-data/global_workflow_exp_data && chmod 1777 /lfs-c1b/work/global-workflow-data/global_workflow_exp_data`.

## 4. Clone this branch

Run on a login node. Start from a fresh shell: if you sourced the Intel oneAPI
`setvars.sh` earlier in the same shell (for example from your `~/.bashrc`), the
UFS build picks the wrong compiler (see Troubleshooting).

```bash
cd "${WORKDIR}"
git clone -b nimbus_fix_c48_atm https://github.com/AntonMFernando-NOAA/global-workflow
cd global-workflow
git submodule update --init --recursive -j 10
```

This fetches every submodule and takes a while. The `stage_ic` job alone only
needs `wxflow`, `ufs_model.fd` (for the `parm/ufs` templates) and `jcb` inside
`gdas.cd`. If you do not build, you can fetch just those:

```bash
git submodule update --init sorc/wxflow sorc/ufs_model.fd sorc/gdas.cd
git -C sorc/gdas.cd submodule update --init sorc/jcb
```

## 5. Build and create the experiment

`dev/workflow/generate_workflows.sh` creates the experiment (the `EXPDIR`,
`COMROOT` and `RUNDIRS` of a case, the `config.*` files and the Rocoto XML) from
a case file in `dev/ci/cases/pr`. It links the workflow (`sorc/link_workflow.sh`)
by itself. Run it on a login node **from the `dev/workflow` directory**: it
calls `./create_experiment.py` with a relative path.

Options used here:

| Option | Meaning |
| --- | --- |
| `-H <dir>` | Root of your clone |
| `-A eae-users` | Slurm account (there is no Nimbus platform file that sets a default) |
| `-y C48_ATM` | Case to create. Give the case name, not a path: the script reads `dev/ci/cases/pr/C48_ATM.yaml` |
| `-t <tag>` | Optional. Appended to the case name to make the experiment name (`pslot`): `-t t1` gives `C48_ATM_t1` |
| `-b` | Build before creating the experiment (see below) |
| last argument | `RUNTESTS`: the directory that holds `EXPDIR`, `COMROOT` and `RUNDIRS` |

Use `/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/<your name>` as
`RUNTESTS`. Every experiment you create then goes to the same place, with one
directory per `pslot` inside each of `EXPDIR`, `COMROOT` and `RUNDIRS`.

### Option A: build and create the experiment with one command

`-b` makes `generate_workflows.sh` run `sorc/build_all.sh` before it creates the
experiment. Which components are built depends on how you select the cases:

| Case selection | Command run by `-b` | Components built |
| --- | --- | --- |
| `-y C48_ATM` (used here) | `build_all.sh` | `gfs` (the default): `ufs_gfs`, `gfs_utils`, `ufs_utils`, `upp`, `ww3_gfs` |
| `-G` (all GFS cases) | `build_all.sh gfs gsi gdas` | The `gfs` set plus `gsi_enkf`, `gsi_monitor`, `gsi_utils` and `gdas` |

So with `-y C48_ATM`, `-b` builds the `gfs` forecast-only set and **does not
build the GSI or GDASApp**. `-G` cannot be combined with `-y`, and it creates
every GFS case instead of only `C48_ATM`. To build `gfs gsi gdas` and still
create only `C48_ATM`, use option B.

```bash
export RUNTESTS=/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}
cd "${WORKDIR}/global-workflow/dev/workflow"

printf 'N\n' | ./generate_workflows.sh \
  -H "${WORKDIR}/global-workflow" \
  -A eae-users \
  -b \
  -y C48_ATM \
  -t t1 \
  "${RUNTESTS}"
```

Add `-u` to update the submodules first. The build logs are in
`${WORKDIR}/global-workflow/sorc/logs`.

### Option B: build first, then create the experiment

Use this to build the full GFS system (`gfs gsi gdas`, which the GFS cycled and
data assimilation cases need), to rebuild a single component, or to build
components that `-b` with `-y` does not (GDASApp and the GSI).

```bash
cd "${WORKDIR}/global-workflow/sorc"
./build_all.sh gfs gsi gdas   # full GFS build, same as -G with -b
# ./build_all.sh              # gfs only, same as -y ... with -b
# ./build_all.sh gdas         # GDASApp (with gsi_monitor and gsi_utils) only
# ./build_all.sh all          # everything
# ./build_all.sh -h           # all options

./link_workflow.sh
```

`gfs`, `gsi` and `gdas` are systems that `build_all.sh` expands into components:
`gfs` is `ufs_gfs gfs_utils ufs_utils upp ww3_gfs`, `gsi` is
`gsi_enkf gsi_monitor gsi_utils`, and `gdas` is `gdas gsi_monitor gsi_utils`.
The build logs are in `sorc/logs`. Run `./link_workflow.sh` after any manual
build; it links the executables and fix files needed by the workflow.

Then create the experiment without `-b`:

```bash
export RUNTESTS=/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}
cd "${WORKDIR}/global-workflow/dev/workflow"

printf 'N\n' | ./generate_workflows.sh \
  -H "${WORKDIR}/global-workflow" \
  -A eae-users \
  -y C48_ATM \
  -t t1 \
  "${RUNTESTS}"
```

### Option C: skip the build (`stage_ic` only)

Run the command of option B without running `build_all.sh` first. The
experiment is created and `stage_ic` works, but there are no executables, so
the forecast tasks cannot run.

### What the command does and prints

- It creates:

  ```text
  ${RUNTESTS}/EXPDIR/C48_ATM_t1/    config.* files and C48_ATM_t1.xml
  ${RUNTESTS}/COMROOT/C48_ATM_t1/
  ${RUNTESTS}/RUNDIRS/C48_ATM_t1/   (created by the job)
  ```

- **"Would you like to remove ...?"**: the script asks this when the `RUNTESTS`
  directory already exists, which it does after your first experiment. Answer
  **N**, otherwise the script deletes `RUNTESTS` and all of your experiments.
  The `printf 'N\n' |` in the commands answers it for you. Never use the `-D`
  option, which deletes without asking.
- To re-create an experiment with the same `pslot`, the script also asks whether
  to remove `RUNDIRS/<pslot>`. Answer **Y** to that one (run without the
  `printf` pipe and answer the two questions yourself). The experiment files are
  overwritten.
- At the end it prints `Could not find a crontab file for case C48_ATM_t1!` and
  stops. This is expected: Rocoto is not installed on Nimbus yet, so no crontab
  is written. The experiment has already been created.

## 6. Submit the job

The batch script is `dev/nimbus_jobs/c48atm_stage_ic.sh`. Pass the `pslot` of
the experiment you just created. The script reads the location of your clone
from `${EXPDIR}/<pslot>.xml`, so it needs no other option.

```bash
cd "${WORKDIR}/global-workflow"
sbatch dev/nimbus_jobs/c48atm_stage_ic.sh --pslot C48_ATM_t1
squeue -u ${USER}
```

Advanced users can copy the script anywhere under `/lfs-c1b` and edit a copy
instead of changing the checked-out branch, for example:

```bash
cp "${WORKDIR}/global-workflow/dev/nimbus_jobs/c48atm_stage_ic.sh" \
  "${WORKDIR}/c48_atm_stage_ic_custom.sbatch"

cd "${WORKDIR}"
sbatch c48_atm_stage_ic_custom.sbatch --pslot C48_ATM_t1
```

The copy is not tied to its original location: keep `${HOMEglobal}` or
`--homeglobal` explicit if the script cannot find `${EXPDIR}/<pslot>.xml`, or
use `--expdir`, `--comroot` and `--runtests` to point to your experiment.

`sbatch` prints `Submitted batch job <jobid>`. The job runs in the
`compute-c1b` partition with the `eae-users` account (1 core, 15 minutes) and
takes under a minute once it starts.

The script also accepts these options, each overriding the environment variable
of the same name: `--runtests` (default
`/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/<your name>`),
`--expdir`, `--comroot` and `--homeglobal`.

In the script, `PDY=20210323` and `cyc=12` match `idate` in `C48_ATM.yaml`, and
`DATAROOT` is `${RUNTESTS}/RUNDIRS/${pslot}/${RUN}.${PDY}${cyc}`.

## 7. Check the result

Slurm reports `COMPLETED` even when `stage_ic` fails, so always read the log.
The log is written to `COMROOT/<pslot>/logs`.

```bash
export RUNTESTS=/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}
sacct -j <jobid> -o JobID,State,ExitCode,Elapsed
grep -E "End JGLOBAL_STAGE_IC|Traceback" "${RUNTESTS}"/COMROOT/C48_ATM_t1/logs/c48_atm_stage_ic.<jobid>.out
ls "${RUNTESTS}"/COMROOT/C48_ATM_t1/gfs.20210323/12/model/atmos/input
```

The job succeeded when `sacct` shows `COMPLETED 0:0`, the log contains
`End JGLOBAL_STAGE_IC ... with error code 0`, and the `input` directory contains
`gfs_ctrl.nc`, `gfs_data.tile[1-6].nc` and `sfc_data.tile[1-6].nc`.

| Path (under `RUNTESTS`) | Content |
| --- | --- |
| `EXPDIR/C48_ATM_t1` | Experiment directory (`config.*`, `C48_ATM_t1.xml`) |
| `COMROOT/C48_ATM_t1` | Staged initial conditions (links to the shared data) |
| `COMROOT/C48_ATM_t1/logs` | Log of the job (`c48_atm_stage_ic.<jobid>.out`) |
| `RUNDIRS/C48_ATM_t1` | Job working directory |

Useful Slurm commands:

| Command | Purpose |
| --- | --- |
| `sinfo -p compute-c1b` | State of the nodes in the partition used here |
| `sbatch <script>` | Submit a batch job |
| `squeue -u ${USER}` | Your pending and running jobs |
| `scancel <jobid>` | Cancel a job |
| `sacct -j <jobid> -o JobID,State,ExitCode,Elapsed` | Result of a finished job |

## 8. Run the forecast

The forecast reads the initial conditions that `stage_ic` links into `COMROOT`,
so **run the `stage_ic` job first** (sections 6 and 7) and check that it
succeeded. You also need the build and `sorc/link_workflow.sh` (section 5), so
that `exec/ufs_model_gfs.x` exists.

Submit the forecast job from the login node, with the same `--pslot` you used
for `stage_ic`:

```bash
cd "${WORKDIR}/global-workflow"
sbatch dev/nimbus_jobs/c48atm_fcst.sh --pslot C48_ATM_t1
squeue -u ${USER}
```

The script accepts the same options as the `stage_ic` script: `--runtests`,
`--expdir`, `--comroot` and `--homeglobal`.

`dev/nimbus_jobs/c48atm_fcst.sh` runs `dev/jobs/JGLOBAL_FCST` for the first
forecast segment (`FCST_SEGMENT=0`) of the 2021-03-23 12Z cycle, a 120 hour
forecast. Details:

- It runs in the `compute-c1b` partition on one exclusive node, with 3 hours
  allowed. The model uses 18 MPI tasks (12 for the model and 6 for the output),
  as set by the C48 layout, and takes about 14 minutes.
- It stops early if the staged initial conditions or `exec/ufs_model_gfs.x` are
  missing.
- It deletes `RUNDIRS/<pslot>/gfs.2021032312/gfs_forecast.2021032312` before it
  starts, so you can run it again for the same `pslot`. Without this, restart
  files from the previous run make the model refuse to start.
- The log is `COMROOT/<pslot>/logs/c48_atm_fcst.<jobid>.out`.
- The `prod_util` tools (`cpreq`, `err_exit`, `setpdy.sh`) are not installed as
  a module on Nimbus yet. `modulefiles/gw_setup.nimbus.lua` points to a shared
  copy as a temporary measure, to be replaced once the platform provides the
  module.

```

## Troubleshooting

| Symptom | Cause and fix |
| --- | --- |
| `sbatch` rejects the job because of the account | You are not in `eae-users`. See section 1. |
| `./create_experiment.py: No such file or directory` | `generate_workflows.sh` was started outside `dev/workflow`. `cd` there first (section 5). |
| `ERROR Unknown HPC account!` | Add `-A eae-users` to `generate_workflows.sh`. |
| `Failed to source .../gw_setup.sh` or Lmod `The following module(s) are unknown: "gw_setup.nimbus"` | You are not on a login node, or `modulefiles/gw_setup.nimbus.lua` is missing from your clone. Run on a `wcoss3-login-*` node and use this branch. |
| `Would you like to remove <RUNTESTS>?` | Answer **N** (section 5). |
| `Could not find a crontab file for case ...` | Expected on Nimbus, there is no Rocoto yet. The experiment has been created. |
| `HOMEglobal not given and .../EXPDIR/<pslot>/<pslot>.xml not found` | The `--pslot` you passed does not match an experiment. Check `ls ${RUNTESTS}/EXPDIR`. The message is in `COMROOT/<pslot>/logs/c48_atm_stage_ic.<jobid>.out`. |
| `ModuleNotFoundError: No module named 'wxflow'`, `'jcb'` or `'xarray'` | A submodule is missing (repeat the `git submodule update` commands in section 4), or `gw_setup.nimbus.lua` is not the one of this branch. |
| `ufs.configure.atm.IN either doesn't exist` | The workflow was not linked. `generate_workflows.sh` does it, or run `sorc/link_workflow.sh` on a login node. |
| `The HOMEDIR path ... cannot be written to` | `/lfs-c1b/work/global-workflow-data/global_workflow_exp_data` is missing or not writable (section 3), or a `~/.gwrc` file overrides `HOMEDIR`. |
| `KeyError: 'EXPDIR'` or `'HOMEglobal'` from `setup_workflow.py` | `EXPDIR` or `HOMEglobal` was exported in your shell before running `generate_workflows.sh`. Unset them. |
| `build_ufs.sh failed`: CMake finds `IntelLLVM 2023.x` and cannot find `crtm` | `setvars.sh` was already sourced in your shell. Run `unset SETVARS_COMPLETED` or open a fresh shell, then rebuild. |
| A build fails because a module is unknown (for example `crtm` or `ecmwf-atlas`) | The software stack of the `compute-*` nodes is only a partial copy of the login stack. Build on a `wcoss3-login-*` node. |
| A `fix/` link is broken (for example `fix/chem`, `fix/datm`, `fix/sfc_climo`) | The shared `fix` directory does not contain those versions. `stage_ic` and the C48 ATM forecast do not use them. |
