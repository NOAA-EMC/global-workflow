# Running C48_ATM on Nimbus with Rocoto

This guide explains how to create and run the `C48_ATM` forecast-only case on
Nimbus using Rocoto.

Run all setup commands on a WCOSS3 login node. Do not run workflow setup or
CPU-heavy builds on a compute node.

## 1. Prerequisites

Your Slurm association must include the `eae-users` account with QOS `normal`:

```bash
sacctmgr show assoc user="${USER}" format=user,account,partition,qos
```

The clone and experiment must be under `/lfs-c1b`, because the compute nodes
do not share `/lfs/work`.

Set the working directory and clone the repository if needed:

```bash
export WORKDIR=/lfs-c1b/work/${USER%_hpc_noaa_gov}
mkdir -p "${WORKDIR}"
cd "${WORKDIR}"

git clone -b nimbus_fix_c48_atm \
  https://github.com/AntonMFernando-NOAA/global-workflow
cd global-workflow
git submodule update --init --recursive -j 10
```

Source the workflow setup in every login shell that will use workflow tools:

```bash
source "${WORKDIR}/global-workflow/dev/ush/gw_setup.sh"
command -v rocotorun
command -v rocotostat
```

If you are using a clone in another work directory, replace the path above
with your clone root.

## 2. Create the experiment

Set the shared experiment root:

```bash
export WORKDIR=/lfs-c1b/work/${USER%_hpc_noaa_gov}
export RUNTESTS=/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}
export PSLOT=C48_ATM_t1
export EXPDIR="${RUNTESTS}/EXPDIR/${PSLOT}"
export COMROOT="${RUNTESTS}/COMROOT"
```

Build the forecast components first, then create the experiment.

```bash
cd "${WORKDIR}/global-workflow/sorc"
./build_all.sh gfs gsi gdas
./link_workflow.sh

cd "${WORKDIR}/global-workflow/dev/workflow"
printf 'N\n' | ./generate_workflows.sh \
  -H "${WORKDIR}/global-workflow" \
  -A eae-users \
  -y C48_ATM \
  -t t1 \
  "${RUNTESTS}"
```

## 3. Check the generated workflow

The experiment directory contains the workflow XML and Rocoto database:

```bash
ls -l "${EXPDIR}/${PSLOT}.xml"

source "${WORKDIR}/global-workflow/dev/ush/gw_setup.sh"
rocotostat \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml" \
  -c 202103231200 \
  -T
```

The XML should use:

```text
account = eae-users
queue = normal
partition = compute-c1b
```

The expected first task is `gfs_stage_ic`.

## 4. Start Rocoto

From any login node:

```bash
source "${WORKDIR}/global-workflow/dev/ush/gw_setup.sh"

rocotorun \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml"
```

Rocoto is safe to run repeatedly. It submits ready tasks and updates the
workflow database. Run it at the shell only; do not submit it as a Slurm job.

To perform a dry run before submission:

```bash
rocotorun -n \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml"
```

## 5. Monitor the workflow

Start the interactive Rocoto Viewer first:

```bash
cd "${EXPDIR}"
source "${WORKDIR}/global-workflow/dev/ush/gw_setup.sh"

python "${WORKDIR}/global-workflow/dev/workflow/rocoto_viewer.py" \
  -d "${PSLOT}.db" \
  -w "${PSLOT}.xml"
```

Press `q` to quit. The exact controls available depend on the viewer version.
Useful controls include `l` to reload status, `r` to run `rocotorun`, and `R`
to run selected task(s).

Refresh the task summary:

```bash
rocotostat \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml" \
  -c 202103231200 \
  -s

rocotostat \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml" \
  -c 202103231200 \
  -T
```

Task state names include `QUEUED`, `RUNNING`, `SUCCEEDED`, `FAILED`, and
`DEAD`.

The useful job logs are under:

```text
${COMROOT}/${PSLOT}/logs/2021032312/
```

Check Slurm directly:

```bash
squeue -u "${USER}"
sacct -u "${USER}" -S now-1day -X \
  -o JobID,JobName,State,ExitCode,Elapsed,NodeList
```

### Optional Bash convenience for EXPDIR completion

This optional Bash configuration lets Rocoto commands detect the XML and
database in the current experiment directory. An XML file is sufficient to
enable completion; the corresponding database may not exist until Rocoto
creates it:

```bash
_rocoto_complete_files() {
    local xml db

    xml=$(find . -maxdepth 1 -type f -name '*.xml' \
        -printf '%f\n' | sort | head -n 1)

    if [[ -n "${xml}" ]]; then
        db="${xml%.xml}.db"
    else
        db=$(find . -maxdepth 1 -type f -name '*.db' \
            -printf '%f\n' | sort | head -n 1)
    fi

    ROCOTO_COMPLETION_XML="${xml:-}"
    ROCOTO_COMPLETION_DB="${db:-}"
}

_rocoto_auto_complete() {
    local cur="${COMP_WORDS[COMP_CWORD]}"
    local prev="${COMP_WORDS[COMP_CWORD-1]}"
    local cmd="${COMP_WORDS[0]}"
    local xml db

    case "${prev}" in
        -w)
            COMPREPLY=( $(compgen -f -X '!*.xml' -- "${cur}") )
            return
            ;;
        -d)
            _rocoto_complete_files
            db="${ROCOTO_COMPLETION_DB}"
            COMPREPLY=( $(compgen -f -X '!*.db' -- "${cur}") )
            if [[ -n "${db}" && "${db}" == "${cur}"* ]]; then
                COMPREPLY+=( "${db}" )
            fi
            return
            ;;
    esac

    _rocoto_complete_files
    xml="${ROCOTO_COMPLETION_XML}"
    db="${ROCOTO_COMPLETION_DB}"

    # Insert a flag first; database and XML names are completed separately.
    if [[ ${COMP_CWORD} -eq 1 && -z "${cur}" && -n "${xml}" ]]; then
        COMPREPLY=( "-d" "-w" "-v" "-n" "-c" )
        return
    fi

    case "${cmd}" in
        rocotorun)
            COMPREPLY=( $(compgen -W "-w -d -v -c" -- "${cur}") )
            ;;
        rocotostat|rocotoview|rocotocheck|rocotorewind)
            COMPREPLY=( $(compgen -W "-w -d -v" -- "${cur}") )
            ;;
    esac
}

complete -F _rocoto_auto_complete rocotorun
complete -F _rocoto_auto_complete rocotostat
complete -F _rocoto_auto_complete rocotoview
complete -F _rocoto_auto_complete rocotocheck
complete -F _rocoto_auto_complete rocotorewind
```

Reload Bash and enter an experiment directory:

```bash
source ~/.bashrc
cd "${EXPDIR}"
rocotorun <TAB>
```

After `-d`, Bash completes the database file. After `-w`, it completes the XML
file. If the database does not exist, enter `<pslot>.db`; Rocoto will create it
when the command runs.

## 6. Re-run or rewind a failed task

Inspect the failed task before retrying:

```bash
rocotocheck \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml" \
  -c 202103231200 \
  -t gfs_stage_ic
```

After fixing the cause, rewind the task:

```bash
rocotorewind \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml" \
  -c 202103231200 \
  gfs_stage_ic
```

Then submit ready tasks again:

```bash
rocotorun \
  -d "${EXPDIR}/${PSLOT}.db" \
  -w "${EXPDIR}/${PSLOT}.xml"
```

To retry another task, replace `gfs_stage_ic` with the task name shown by
`rocotostat`.

## 7. Standalone job alternative

Rocoto is the normal way to run the complete workflow. For a manual
`stage_ic` test:

```bash
cd "${WORKDIR}/global-workflow"
sbatch dev/nimbus_jobs/c48atm_stage_ic.sh \
  --pslot "${PSLOT}" \
  --runtests "${RUNTESTS}" \
  --homeglobal "${WORKDIR}/global-workflow"
```

For a manual forecast test:

```bash
sbatch dev/nimbus_jobs/c48atm_fcst.sh \
  --pslot "${PSLOT}" \
  --runtests "${RUNTESTS}" \
  --homeglobal "${WORKDIR}/global-workflow"
```

The standalone forecast wrapper requests the C48 task count and removes stale
forecast run data before starting. It removes both the normal
`gfs_forecast.<cycle>` directory and the Nimbus double-underscore
`gfs__forecast.<cycle>` directory. It does not establish a dependency on
Rocoto's task state.

## 8. Temporary Nimbus limitations

Some Nimbus infrastructure is temporary:

- `gw_setup.nimbus` temporarily supplies a shared `prod_util` copy and the
  Rocoto 1.3.7 installation through `PATH`.
- Nimbus may not yet provide permanent `gw_run.nimbus` modules.
- Machine detection includes Nimbus login and compute hostnames and `/lfs-c1b`.
- The standalone C48 forecast currently reaches the 120-hour model output, but
  exit-time UFS/ESMF heap corruption can still make the forecast J-job fail.
  Do not treat a return code 137 as a successful forecast.

These limitations do not prevent `stage_ic` from linking initial conditions.
They should be removed once the platform stack supplies permanent modules.

## Troubleshooting

| Symptom | Cause and fix |
| --- | --- |
| `Invalid qos specification` | The XML must use QOS `normal`, not `generalPool`. Verify each `<queue>` in the XML and rerun workflow setup. |
| `Unknown` or Orion module loaded | Source `gw_setup.nimbus`, and verify [detect_machine.sh](/lfs-c1b/work/anton_fernando/global-workflow/ush/detect_machine.sh) recognizes the host. |
| `command not found: rocotorun` | Source `gw_setup.nimbus` in the login shell. |
| `gfs_stage_ic` is `FAILED` | Read `${COMROOT}/${PSLOT}/logs/2021032312/gfs_stage_ic.log`, fix the root environment issue, rewind the task, and rerun `rocotorun`. |
| `HOMEglobal not found` | Pass `--homeglobal` or ensure the XML exists at `${EXPDIR}/${PSLOT}.xml`. |
| `ufs_model_gfs.x not found` | Build GFS or use `stage_ic` only. |
| Warm start restart is at or after forecast end | Remove stale rerun restart data or select a restart before the forecast end cycle, then rewind `gfs_fcst_seg0`. |
| `fcst_table_ready_seg0: No such file or directory` | This is a secondary cleanup message from a forecast setup failure. Inspect the preceding J-job log for the actual setup or model error. |
| Forecast reaches hour 120 then aborts | This is the temporary Nimbus UFS/ESMF shutdown issue described in section 8; preserve logs and compare runtime/ESMF stack changes before retrying. |
