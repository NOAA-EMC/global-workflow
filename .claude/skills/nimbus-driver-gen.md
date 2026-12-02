# Nimbus Driver Generator

Generate SLURM driver scripts for running individual J-Jobs on Nimbus (GCP) outside the Rocoto workflow environment.

## Purpose

Create standalone driver scripts in `dev/nimbus_jobs/` that can execute individual J-Jobs for testing and validation on the Nimbus platform. These drivers replicate the Rocoto workflow setup but with hardcoded cycle dates and simplified environment initialization.

**Test Cycle Dates**: Determined by **resolution** and **workflow mode**:
- **PDY** (date) is based on **resolution**: C48 uses `20210323`, C96C48 uses `20211220`
- **RUN** (type) is based on **workflow mode**: cycled uses `gdas`, forecast-only uses `gfs`
- **cyc** (hour) is `12` for all workflows

Always verify the specific combination exists in `/lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/<resolution>/20250808/` before setting values.

## When to Use

- Creating a new test driver for a J-Job in a specific workflow (C48_ATM, C48_S2SW, etc.)
- Porting an existing workflow task to run standalone on Nimbus
- Need to test a single job without running the full Rocoto workflow

## Key Principles

The driver must bridge the gap between:
1. **Rocoto's dynamic environment** (XML-generated variables, cycle strings, resource allocation)
2. **Standalone SLURM execution** (static variables, manual resource specification)

### Critical Differences from Rocoto

| Aspect | Rocoto Path | Nimbus Driver |
|--------|-------------|---------------|
| **Resources** | `config.resources` → XML | `#SBATCH` directives |
| **Machine Detection** | Auto-detect via hostname | Hardcode `MACHINE_ID="nimbus"` |
| **Modules** | `load_modules.sh run` (full runtime) | `gw_setup.sh` (lighter setup) |
| **Environment** | XML `<envar>` tags from workflow | Explicit exports in driver |
| **Cycle Variables** | `<cyclestr>@Y@m@d@H</cyclestr>` | Hardcoded `PDY`, `cyc` |
| **Job Wrapper** | `dev/job_cards/rocoto/<job>.sh` | Direct call to J-Job |
| **Config Sourcing** | Via `jjob_header.sh` in J-Job | Same (not pre-sourced) |
| **Logging** | XML-specified in `logs/@Y@m@d@H/` | Manual redirect to `COMROOT` |

## Driver Generation Process

### Step 1: Identify the Target and Verify ICS Data

Gather information about:
- **Workflow name** (e.g., `C48_ATM`, `C48_S2SW`, `C96C48mx500_S2SW_cyc_gfs`)
- **Resolution** (e.g., `C48`, `C96C48`) - **determines PDY (cycle date)**
- **Workflow mode** (`cycled` or `forecast-only`) - **determines RUN type**
- **J-Job name** (e.g., `JGLOBAL_STAGE_IC`, `JGLOBAL_FORECAST`)
- **Task name** (e.g., `stage_ic`, `fcst`, `prep`)

**CRITICAL FIRST STEP**: Verify available ICS data for your resolution and mode:

```bash
# Check what's available for your resolution
ls -la /lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/<resolution>/20250808/
```

This shows which combinations of date and RUN type are available:

**Example for C48**:
```
gdas.20210323/      ← Cycled mode: PDY="20210323", RUN="gdas"
gfs.20210323/       ← Forecast-only: PDY="20210323", RUN="gfs"
enkfgdas.20210324/  ← Ensemble: PDY="20210324", RUN="enkfgdas"
```

**Example for C96C48**:
```
gdas.20211220/      ← Cycled mode: PDY="20211220", RUN="gdas"
enkfgdas.20211220/  ← Ensemble: PDY="20211220", RUN="enkfgdas"
(no gfs.*)          ← Forecast-only mode not available
```

**Key Principle**: The PDY and RUN combination in your driver **must match an existing directory** in the ICS data.

### Step 2: Trace the Rocoto Code Path

#### 2.1 Find the Workflow Task Definition

Location: `dev/workflow/rocoto/<workflow>_tasks.py`

For GFS workflows: `dev/workflow/rocoto/gfs_tasks.py`

```python
def stage_ic(self):
    # Find this method for your task
    resources = self.get_resource('stage_ic')
    task_name = f'{self.run}_stage_ic'
    task_dict = {
        'task_name': task_name,
        'resources': resources,
        'envars': self.envars,  # <-- Environment variables
        'cycledef': cycledef,
        'command': f'{self.HOMEglobal}/dev/job_cards/rocoto/stage_ic.sh',
        'job_name': f'{self.pslot}_{task_name}_@H',
        'log': f'{self.rotdir}/logs/@Y@m@d@H/{task_name}.log',
        'maxtries': '&MAXTRIES;',
        'dependency': dependencies
    }
```

Extract:
- Task name pattern
- Job card path
- Resource requirements
- Dependencies (informational only)

#### 2.2 Check the Job Card Wrapper

Location: `dev/job_cards/rocoto/<task>.sh`

Example pattern:
```bash
#! /usr/bin/env bash
set -x

# Source FV3GFS workflow modules
source "${HOMEglobal}/dev/ush/load_modules.sh" run

export job="<task_name>"
export jobid="${job}.$$"

# Execute the JJOB
"${HOMEglobal}/dev/jobs/JGLOBAL_<TASK>"
```

Note:
- Module loading method
- Job variable setup
- J-Job path

#### 2.3 Examine the J-Job

Location: `dev/jobs/JGLOBAL_<TASK>`

Key sections:
```bash
# Config sourcing
source "${HOMEglobal}/ush/jjob_header.sh" -e "<task>" -c "base <task> [other_configs]"

# Standard variables
source "${USHglobal}/jjob_standard_vars.sh"

# Shell setup
source "${USHglobal}/jjob_shell_setup.sh"

# Execution
"${SCRglobal}/exglobal_<task>.py"  # or .sh
```

Extract:
- Config files needed (`-c` argument)
- Required environment variables
- Execution script path

#### 2.4 Get Resource Requirements

Location: `parm/config/<workflow>/config.resources`

Find the section for your task:
```bash
case ${step} in
  "stage_ic")
    export walltime="00:15:00"
    export ntasks="1"
    export tasks_per_node="1"
    export cpus_per_task="1"
    export memory="4GB"
    ;;
esac
```

#### 2.5 Check Base Environment Variables

Location: `dev/workflow/rocoto/tasks.py` → `_set_envars()` method (lines 83-89)

Standard envars set by Rocoto:
```python
envar_dict = {
    'RUN_ENVIR': self._base.get('RUN_ENVIR', 'emc'),
    'envir': self._base.get('envir', 'para'),
    'HOMEglobal': self.HOMEglobal,
    'EXPDIR': self._base.get('EXPDIR'),
    'NET': self._base.get('NET'),
    'RUN': self.run,
    'PDY': '<cyclestr>@Y@m@d</cyclestr>',
    'cyc': '<cyclestr>@H</cyclestr>',
    'COMROOT': self._base.get('COMROOT'),
    'DATAROOT': dataroot_str
}
```

### Step 3: Generate the Driver Script

#### 3.1 Create the SBATCH Header

```bash
#!/bin/bash
#SBATCH --account=<account_name>
#SBATCH --partition=<partition>
#SBATCH --nodes=<nodes>
#SBATCH --ntasks-per-node=<tasks_per_node>
#SBATCH --cpus-per-task=<cpus_per_task>
#SBATCH --time=<walltime_in_minutes>
#SBATCH --job-name=<workflow>_<task>
#SBATCH --output=/dev/null
```

Notes:
- Convert walltime from HH:MM:SS to minutes
- Use `--output=/dev/null` (we'll redirect later)
- Keep nodes/tasks minimal for most tasks

#### 3.2 Add Command-Line Argument Parsing

Standard pattern for all drivers:
```bash
# Usage: sbatch <driver>.sh [--pslot NAME] [--runtests DIR] [--homeglobal DIR]
#                           [--expdir DIR] [--comroot DIR]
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
```

#### 3.3 Set Default Paths

```bash
# Per-user output area
export RUNTESTS="${RUNTESTS:-/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}}"
export pslot="${pslot:-<workflow_name>}"
export EXPDIR="${EXPDIR:-${RUNTESTS}/EXPDIR/${pslot}}"
export COMROOT="${COMROOT:-${RUNTESTS}/COMROOT}"

# Set up logging before any real work
logdir="${COMROOT}/${pslot}/logs"
mkdir -p "${logdir}" || exit 1
exec > "${logdir}/${SLURM_JOB_NAME}.${SLURM_JOB_ID}.out" 2>&1
```

#### 3.4 Extract or Set HOMEglobal

```bash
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
```

#### 3.5 Override Machine Detection

```bash
# Compute nodes (wcoss3-compute-*) are not matched by detect_machine.sh
export MACHINE_ID="nimbus"
```

#### 3.6 Load Workflow Environment

```bash
# Set up the workflow environment (modules, PYTHONPATH)
source "${HOMEglobal}/dev/ush/gw_setup.sh"

export PYTHONPATH="${HOMEglobal}/ush/python:${HOMEglobal}/sorc/gdas.cd/sorc/jcb/src:${PYTHONPATH}"
```

**Note**: Use `gw_setup.sh`, NOT `load_modules.sh run`. The setup script provides:
- Lighter-weight modules suitable for workflow preparation
- Proper `PYTHONPATH` for workflow Python scripts
- Avoids heavy runtime modules that may conflict

#### 3.7 Set Job-Specific Variables

```bash
# Job variables for <task>
export RUN_ENVIR="emc"
export envir="para"
export NET="gfs"
export RUN="<run_type>"  # Based on workflow mode
export PDY="<yyyymmdd>"  # Based on resolution
export cyc="12"
export DATAROOT="${RUNTESTS}/RUNDIRS/${pslot}/${RUN}.${PDY}${cyc}"
export job="<task_name>"
export jobid="${job}.$$"

mkdir -p "${DATAROOT}"
```

**Setting PDY and RUN**:

These values are determined by checking available ICS data in Step 1:

1. **PDY is determined by RESOLUTION**:
   - **C48** workflows → `PDY="20210323"`
   - **C96C48** workflows → `PDY="20211220"`

2. **RUN is determined by WORKFLOW MODE**:
   - **Cycled mode** → `RUN="gdas"` (stages from previous analysis)
   - **Forecast-only mode** → `RUN="gfs"` (cold start)
   - **Ensemble** → `RUN="enkfgdas"`

3. **Verify the combination exists**:
   ```bash
   ls /lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/<resolution>/20250808/<run>.<PDY>/
   ```
   
   The directory `<run>.<PDY>` must exist (e.g., `gdas.20211220` or `gfs.20210323`).

**Other values**:
- `cyc="12"`: Standard test cycle hour (available for all resolutions)
- `NET="gfs"`: All current test workflows use GFS
- Keep `RUN_ENVIR="emc"` and `envir="para"` for consistency

**Example**:
For C96C48mx500_S2SW_cyc_gfs (a cycled workflow at C96C48 resolution):
- Resolution is C96C48 → `PDY="20211220"`
- Mode is cycled → `RUN="gdas"`
- Verify: `gdas.20211220/` exists ✓

#### 3.8 Execute the J-Job

```bash
"${HOMEglobal}/dev/jobs/JGLOBAL_<TASK>"
```

**Do NOT**:
- Call the job card wrapper (`dev/job_cards/rocoto/<task>.sh`)
- Pre-source config files
- Use `load_modules.sh run` before the J-Job

The J-Job handles config sourcing via `jjob_header.sh` internally.

### Step 4: Document the Driver

Add a comment block at the top after the SBATCH directives:

```bash
# Usage: sbatch <driver>.sh [--pslot NAME] [--runtests DIR] [--homeglobal DIR]
#                           [--expdir DIR] [--comroot DIR]
# Each option overrides the environment variable of the same name (pslot, RUNTESTS,
# HOMEglobal, EXPDIR, COMROOT), which in turn overrides the built-in default.
# If HOMEglobal is not given, it is read from the experiment XML (${EXPDIR}/${pslot}.xml),
# so the experiment must be created (setup_expt.py and setup_xml.py) before running this job.
```

## Driver Template

Complete template structure:

```bash
#!/bin/bash
#SBATCH --account=<ACCOUNT>
#SBATCH --partition=<PARTITION>
#SBATCH --nodes=<N>
#SBATCH --ntasks-per-node=<T>
#SBATCH --cpus-per-task=<C>
#SBATCH --time=<MINUTES>
#SBATCH --job-name=<workflow>_<task>
#SBATCH --output=/dev/null

# Usage documentation
# [...]

# Parse command-line arguments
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

# Set default paths
export RUNTESTS="${RUNTESTS:-/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}}"
export pslot="${pslot:-<workflow>}"
export EXPDIR="${EXPDIR:-${RUNTESTS}/EXPDIR/${pslot}}"
export COMROOT="${COMROOT:-${RUNTESTS}/COMROOT}"

# Redirect output
logdir="${COMROOT}/${pslot}/logs"
mkdir -p "${logdir}" || exit 1
exec > "${logdir}/${SLURM_JOB_NAME}.${SLURM_JOB_ID}.out" 2>&1

# Extract HOMEglobal from XML if not provided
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

# Override machine detection for compute nodes
export MACHINE_ID="nimbus"

# Set up workflow environment
source "${HOMEglobal}/dev/ush/gw_setup.sh"

export PYTHONPATH="${HOMEglobal}/ush/python:${HOMEglobal}/sorc/gdas.cd/sorc/jcb/src:${PYTHONPATH}"

# Job variables
export RUN_ENVIR="emc"
export envir="para"
export NET="gfs"
export RUN="<run>"        # gdas (cycled), gfs (forecast-only), or enkfgdas (ensemble)
export PDY="<yyyymmdd>"   # 20210323 (C48) or 20211220 (C96C48)
export cyc="12"
export DATAROOT="${RUNTESTS}/RUNDIRS/${pslot}/${RUN}.${PDY}${cyc}"
export job="<task>"
export jobid="${job}.$$"

mkdir -p "${DATAROOT}"

# Execute J-Job
"${HOMEglobal}/dev/jobs/JGLOBAL_<TASK>"
```

## Common Pitfalls

### 1. Using `load_modules.sh run` Instead of `gw_setup.sh`

**Wrong**:
```bash
source "${HOMEglobal}/dev/ush/load_modules.sh" run
```

**Right**:
```bash
source "${HOMEglobal}/dev/ush/gw_setup.sh"
```

**Why**: The driver is a workflow setup script, not a runtime job card. The `gw_setup.sh` loads `gw_setup.${MACHINE_ID}` modules, while `load_modules.sh run` loads full runtime modules (`gw_run.${MACHINE_ID}`) which can conflict with the environment the J-Job expects.

### 2. Calling the Job Card Wrapper

**Wrong**:
```bash
"${HOMEglobal}/dev/job_cards/rocoto/stage_ic.sh"
```

**Right**:
```bash
"${HOMEglobal}/dev/jobs/JGLOBAL_STAGE_IC"
```

**Why**: The job card wrapper would call `load_modules.sh run` again, potentially causing module conflicts. The driver already set up the environment.

### 3. Pre-Sourcing Config Files

**Wrong**:
```bash
source "${EXPDIR}/config.base"
source "${EXPDIR}/config.stage_ic"
"${HOMEglobal}/dev/jobs/JGLOBAL_STAGE_IC"
```

**Right**:
```bash
# Just call the J-Job; it sources configs internally
"${HOMEglobal}/dev/jobs/JGLOBAL_STAGE_IC"
```

**Why**: The J-Job calls `jjob_header.sh` which sources the configs. Pre-sourcing can cause variable conflicts or unexpected behavior.

### 4. Not Overriding MACHINE_ID

**Wrong**:
```bash
# Let detect_machine.sh auto-detect
source "${HOMEglobal}/dev/ush/gw_setup.sh"
```

**Right**:
```bash
export MACHINE_ID="nimbus"
source "${HOMEglobal}/dev/ush/gw_setup.sh"
```

**Why**: Compute nodes (`wcoss3-compute-*`) don't match the nimbus detection pattern in `ush/detect_machine.sh`. Without the override, the machine will be misdetected.

### 5. Not Redirecting SLURM Output

**Wrong**:
```bash
#SBATCH --output=logs/%x.%j.out
```

**Right**:
```bash
#SBATCH --output=/dev/null

# ... later in script ...
logdir="${COMROOT}/${pslot}/logs"
mkdir -p "${logdir}" || exit 1
exec > "${logdir}/${SLURM_JOB_NAME}.${SLURM_JOB_ID}.out" 2>&1
```

**Why**: SBATCH directives cannot expand variables, so paths would be relative to submission directory. Manual redirection ensures logs go to the correct location.

## Task-Specific Considerations

### For Forecast Tasks (fcst, efcs)

May need additional variables:
```bash
export FHMAX="<forecast_hours>"
export FHOUT="<output_frequency>"
```

### For Analysis Tasks (anal, prep)

May need observation-related variables:
```bash
export DMPDIR="<dump_directory>"
export IODADIR="<ioda_directory>"
```

### For Ensemble Tasks (enkfgdas)

May need ensemble member specification for member-specific tasks:
```bash
export ENSMEM="<member_number>"  # e.g., "001"
```

### For Post-Processing Tasks (upp, atmos_products)

May need forecast hour specification:
```bash
export FHRLST="<forecast_hour_list>"  # e.g., "000 006 012"
```

## File Naming Convention

Place drivers in: `dev/nimbus_jobs/`

Naming pattern: `<workflow>_<task>.sh`

Examples:
- `c48atm_stage_ic.sh` → C48_ATM workflow, stage_ic task
- `c48atm_fcst.sh` → C48_ATM workflow, fcst task
- `c48s2sw_stage_ic.sh` → C48_S2SW workflow, stage_ic task

Use lowercase for consistency with existing drivers.

## Workflow-Specific Defaults

PDY depends on **resolution**, RUN depends on **workflow mode**. Use `cyc="12"` for all workflows.

### C48 Resolution Workflows

**Available ICS**: `/lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/C48/20250808/`
- `gdas.20210323/` - Cycled mode
- `gfs.20210323/` - Forecast-only mode
- `enkfgdas.20210324/` - Ensemble

**C48_ATM (forecast-only example)**:
```bash
export pslot="${pslot:-c48_atm}"
export NET="gfs"
export RUN="gfs"         # Forecast-only mode
export PDY="20210323"    # C48 resolution
export cyc="12"
```

**C48_S2SW cycled (hypothetical)**:
```bash
export pslot="${pslot:-c48_s2sw}"
export NET="gfs"
export RUN="gdas"        # Cycled mode
export PDY="20210323"    # C48 resolution
export cyc="12"
```

**C48 ensemble**:
```bash
export pslot="${pslot:-c48_atm}"
export NET="gfs"
export RUN="enkfgdas"
export PDY="20210324"    # Note: ensemble uses next day
export cyc="12"
export ENSMEM="<member_number>"  # e.g., "001"
```

### C96C48 Resolution Workflows

**Available ICS**: `/lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/C96C48/20250808/`
- `gdas.20211220/` - Cycled mode (only option available)
- `enkfgdas.20211220/` - Ensemble

**C96C48mx500_S2SW_cyc_gfs (cycled)**:
```bash
export pslot="${pslot:-c96c48mx500_s2sw}"
export NET="gfs"
export RUN="gdas"        # Cycled mode (only option for C96C48)
export PDY="20211220"    # C96C48 resolution
export cyc="12"
```

**C96C48 ensemble**:
```bash
export pslot="${pslot:-c96c48mx500_s2sw}"
export NET="gfs"
export RUN="enkfgdas"
export PDY="20211220"
export cyc="12"
export ENSMEM="<member_number>"  # e.g., "001"
```

**Note**: Forecast-only mode (`gfs.*`) is not available for C96C48 resolution.

## Checklist

Before submitting a generated driver:

- [ ] **ICS data verified**: Directory `<run>.<PDY>` exists at `/lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/<resolution>/20250808/`
- [ ] **PDY set by resolution**: C48 → `20210323`, C96C48 → `20211220`
- [ ] **RUN set by workflow mode**: cycled → `gdas`, forecast-only → `gfs`, ensemble → `enkfgdas`
- [ ] **PDY + RUN combination exists**: `ls /lfs-c1b/.../ICSDIR/<resolution>/20250808/<run>.<PDY>/` succeeds
- [ ] **cyc is correct**: Use `cyc="12"` (available for all resolutions)
- [ ] SBATCH directives match resource requirements
- [ ] `MACHINE_ID="nimbus"` is set before `gw_setup.sh`
- [ ] `gw_setup.sh` is sourced (NOT `load_modules.sh run`)
- [ ] `PYTHONPATH` includes `ush/python` and `gdas.cd` paths
- [ ] Job variables (`RUN_ENVIR`, `envir`, `NET`, `RUN`, etc.) are set
- [ ] `DATAROOT` is created before J-Job execution
- [ ] J-Job path is correct (`dev/jobs/JGLOBAL_<TASK>`)
- [ ] Output is redirected to `${COMROOT}/${pslot}/logs/`
- [ ] Usage documentation is included

## References

- Rocoto task definitions: `dev/workflow/rocoto/*_tasks.py`
- Job card wrappers: `dev/job_cards/rocoto/*.sh`
- J-Jobs: `dev/jobs/JGLOBAL_*`
- Resource configs: `parm/config/*/config.resources`
- Example driver: `dev/nimbus_jobs/c48atm_stage_ic.sh`

## Common Issues and Solutions

### Issue: FileNotFoundError for ICS files

**Error**: `Target file '.../ICSDIR/.../gfs.YYYYMMDD/...' does not exist`

**Cause**: The `RUN` type doesn't match available ICS data. For example, using `RUN="gfs"` when only `gdas.YYYYMMDD/` exists.

**Solution**:
1. Check what ICS data exists:
   ```bash
   ls /lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/<resolution>/20250808/
   ```
2. Update driver's `RUN` variable to match an existing directory
3. For cycled workflows, typically use `RUN="gdas"`
4. For forecast-only workflows, use `RUN="gfs"` (if available)

### Issue: Wrong cycle date

**Error**: ICS files not found even though `RUN` type is correct

**Cause**: PDY doesn't match the resolution's available test data.

**Solution**:
1. Verify resolution (C48 vs C96C48)
2. Set PDY accordingly:
   - C48 → `PDY="20210323"`
   - C96C48 → `PDY="20211220"`

### Issue: ICSDIR shows "UNDEFINED"

**Cause**: Experiment was created without setting `ICSDIR_ROOT` environment variable, or `config.stage_ic` has wrong path.

**Solution**:
Edit `${EXPDIR}/${pslot}/config.stage_ic`:
```bash
# Change from:
export ICSDIR="UNDEFINED/..."

# To the full path:
export ICSDIR="/lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/<resolution>/20250808"
```

## Real-World Example

**Task**: Create driver for C96C48mx500_S2SW_cyc_gfs workflow's stage_ic job

**Step 1**: Check ICS data
```bash
$ ls /lfs-c1b/work/global-workflow-data/global_workflow_ics/ICSDIR/C96C48/20250808/
gdas.20211220  enkfgdas.20211220
```

**Step 2**: Determine variables
- Resolution: C96C48 → `PDY="20211220"`
- Workflow mode: cycled (from workflow name) → `RUN="gdas"`
- Verify combination: `gdas.20211220/` exists ✓

**Step 3**: Set driver variables
```bash
export NET="gfs"
export RUN="gdas"       # Cycled mode
export PDY="20211220"   # C96C48 resolution
export cyc="12"
export pslot="${pslot:-c96c48mx500_s2sw}"
```

**Result**: Driver successfully stages 21 initial condition files from `gdas.20211220/`.
