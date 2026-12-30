# Transferring Data from WCOSS2 to Ursa and to a Google Cloud Storage Bucket

This guide moves a large data set from WCOSS2 (Dogwood or Cactus) to Ursa and
then into a Google Cloud Storage (GCS) bucket, so it can be pulled onto Nimbus.
The path goes through HPSS, because WCOSS2 only allows outbound transfers and
batch jobs cannot answer the YubiKey prompt that a direct `scp` to Ursa needs.

For the WCOSS2-to-HPSS step, including an argument-based `to_hpss.sh` script,
see [Transferring Data from WCOSS2 to HPSS](wcoss2_hpss_transfer.md).

```text
WCOSS2 (PBS job, htar) -> HPSS -> Ursa (Slurm job, hsi get) -> GCS bucket -> Nimbus
```

For general GCS rules, including the check for restricted (`rstprod`) data, see
[gcs_transfer.md](gcs_transfer.md). Restricted data must not be uploaded without
authorization.

Two methods are described:

1. [Method 1](#method-1-step-by-step-manual): run each step by hand.
2. [Method 2](#method-2-one-step-script): use `dev/ush/hpss_to_gcs.sh` to do the
   HPSS download and the bucket upload in one Slurm job.

Placeholders in angle brackets must be replaced, except that `-A` defaults to
`fv3-cpu`, `-p` defaults to `u1-service`, `-j` defaults to
`wcoss-eae-project-1`, `-b` defaults to `gs://wcoss-anton-space1`, and `-d`
defaults to `dir_name_bucket`.

## 0. One-time setup

### Authenticate to GCS on an Ursa login node

Batch jobs cannot open a browser, so authenticate once on a login node. The
credentials are saved under `${HOME}/.config/gcloud` and are reused by batch
jobs as long as your home directory is visible on the compute node.

```bash
gcloud auth login --no-launch-browser
gcloud config set project <gcp-project-id>
gcloud storage ls gs://<bucket-name>      # must list without an error
```

Do not put passwords, tokens or service-account key files in `.bashrc` or in the
repository. Authentication cannot be stored in `.bashrc`: the login needs a
browser code and the resulting credentials are already stored by `gcloud`.

### Make gcloud available in your shell

`.bashrc` is read only by interactive shells. Slurm and PBS batch scripts do
not read it. The Google Cloud SDK installer adds these lines to `.bashrc`:

```bash
if [ -f "${HOME}/google-cloud-sdk/path.bash.inc" ]; then . "${HOME}/google-cloud-sdk/path.bash.inc"; fi
if [ -f "${HOME}/google-cloud-sdk/completion.bash.inc" ]; then . "${HOME}/google-cloud-sdk/completion.bash.inc"; fi
```

You can also set the default project in `.bashrc` so you do not have to pass it
each time:

```bash
export CLOUDSDK_CORE_PROJECT="<gcp-project-id>"
```

Because batch jobs ignore `.bashrc`, a batch script must source the SDK itself:

```bash
source "${HOME}/google-cloud-sdk/path.bash.inc"
```

The script in Method 2 does this for you.

### Find your Slurm account and partition on Ursa

```bash
sacctmgr show assoc user=${USER} format=user,account,partition,qos
```

`dev/workflow/hosts/ursa.yaml` uses the `u1-service` partition for service and
transfer tasks and `u1-compute` for batch tasks. Use the partition that can reach
the internet from your account; if uploads cannot connect, try the other one.

## Method 1: Step by step (manual)

### Step 1. On WCOSS2: archive the data to HPSS

HPSS is reached with `hsi` and `htar`, which are already on `PATH` on WCOSS2.
Transfers off WCOSS2 must run in a PBS job in the `dev_transfer` queue. Do not
run them on a login node.

HPSS paths are case sensitive. On WCOSS2 `${USER}` is lower case, for example
`anton.fernando`. Use the same spelling when you read the files back.

Save this as `to_hpss.sh`. The script takes the exact local directory, the
HPSS archive name and, optionally, the HPSS destination directory:

```bash
#!/bin/bash
#PBS -N to_hpss
#PBS -j oe
#PBS -A GFS-DEV
#PBS -q dev_transfer
#PBS -l select=1:ncpus=1:mem=8GB
#PBS -l place=vscatter:shared
#PBS -l walltime=06:00:00

set -euo pipefail

DEFAULT_HPSS_DIR="/NCEPDEV/emc-global/1year/${USER}/wcoss2_transfers"
HPSS_DIR="${HPSS_DIR:-}"
LOCAL_DIRS=()
LOCAL_DIR_SUBS=()
ARCHIVE_NAME="${ARCHIVE_NAME:-}"
LOCAL_DIR_ENV="${LOCAL_DIR:-}"
LOCAL_DIR_SUBS_ENV="${LOCAL_DIR_SUBS:-}"
LOCAL_DIRS_ENV="${LOCAL_DIRS:-}"

LOG_DIR="${HOME}/hpss_transfer_outputs"
mkdir -p "${LOG_DIR}"
JOB_TAG="${PBS_JOBID:-manual}"
LOG_FILE="${LOG_DIR}/to_hpss.${JOB_TAG}.log"
exec > "${LOG_FILE}" 2>&1

echo "===== HPSS transfer job started: $(date -u '+%Y-%m-%d %H:%M:%S UTC') ====="

if [[ -n "${LOCAL_DIR_ENV}" ]]; then
    LOCAL_DIRS+=("${LOCAL_DIR_ENV}")
fi
if [[ -n "${LOCAL_DIR_SUBS_ENV}" ]]; then
    IFS=':' read -r -a ENV_LOCAL_DIR_SUBS <<< "${LOCAL_DIR_SUBS_ENV}"
    LOCAL_DIR_SUBS=("${ENV_LOCAL_DIR_SUBS[@]}")
fi
if [[ -n "${LOCAL_DIRS_ENV}" ]]; then
    IFS=':' read -r -a ENV_LOCAL_DIRS <<< "${LOCAL_DIRS_ENV}"
    LOCAL_DIRS=("${ENV_LOCAL_DIRS[@]}")
fi

usage() {
    cat << EOF
Usage: $0 --local-dir DIR [--local-dir DIR ...] --archive-name NAME
       [--hpss-dir DIR] [--local-dir-sub DIR ...]
EOF
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        --local-dir)
            [[ $# -ge 2 ]] || { echo "ERROR: --local-dir requires a directory" >&2; exit 1; }
            LOCAL_DIRS+=("$2")
            shift 2
            ;;
        --local-dir-sub)
            [[ $# -ge 2 ]] || { echo "ERROR: --local-dir-sub requires a directory" >&2; exit 1; }
            LOCAL_DIR_SUBS+=("$2")
            shift 2
            ;;
        --archive-name)
            [[ $# -ge 2 ]] || { echo "ERROR: --archive-name requires a name" >&2; exit 1; }
            ARCHIVE_NAME="$2"
            shift 2
            ;;
        --hpss-dir)
            [[ $# -ge 2 ]] || { echo "ERROR: --hpss-dir requires a path" >&2; exit 1; }
            HPSS_DIR="$2"
            shift 2
            ;;
        -h|--help)
            usage
            exit 0
            ;;
        *)
            echo "ERROR: unknown argument: $1" >&2
            usage >&2
            exit 1
            ;;
    esac
done

HPSS_DIR="${HPSS_DIR:-${DEFAULT_HPSS_DIR}}"

if [[ ${#LOCAL_DIRS[@]} -eq 0 ]]; then
    echo "ERROR: at least one --local-dir is required" >&2
    exit 1
fi
if [[ -z "${ARCHIVE_NAME}" ]]; then
    echo "ERROR: --archive-name is required" >&2
    exit 1
fi
if [[ "${ARCHIVE_NAME}" == */* ]]; then
    echo "ERROR: archive name must not contain a path: ${ARCHIVE_NAME}" >&2
    exit 1
fi
if [[ "${ARCHIVE_NAME}" != *.tar ]]; then
    ARCHIVE_NAME="${ARCHIVE_NAME}.tar"
fi

for local_dir in "${LOCAL_DIRS[@]}"; do
    local_dir="${local_dir%/}"
    if [[ "${local_dir}" != /lfs/* || ! -d "${local_dir}" ]]; then
        echo "ERROR: invalid or missing --local-dir: ${local_dir}" >&2
        exit 1
    fi
done

if [[ ${#LOCAL_DIR_SUBS[@]} -gt 0 ]]; then
    if [[ ${#LOCAL_DIRS[@]} -ne 1 ]]; then
        echo "ERROR: --local-dir-sub requires exactly one --local-dir" >&2
        exit 1
    fi
    for subdir in "${LOCAL_DIR_SUBS[@]}"; do
        if [[ "${subdir}" == /* || "${subdir}" == ".." ]]; then
            echo "ERROR: --local-dir-sub must be relative: ${subdir}" >&2
            exit 1
        fi
        if [[ ! -d "${LOCAL_DIRS[0]%/}/${subdir}" ]]; then
            echo "ERROR: local subdirectory does not exist: ${LOCAL_DIRS[0]%/}/${subdir}" >&2
            exit 1
        fi
    done
fi

HPSS_TAR="${HPSS_DIR}/${ARCHIVE_NAME}"
HPSS_INDEX="${HPSS_TAR}.idx"

trap 'rc=$?; echo "TRANSFER FAILED: ${HPSS_TAR:-unknown archive}"; echo "Log file: ${LOG_FILE}"; exit ${rc}' ERR

echo "Archive name: ${ARCHIVE_NAME}"
echo "HPSS destination: ${HPSS_DIR}"
echo "Local directories:"
printf '  %s\n' "${LOCAL_DIRS[@]}"
if [[ ${#LOCAL_DIR_SUBS[@]} -gt 0 ]]; then
    echo "Selected subdirectories:"
    printf '  %s\n' "${LOCAL_DIR_SUBS[@]}"
fi

if hsi "ls -d ${HPSS_DIR}" >/dev/null 2>&1; then
    echo "HPSS directory exists; skipping creation: ${HPSS_DIR}"
else
    echo "Creating HPSS directory: ${HPSS_DIR}"
    hsi "mkdir -p ${HPSS_DIR}"
fi

if hsi "ls ${HPSS_TAR}" > /dev/null 2>&1; then
    echo "Overwriting existing HPSS archive: ${HPSS_TAR}"
    hsi "rm ${HPSS_TAR}"
else
    echo "No tar named ${HPSS_TAR} exists; creating new archive"
fi
if hsi "ls ${HPSS_INDEX}" > /dev/null 2>&1; then
    echo "Overwriting existing HPSS index: ${HPSS_INDEX}"
    hsi "rm ${HPSS_INDEX}"
fi

echo "Creating archive: ${HPSS_TAR}"
create_htar_archive() {
    set +e
    if [[ ${#LOCAL_DIR_SUBS[@]} -gt 0 ]]; then
        cd "${LOCAL_DIRS[0]%/}"
        htar -cvhPf "${HPSS_TAR}" "${LOCAL_DIR_SUBS[@]}"
    elif [[ ${#LOCAL_DIRS[@]} -eq 1 ]]; then
        local_dir="${LOCAL_DIRS[0]%/}"
        cd "$(dirname "${local_dir}")"
        htar -cvhPf "${HPSS_TAR}" "$(basename "${local_dir}")"
    else
        htar -cvhPf "${HPSS_TAR}" "${LOCAL_DIRS[@]}"
    fi
    htar_rc=$?
    set -e

    if [[ ${htar_rc} -ne 0 ]]; then
        echo "ERROR: htar failed with return status ${htar_rc}"
        if grep -Fq "hpss_WriteList error -27" "${LOG_FILE}"; then
            echo "ERROR: HPSS write failed: hpss_WriteList error -27"
            echo "ERROR: the archive reached an HPSS size limit; split it into smaller tar files below 3 TiB"
        fi
        echo "TRANSFER FAILED: ${HPSS_TAR}"
        echo "Log file: ${LOG_FILE}"
        exit "${htar_rc}"
    fi
}
create_htar_archive

hsi "ls -l ${HPSS_TAR}"
echo "TRANSFER SUCCESSFUL: ${HPSS_TAR}"
echo "Log file: ${LOG_FILE}"
echo "===== HPSS transfer job finished: $(date -u '+%Y-%m-%d %H:%M:%S UTC') ====="
trap - ERR
```

Notes:

- `-h` follows symbolic links, so the archive holds real files. COMROOT entries
  are often links to the real directories.
- `-P` creates parent directories on HPSS.
- Running `cd` first keeps the paths inside the tar relative.
- The `place=vscatter:shared` line is required by the WCOSS2 submit hook. Without
  it, `qsub` can fail with `validate hook failed with not enough values to
  unpack`.
- `hsi put` skips directories unless `-R` is given and does not follow links, so
  use `htar` for directories.
- htar rejects single files larger than about 64 GB and long path names. If a
  failure occurs, archive each top-level directory (for example one
  `gfs.<date>` directory) as its own tar.
- Check the size first with `du -shL <directory>` to set the walltime. A 230 GB
  archive took about 23 minutes at about 180 MB/s in one test.

Submit and check:

```bash
cd "${HOME}"

qsub -v "LOCAL_DIR=/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026,ARCHIVE_NAME=obs-2026" \
  to_hpss.sh
qstat -u ${USER}
```

To use a custom HPSS directory, include it as the third argument:

```bash
qsub -v "LOCAL_DIR=/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026,ARCHIVE_NAME=obs-2026,HPSS_DIR=/NCEPDEV/emc-global/1year/${USER}/custom" \
  to_hpss.sh
```

WCOSS2 PBS does not support `qsub -F`. Use `-v` and submit from a writable
directory such as `${HOME}`; PBS otherwise cannot create the job output file.
For several selected subdirectories, use colon-separated values:

```bash
qsub -v "LOCAL_DIR=/lfs/h2/emc/gfstemp/emc.global/IC/hpssrestart,LOCAL_DIR_SUBS=gdas.20261207:gdas.20261208:enkfgdas.20261207:enkfgdas.20261208,ARCHIVE_NAME=hpssrestart" \
  to_hpss.sh
```

When the job ends, read
`${HOME}/hpss_transfer_outputs/to_hpss.<jobid>.log`. A successful run contains
`TRANSFER SUCCESSFUL`; a failed run contains `TRANSFER FAILED`. Confirm the
files exist:

```bash
hsi ls -l /NCEPDEV/emc-global/1year/${USER}/wcoss2_transfers
```

You will see the tar and a small `.tar.idx` index file. Only the tar is needed
from here on.

### Step 2. On Ursa: download the tar from HPSS

Use a Slurm job or an interactive allocation, not a login node, because the file
can be hundreds of gigabytes. Make sure the staging directory has enough free
space.

```bash
export STAGING=/scratch3/NCEPDEV/global/${USER}/hpss_to_gcs
mkdir -p "${STAGING}" && cd "${STAGING}"
T=<name-of-the-tar>.tar
hsi "get ${T} : /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/${T}"
ls -l "${T}"
```

`hsi get` takes the local name first and the HPSS path second. Use the exact
HPSS spelling of your user name, which is usually lower case.

### Step 3. Upload the tar to the bucket

A bucket "folder" is only an object-name prefix, so it is created by the
upload. The trailing `/` matters:

```bash
gcloud storage cp "${T}" gs://<bucket-name>/<folder>/
```

Common mistakes: writing `gs:` instead of `gs://`, and leaving off the trailing
`/`, which can name the object after the folder.

If you run this in a batch job, source the SDK first and check access:

```bash
source "${HOME}/google-cloud-sdk/path.bash.inc"
gcloud storage ls gs://<bucket-name> || echo "authenticate on the login node first"
```

### Step 4. Verify the upload

```bash
gcloud storage ls -l gs://<bucket-name>/<folder>/
gcloud storage hash "${T}"
gcloud storage hash gs://<bucket-name>/<folder>/"${T}"
```

The `crc32c_hash` values must match.

### Step 5. On Nimbus: download and extract

Run this in a Slurm job in the `compute-c1b` partition, with at least as much
free space as the tar. Check `gcloud auth list` first.

```bash
DEST=/lfs-c1b/work/global-workflow-data/global_workflow_exp_data/${USER%_hpc_noaa_gov}/<folder>
mkdir -p "${DEST}"
gcloud storage cp gs://<bucket-name>/<folder>/"${T}" "${DEST}/"
tar -xf "${DEST}/${T}" -C "${DEST}"
```

### Step 6. Clean up

After the Nimbus copy is checked, remove the temporary copies:

```bash
hsi rm /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/${T}
hsi rm /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/${T}.idx
rm -f "${STAGING}/${T}"
gcloud storage rm gs://<bucket-name>/<folder>/"${T}"
```

## Method 2: One-step script

Step 1 (archiving to HPSS on WCOSS2) is the same as in Method 1. After that,
[hpss_to_gcs.sh](../dev/ush/hpss_to_gcs.sh) does Steps 2 to 4 in one Slurm job:
it downloads each tar from HPSS to Ursa scratch, uploads it to the bucket,
compares the CRC32C checksums and optionally removes the staged copy.

### Usage

Run it on an Ursa login node after the one-time setup in section 0. By default it
submits itself with `sbatch`.

```bash
# Download and upload one or several named HPSS tar files:
dev/ush/hpss_to_gcs.sh \
  -R /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/ \
  -H <name>.tar

# Download and upload every *.tar file in an HPSS directory:
dev/ush/hpss_to_gcs.sh \
  -F /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/
```

Options:

| Option | Meaning |
| ------ | ------- |
| `-A ACCOUNT` | Slurm account. Default `fv3-cpu` |
| `-p PARTITION` | Slurm partition. Default `u1-service` |
| `-H INPUT` | Upload/list input. Accept a staged filename, directory, glob or colon-separated list such as `run1.tar:run2.tar:*.tar`. In download mode, it is the base name/glob to select from `-R` or `-F` |
| `-R HPSS_LOCATION` | HPSS archive path or directory used as the download source. Archive names need not end in `.tar`. Repeat or colon-separate several locations |
| `-F HPSS_DIRECTORY` | HPSS directory containing tar files. Every `.tar` entry is transferred. For several directories, repeat `-F` or list them after one `-F` |
| `-b BUCKET` | Bucket name or URL. The script accepts `wcoss-anton-space1` or `gs://wcoss-anton-space1`. Default `wcoss-anton-space1` |
| `-d PREFIX` | Folder (prefix) inside the bucket. Default `dir_name_bucket` |
| `-s DIR` | Staging directory on Ursa. Default `/scratch3/NCEPDEV/global/${USER}/hpss_to_gcs` |
| `-t TIME` | Slurm walltime. Default `08:00:00` |
| `-q QOS` | Slurm QOS |
| `-g DIR` | Google Cloud SDK directory. Default `${HOME}/google-cloud-sdk` |
| `-j PROJECT` | GCP project ID. Default `wcoss-eae-project-1` |
| `-D` | Download only (HPSS to Ursa staging). Without `-D` or `-U`, both stages run |
| `-U` | Upload only (staging to bucket, with checksum check). Use `-H`/`-F` to pick files, or omit both to upload every `*.tar` in the staging directory |
| `-UD` | Download and upload. `-UD` is the explicit combined form; omitting both `-D` and `-U` also runs both stages |
| `-r` | Remove the staged copy after the upload is verified (not valid with `-D` alone) |
| `-L` | Run in the current shell instead of submitting a job (inside `salloc`) |
| `-n` | Print the `sbatch` command and exit |
| `-h` | Show help |

During upload, the log reports 5%, 10%, 15%, and every subsequent 5% milestone,
along with elapsed time and estimated remaining time. The final line reports
100% and total elapsed time. CRC32C verification is performed after the upload
starts, so a large CRC calculation does not delay the transfer.

Example with two files:

```bash
dev/ush/hpss_to_gcs.sh -A fv3-cpu -p u1-service -j wcoss-eae-project-1 -t 10:00:00 \
  -R /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/ \
  -H run1.tar:run2.tar \
  -b gs://<bucket-name> -d <folder> -s /scratch3/NCEPDEV/global/${USER}/stage -r
```

All files in one run must have different names, because they share one staging
directory and one bucket folder. The script stops if two names are the same.

Use `-n` first to see the exact `sbatch` command without submitting anything.

Concrete examples for each case:

```bash
# 1. Preview an upload-only transfer:
dev/ush/hpss_to_gcs.sh -n -U \
  -H hpssrestar.enkfgdas20261207.part01.tar \
  -s /scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs \
  -b wcoss-anton-space1 \
  -d cathy_wcoss2/part2 \
  -t 12:00:00

# 2. Upload only one already-staged part:
dev/ush/hpss_to_gcs.sh -U \
  -H hpssrestar.enkfgdas20261207.part01.tar \
  -s /scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs \
  -b wcoss-anton-space1 \
  -d cathy_wcoss2/part2 \
  -t 12:00:00

# 3. Upload every staged .tar file:
dev/ush/hpss_to_gcs.sh -U \
  -s /scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs \
  -b wcoss-anton-space1 \
  -d cathy_wcoss2/part2 \
  -t 12:00:00

# 4. Download only one archive from HPSS:
dev/ush/hpss_to_gcs.sh -D \
  -R /NCEPDEV/emc-global/1year/anton.fernando/dogwood_xfer/hpssrestar.enkfgdas20261207.part01.tar \
  -s /scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs \
  -t 12:00:00

# 5. Download all matching parts from HPSS, then upload them:
dev/ush/hpss_to_gcs.sh \
  -R /NCEPDEV/emc-global/1year/anton.fernando/dogwood_xfer/ \
  -H 'hpssrestar.enkfgdas20261207.part*.tar' \
  -s /scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs \
  -b wcoss-anton-space1 \
  -d cathy_wcoss2/part2 \
  -t 12:00:00
```

This uploads:

```text
/scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs/hpssrestar.enkfgdas20261207.part01.tar
```

to:

```text
gs://wcoss-anton-space1/cathy_wcoss2/part2/hpssrestar.enkfgdas20261207.part01.tar
```

For a one-step HPSS download and GCS upload:

```bash
dev/ush/hpss_to_gcs.sh \
  -R /NCEPDEV/emc-global/1year/anton.fernando/dogwood_xfer/ \
  -H 'hpssrestar.enkfgdas20261207.part*.tar' \
  -s /scratch3/NCEPDEV/global/Anton.Fernando/hpss_to_gcs \
  -b wcoss-anton-space1 \
  -d cathy_wcoss2/part2 \
  -t 12:00:00
```

To run the stages separately, add `-D` or `-U` (use the same `-s` staging
directory for both):

```bash
# 1. HPSS -> Ursa staging only:
dev/ush/hpss_to_gcs.sh -D -F /NCEPDEV/emc-global/1year/anton.fernando/wcoss2_transfers/

# 2. Later, staging -> bucket only (all staged *.tar files), every 10 minutes:
dev/ush/hpss_to_gcs.sh -U -r

# Upload selected staged files with a glob or colon-separated list:
dev/ush/hpss_to_gcs.sh -U -H 'run1.tar:run2.tar:part*.tar'
```

### What the job does

With `-D` only the download step (3) runs; with `-U` only steps 1, 2 and 4 to 6
run (`hsi` is then needed only for `-F`). In `-U` mode an object that is already
in the bucket with a matching checksum is not uploaded again.

1. Sources the Google Cloud SDK and stops if `gcloud` or `hsi` is missing.
2. Checks that the bucket is reachable and stops with a message to authenticate
   on the login node if it is not.
3. For each `-H` file, downloads it with `hsi get` into the staging directory.
   A file that is already staged is not downloaded again, so a resubmitted job
   continues where the last one stopped. Partial downloads use a `.partial` name.
4. Uploads the file with `gcloud storage cp`.
5. Compares the local and bucket CRC32C values and stops on a mismatch.
6. Removes the staged copy if `-r` was given, and lists the bucket folder.

The log is `${HOME}/hpss_to_gcs/logs/hpss_to_gcs.<jobid>.out`. The script creates
this directory before submission and never writes runtime logs into the repository.
The log lists the files to transfer, prints `VERIFIED <name> (1 of 2)` for each one
and ends with `ALL TRANSFERS DONE`. Check progress with `squeue -u ${USER}` and cancel with
`scancel <jobid>`.

The script does not run the restricted-data check described in
[gcs_transfer.md](gcs_transfer.md). Do that first if the data might contain
`rstprod` files.

## Troubleshooting

| Symptom | Cause and fix |
| ------- | ------------- |
| `qsub: ... validate hook failed with not enough values to unpack` | The PBS job has no `place` setting. Add `#PBS -l place=vscatter:shared` and use a valid `#PBS -A` account |
| `module load hpss` reports an unknown module | WCOSS2 does not need it. `hsi` and `htar` are already on `PATH` |
| `hsi put` copies nothing and warns that the path is a link to a directory | `hsi put` ignores directories. Use `htar -cvhPf` instead |
| `hpss_WriteList error -27` while `htar` is writing | The archive reached an HPSS size limit. The output log includes an explicit error and split guidance. Split it into smaller tar files below 3 TiB |
| `rsync` or `scp` from a PBS job fails with `Permission denied` and `Too many authentication failures` | A batch job cannot answer the YubiKey prompt. Use HPSS as in this guide, or request unattended transfer access from RDHPCS |
| The tar is not found on Ursa HPSS | HPSS paths are case sensitive. Use `anton.fernando`, not `Anton.Fernando` |
| `gcloud: command not found` inside a batch job | Batch jobs do not read `.bashrc`. Source `path.bash.inc` in the script |
| `Cannot access the bucket` in the job | Authenticate on the login node, and check that the compute node can read `${HOME}/.config/gcloud` and reach the internet |
| `Cannot access gs://<bucket>` after login | Run `gcloud auth list` on the compute node. If no account appears, `${HOME}/.config/gcloud` is not visible. Set `-j <gcp-project-id>` or run `gcloud config set project <gcp-project-id>` on the login node. The bucket must also exist and the active account must have read/write permission |
| Upload creates an object named after the folder | The destination lacked a trailing `/`, or the URL used `gs:` instead of `gs://` |
| `Cgroup mem limit exceeded` at the end of a WCOSS2 job | The job went over its memory request. Request more memory, for example `mem=8GB`. The archive had already finished |
