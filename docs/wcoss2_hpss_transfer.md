# Transferring Data from WCOSS2 to HPSS

This guide explains how to archive a directory from a WCOSS2 `lfs` path and
transfer it to an existing directory in HPSS. Run the archive job in the
`dev_transfer` queue; do not run `htar` on a WCOSS2 login node.

After creating the HPSS archive, continue with
[Transferring Data from WCOSS2 to Ursa and to Google Cloud Storage](ursa_hpss_to_gcs.md)
to download it on Ursa and optionally upload it to a Google Cloud Storage bucket.

## Transfer script

Save the following as `to_hpss.sh`:

```bash
#!/bin/bash
#PBS -N to_hpss
#PBS -j oe
#PBS -A GFS-DEV
#PBS -q dev_transfer
#PBS -l select=1:ncpus=1:mem=3GB
#PBS -l place=vscatter:shared
#PBS -l walltime=06:00:00

set -euo pipefail

DEFAULT_HPSS_DIR="/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer"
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

# PBS passes the LOCAL_DIR, LOCAL_DIR_SUBS, HPSS_DIR and ARCHIVE_NAME
# environment variables. LOCAL_DIR_SUBS is colon-separated for qsub -v.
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

Options:
  --local-dir DIR       Add an exact /lfs directory to the archive. Repeat for multiple directories.
  --local-dir-sub DIR   Add a subdirectory below LOCAL_DIR. Repeat; use only with one --local-dir.
  --archive-name NAME   Archive name in HPSS. A .tar suffix is added if omitted.
  --hpss-dir DIR        HPSS destination. Default: ${DEFAULT_HPSS_DIR}
  -h, --help            Show this help.

Examples:
  $0 --local-dir /lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026 --archive-name obs-2026
  $0 --local-dir /lfs/path/a --local-dir /lfs/path/b --archive-name case-data
  $0 --local-dir /lfs/path/a --local-dir-sub obs --local-dir-sub data --archive-name selected-data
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
    if [[ "${local_dir}" != /lfs/* ]]; then
        echo "ERROR: --local-dir must begin with /lfs/: ${local_dir}" >&2
        exit 1
    fi
    if [[ ! -d "${local_dir}" ]]; then
        echo "ERROR: local directory does not exist: ${local_dir}" >&2
        exit 1
    fi
done

if [[ ${#LOCAL_DIR_SUBS[@]} -gt 0 ]]; then
    if [[ ${#LOCAL_DIRS[@]} -ne 1 ]]; then
        echo "ERROR: --local-dir-sub can be used with only one --local-dir" >&2
        exit 1
    fi

    for subdir in "${LOCAL_DIR_SUBS[@]}"; do
        if [[ "${subdir}" == /* || "${subdir}" == *"/../"* || "${subdir}" == ".." ]]; then
            echo "ERROR: --local-dir-sub must be relative and stay below LOCAL_DIR: ${subdir}" >&2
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

## What the arguments mean

| Argument | Meaning | Example |
| --- | --- | --- |
| `--local-dir DIR` | Exact local directory to archive. Repeat this option to include more directories in the same tar. | `/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026` |
| `--local-dir-sub DIR` | Subdirectory below a single `--local-dir`. Repeat this option to select more subdirectories. | `obs` or `data/2026` |
| `--archive-name NAME` | Archive name under `HPSS_DIR`; `.tar` is added if needed. | `obs-2026` |
| `--hpss-dir DIR` | HPSS destination directory. Optional; it is created if needed. | `/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer` |

Each argument has an explicit name, so it is not necessary for arguments to be
given in a particular order.

The script creates the HPSS directory if it does not exist. The default is:

```text
/NCEPDEV/emc-global/1year/<user>/dogwood_xfer
```

## Submit the transfer

Replace the account if needed, then submit the job:

```bash
chmod u+x to_hpss.sh
cd "${HOME}"

qsub -v "LOCAL_DIR=/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026,ARCHIVE_NAME=obs-2026" \
  to_hpss.sh
```

If a custom HPSS directory is needed:

```bash
qsub -v "LOCAL_DIR=/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026,ARCHIVE_NAME=obs-2026,HPSS_DIR=/NCEPDEV/emc-global/1year/${USER}/custom" \
  to_hpss.sh
```

Archive several local directories in one tar:

```bash
qsub -v "LOCAL_DIRS=/lfs/path/a:/lfs/path/b,ARCHIVE_NAME=case-data" \
  to_hpss.sh
```

Archive selected subdirectories below one local directory:

```bash
qsub -v "LOCAL_DIR=/lfs/h2/emc/gfstemp/emc.global/IC/hpssrestart,LOCAL_DIR_SUBS=gdas.20261207:gdas.20261208:enkfgdas.20261207:enkfgdas.20261208,ARCHIVE_NAME=hpssrestart" \
  to_hpss.sh
```

WCOSS2 PBS does not support `qsub -F`. Use `-v` to pass values. Submit from
`${HOME}` or another directory writable by the user. The job output will then
be created in the submit directory. The selected `/lfs` directory is read only.

Use colon-separated values for `LOCAL_DIRS` and `LOCAL_DIR_SUBS`. The script
must split both variables.

Monitor the job:

```bash
qstat -u ${USER}
```

Check the job output:

```bash
ls -lt "${HOME}/hpss_transfer_outputs/"
cat "${HOME}/hpss_transfer_outputs/to_hpss.<job-id>.log"
```

A successful run contains `TRANSFER SUCCESSFUL`. It also creates an HPSS index
file named `${ARCHIVE_NAME}.idx`. A failed run contains `TRANSFER FAILED` and
the archive path. The `.tar` file is the archive used for the next transfer
step.

If `htar` reports `hpss_WriteList error -27`, the job log also includes:

```text
ERROR: HPSS write failed: hpss_WriteList error -27
ERROR: the archive reached an HPSS size limit; split it into smaller tar files below 3 TiB
```

Split the requested directory by date or cycle and create a separate archive for
each part. Do not retry with the same tar name while an incomplete archive may
remain in HPSS.

## Verify the archive

The script prints the archive listing at the end. It can also be checked from
another WCOSS2 login or batch session:

```bash
hsi "ls -l /NCEPDEV/emc-global/1year/${USER}/dogwood_xfer/obs-2026.tar"
```

For the example above, the archive is:

```text
/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026
  -> /NCEPDEV/emc-global/1year/<user>/dogwood_xfer/obs-2026.tar
```

The archive contains the relative directory `2026/`, not the parent directory
`.../obs/`.

## Next step

Continue with
[Transferring Data from WCOSS2 to Ursa and to a Google Cloud Storage Bucket](ursa_hpss_to_gcs.md).
For general GCS restrictions and verification requirements, see
[Transferring Data to and from Google Cloud Storage](gcs_transfer.md).
