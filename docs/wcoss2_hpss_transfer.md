# Transferring Data from WCOSS2 to HPSS

This guide explains how to archive a directory from a WCOSS2 `lfs` path and
transfer it to HPSS. Run the archive job in the `dev_transfer` queue; do not run
`htar` on a WCOSS2 login node.

After creating the HPSS archive, continue with
[Transferring Data from WCOSS2 to Ursa and to Google Cloud Storage](ursa_hpss_to_gcs.md)
to download it on Ursa and optionally upload it to a Google Cloud Storage bucket.

## Transfer script

Use [`dev/ush/wcoss_to_hpss.sh`](../dev/ush/wcoss_to_hpss.sh). On a WCOSS2 login
node it submits a PBS job. Inside the job it creates the HPSS directory, writes
the archive, and writes a detailed log under
`${HOME}/hpss_transfer_outputs`.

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
            echo "ERROR: the archive reached an HPSS size limit; split it into smaller tar files below 500 GiB"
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
| `--local-dir DIR` | Exact local directory to archive. Repeat this option to include multiple directories. | `/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026` |
| `--local-dir-sub DIR` | Subdirectory below a single `--local-dir`. Repeat this option to select more subdirectories. | `obs` or `data/2026` |
| `--archive-name NAME` | Base archive name under `HPSS_DIR`; `.tar` is added if needed. | `obs-2026` |
| `--hpss-dir DIR` | HPSS destination directory. Optional; it is created if needed. | `/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer` |
| `--account ACCOUNT` | PBS account. Default `GFS-DEV`. | `GFS-DEV` |
| `--queue QUEUE` | PBS queue. Default `dev_transfer`. | `dev_transfer` |
| `--walltime TIME` | PBS walltime. Default and maximum `06:00:00`. | `04:00:00` |
| `--dry-run` | Print the `qsub` command and split plan without submitting it. | |
| `--local` | Run in the current shell instead of submitting a PBS job. | |

The script creates the HPSS directory if it does not exist. The default is:

```text
/NCEPDEV/emc-global/1year/<user>/dogwood_xfer
```

## Monitor and check the transfer

Monitor the job:

```bash
qstat -u "${USER}"
```

The script creates this log directory before submission:

```bash
mkdir -p "${HOME}/hpss_transfer_outputs"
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
ERROR: the archive reached an HPSS size limit; split it into smaller tar files below 500 GiB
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

For a directory below 500 GiB, the archive contains the relative directory name,
for example `2026/`. For split archives, transfer each `.tar` piece to Ursa and
use the piece names reported in the log.

## Next step

Continue with
[Transferring Data from WCOSS2 to Ursa and to a Google Cloud Storage Bucket](ursa_hpss_to_gcs.md).
