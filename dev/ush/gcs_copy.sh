#!/bin/bash
#
# Copy a file or directory between Google Cloud Storage and a local path.
# On Nimbus, submit the copy as a one-node compute-c1b Slurm job.
#
# Usage:
#   gcs_copy.sh [options] SOURCE DESTINATION
#

set -euo pipefail

usage() {
    sed -n '/^# Copy/,/^$/p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
    cat << 'EOF'

Options:
  -A ACCOUNT    Slurm account (default: eae-users)
  -p PARTITION  Slurm partition (default: compute-c1b)
  -t TIME       Slurm walltime (default: 08:00:00)
  -g DIR        Google Cloud SDK directory (default: ${HOME}/google-cloud-sdk)
  -j PROJECT    GCP project ID
  -L            Run in the current shell instead of submitting a job
  -n            Print the sbatch command and exit
  -h            Show this help
EOF
}

fail() {
    echo "ERROR: $*" >&2
    exit 1
}

normalize_gcs_url() {
    local url="$1"
    if [[ "${url}" == https://storage.googleapis.com/* ]]; then
        url="gs://${url#https://storage.googleapis.com/}"
    elif [[ "${url}" == https://storage.cloud.google.com/* ]]; then
        url="gs://${url#https://storage.cloud.google.com/}"
    fi
    printf '%s' "${url}"
}

run_copy() {
    if ! command -v gcloud >/dev/null 2>&1 && [[ -f "${SDK_DIR}/path.bash.inc" ]]; then
        # shellcheck disable=SC1091
        source "${SDK_DIR}/path.bash.inc"
    fi
    command -v gcloud >/dev/null 2>&1 || fail "gcloud not found; check -g (${SDK_DIR})"

    if [[ -n "${GCP_PROJECT}" ]]; then
        export CLOUDSDK_CORE_PROJECT="${GCP_PROJECT}"
    fi

    local source destination
    source=$(normalize_gcs_url "${SOURCE}")
    destination=$(normalize_gcs_url "${DESTINATION}")

    echo "gcloud authentication:"
    gcloud auth list --filter=status:ACTIVE --format="value(account)" 2>&1 || true
    gcloud config get-value project 2>&1 || true

    if [[ "${destination}" != gs://* ]]; then
        mkdir -p "$(dirname "${destination}")" ||
            fail "cannot create destination directory $(dirname "${destination}")"
    fi

    echo "Copying:"
    echo "  source:      ${source}"
    echo "  destination: ${destination}"
    gcloud storage cp "${source}" "${destination}"
    echo "COPY COMPLETE"

    if [[ -f "${source}" && "${source}" != gs://* && "${destination}" == gs://* ]]; then
        local local_crc remote_crc
        local remote_name="${destination}"
        if [[ "${destination}" == */ ]]; then
            remote_name="${destination%/}/$(basename "${source}")"
        fi
        local_crc=$(gcloud storage hash "${source}" 2>/dev/null | grep -i 'crc32c_hash' | head -n 1 | awk '{print $NF}')
        remote_crc=$(gcloud storage hash "${remote_name}" 2>/dev/null | grep -i 'crc32c_hash' | head -n 1 | awk '{print $NF}')
        [[ -n "${local_crc}" && "${local_crc}" == "${remote_crc}" ]] ||
            fail "checksum comparison failed"
    elif [[ "${source}" == gs://* && "${destination}" != gs://* && "${source}" != */ ]]; then
        local remote_crc local_crc
        local_name="${destination}"
        if [[ -d "${destination}" || "${destination}" == */ ]]; then
            mkdir -p "${destination}"
            local_name="${destination%/}/$(basename "${source}")"
        fi
        remote_crc=$(gcloud storage hash "${source}" 2>/dev/null | grep -i 'crc32c_hash' | head -n 1 | awk '{print $NF}')
        local_crc=$(gcloud storage hash "${local_name}" 2>/dev/null | grep -i 'crc32c_hash' | head -n 1 | awk '{print $NF}')
        echo "local  crc32c: ${local_crc}"
        echo "remote crc32c: ${remote_crc}"
        [[ -n "${local_crc}" && "${local_crc}" == "${remote_crc}" ]] ||
            fail "checksum comparison failed"
    fi
}

if [[ "${GCS_COPY_IN_JOB:-NO}" == "YES" ]]; then
    run_copy
    exit $?
fi

ACCOUNT="eae-users"
PARTITION="compute-c1b"
WALLTIME="08:00:00"
SDK_DIR="${HOME}/google-cloud-sdk"
GCP_PROJECT=""
RUN_LOCAL="NO"
DRY_RUN="NO"

while getopts "A:p:t:g:j:Lnh" opt; do
    case "${opt}" in
        A) ACCOUNT="${OPTARG}" ;;
        p) PARTITION="${OPTARG}" ;;
        t) WALLTIME="${OPTARG}" ;;
        g) SDK_DIR="${OPTARG}" ;;
        j) GCP_PROJECT="${OPTARG}" ;;
        L) RUN_LOCAL="YES" ;;
        n) DRY_RUN="YES" ;;
        h)
            usage
            exit 0
            ;;
        *)
            usage >&2
            exit 1
            ;;
    esac
done
shift $((OPTIND - 1))

[[ $# -eq 2 ]] || {
    usage >&2
    exit 1
}
SOURCE="$1"
DESTINATION="$2"

[[ -n "${SOURCE}" && -n "${DESTINATION}" ]] ||
    fail "source and destination cannot be empty"
[[ "${DESTINATION}" == gs://* || "${DESTINATION}" == /* ]] ||
    fail "a local destination must be an absolute path"
[[ "${SOURCE}" == gs://* || "${SOURCE}" == https://storage.googleapis.com/* ||
   "${SOURCE}" == https://storage.cloud.google.com/* || "${SOURCE}" == /* ]] ||
    fail "a local source must be an absolute path"

export GCS_COPY_IN_JOB="YES"
export SOURCE DESTINATION SDK_DIR GCP_PROJECT

if [[ "${RUN_LOCAL}" == "YES" ]]; then
    run_copy
    exit $?
fi

sbatch_cmd=(sbatch
    --parsable
    --job-name=gcs_copy
    --account="${ACCOUNT}"
    --partition="${PARTITION}"
    --nodes=1
    --ntasks=1
    --time="${WALLTIME}"
    --output="${HOME}/gcs_copy.%j.out"
    --export=ALL)
sbatch_cmd+=("$(readlink -f "${BASH_SOURCE[0]}")")

if [[ "${DRY_RUN}" == "YES" ]]; then
    echo "${sbatch_cmd[*]}"
    exit 0
fi

jobid=$("${sbatch_cmd[@]}") || fail "sbatch failed"
echo "Submitted batch job ${jobid}"
