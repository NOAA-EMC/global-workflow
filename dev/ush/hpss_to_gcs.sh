#!/bin/bash
#
# hpss_to_gcs.sh: copy tar archives from HPSS to Ursa scratch, then upload them
# to a Google Cloud Storage (GCS) bucket, all inside one Slurm job.
#
# Usage:
#   hpss_to_gcs.sh [-H HPSS_TAR ... | -F HPSS_DIRECTORY] [options]
#
# Run it on an Ursa login node. By default it submits itself with sbatch, so the
# transfer runs on a compute/service node. See docs/ursa_hpss_to_gcs.md.
#
# Defaults:
#   -A ACCOUNT    Slurm account (default: fv3-cpu)
#   -p PARTITION  Slurm partition (default: u1-service)
#   -b BUCKET     Bucket URL (default: gs://wcoss-anton-space1)
#   -d PREFIX     Bucket prefix (default: dir_name_bucket)
#   -j PROJECT    GCP project ID (default: wcoss-eae-project-1)
#
# Required:
#   -H HPSS_TAR   Full HPSS path of a tar file; for several files, repeat -H or
#                 list them after one -H
#   -F HPSS_DIR   HPSS directory containing tar files; all *.tar entries are used.
#                 For several directories, repeat -F or list them after one -F
#
# Optional:
#   -s DIR        Staging directory on Ursa (default: /scratch3/NCEPDEV/global/${USER}/hpss_to_gcs)
#   -t TIME       Slurm walltime (default: 08:00:00)
#   -q QOS        Slurm QOS
#   -g DIR        Google Cloud SDK directory (default: ${HOME}/google-cloud-sdk)
#   -r            Remove the staged copy after the upload is verified
#   -L            Run in the current shell instead of submitting a job (use inside salloc)
#   -n            Print the sbatch command and exit
#   -h            Show this help
#
# Runtime logs are written under ${HOME}/hpss_to_gcs/logs.

set -u

usage() {
    sed -n '/^# hpss_to_gcs.sh/,/^$/p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//; s/^#$//'
}

fail() {
    echo "ERROR: $*" >&2
    exit 1
}

run_transfer() {
    if ! command -v gcloud > /dev/null 2>&1 && [[ -f "${SDK_DIR}/path.bash.inc" ]]; then
        # shellcheck disable=SC1091
        source "${SDK_DIR}/path.bash.inc"
    fi
    command -v gcloud > /dev/null 2>&1 || fail "gcloud not found; check -g (${SDK_DIR})"

    if [[ -n "${GCP_PROJECT}" ]]; then
        export CLOUDSDK_CORE_PROJECT="${GCP_PROJECT}"
    fi

    echo "GCP configuration:"
    gcloud auth list --filter=status:ACTIVE --format="value(account)" 2>&1 || true
    gcloud config get-value project 2>&1 || true

    echo "Checking ${BUCKET}"
    if ! gcloud storage ls "${BUCKET}" 2>&1; then
        cat >&2 << 'EOF'
ERROR: cannot access the GCS bucket.
Check all of these:
  1. Run gcloud auth login --no-launch-browser on the Ursa login node.
  2. The active account must have object/bucket read and write permission.
  3. Set -j <gcp-project-id> or run gcloud config set project <gcp-project-id>.
  4. Confirm the bucket exists and the bucket name is correct.
  5. Confirm the compute node can read ${HOME}/.config/gcloud and reach GCS.
EOF
        exit 1
    fi

    mkdir -p "${STAGING}" || fail "cannot create ${STAGING}"
    cd "${STAGING}" || fail "cannot cd to ${STAGING}"

    local dest="${BUCKET}"
    if [[ -n "${PREFIX}" ]]; then
        dest="${BUCKET}/${PREFIX}"
    fi

    # Loop over arrays, not "while read": hsi reads stdin and would consume the
    # rest of the list, so only the first entry would be transferred.
    local hpss_dir hpss_list entry
    local -a hpss_dirs hpss_tars
    mapfile -t hpss_dirs <<< "${HPSS_DIRS}"
    for hpss_dir in "${hpss_dirs[@]}"; do
        [[ -n "${hpss_dir}" ]] || continue
        command -v hsi > /dev/null 2>&1 || fail "hsi not found; HPSS access is required"
        echo "Listing HPSS tar files in ${hpss_dir}"
        hpss_list=$(hsi -q "ls -1 ${hpss_dir}" 2>&1) ||
            fail "cannot list HPSS directory ${hpss_dir}"
        while read -r entry; do
            [[ -n "${entry}" ]] || continue
            entry=$(basename "${entry}" | tr -d '\r')
            [[ "${entry}" == *.tar ]] || continue
            HPSS_TARS+="${hpss_dir}/${entry}"$'\n'
        done <<< "$(printf '%s\n' "${hpss_list}" | awk '{print $NF}' | sort -u)"
    done

    [[ -n "${HPSS_TARS}" ]] ||
        fail "no .tar files were found in the requested -H or -F inputs"

    # Files are staged and uploaded by base name, so names must be unique
    local duplicates
    mapfile -t hpss_tars < <(printf '%s' "${HPSS_TARS}" | awk 'NF && !seen[$0]++')
    duplicates=$(printf '%s\n' "${hpss_tars[@]##*/}" | sort | uniq -d)
    [[ -z "${duplicates}" ]] ||
        fail "different HPSS files have the same name; transfer them separately with different -s and -d: ${duplicates//$'\n'/ }"

    echo "Files to transfer: ${#hpss_tars[@]}"
    printf '  %s\n' "${hpss_tars[@]}"

    local hpss_tar name local_crc remote_crc
    local count=0
    for hpss_tar in "${hpss_tars[@]}"; do
        name=$(basename "${hpss_tar}")

        if [[ -s "${name}" ]]; then
            echo "Staged copy exists, skipping HPSS download: ${name}"
        else
            echo "Downloading ${hpss_tar} from HPSS"
            command -v hsi > /dev/null 2>&1 || fail "hsi not found; HPSS access is required"
            if ! hsi -q "get ${name}.partial : ${hpss_tar}"; then
                rm -f "${name}.partial"
                fail "hsi get failed for ${hpss_tar}"
            fi
            mv "${name}.partial" "${name}" || fail "cannot rename ${name}.partial"
        fi
        ls -l "${name}"

        echo "Uploading ${name} to ${dest}/"
        gcloud storage cp "${name}" "${dest}/${name}" ||
            fail "upload failed for ${name}"
        echo "TRANSFER COMPLETE: ${name} -> ${dest}/${name}"

        local_crc=$(gcloud storage hash "${name}" 2> /dev/null | grep -i 'crc32c_hash' | head -n 1 | awk '{print $NF}')
        remote_crc=$(gcloud storage hash "${dest}/${name}" 2> /dev/null | grep -i 'crc32c_hash' | head -n 1 | awk '{print $NF}')
        echo "local  crc32c: ${local_crc}"
        echo "remote crc32c: ${remote_crc}"
        if [[ -z "${local_crc}" || "${local_crc}" != "${remote_crc}" ]]; then
            fail "checksum comparison failed for ${name}"
        fi
        count=$((count + 1))
        echo "VERIFIED ${name} (${count} of ${#hpss_tars[@]})"

        if [[ "${REMOVE_STAGED}" == "YES" ]]; then
            rm -f "${name}"
            echo "Removed staged copy ${name}"
        fi
    done

    gcloud storage ls -l "${dest}/"
    echo "ALL TRANSFERS DONE"
}

# Inside the Slurm job: settings arrive through the environment
if [[ "${HPSS2GCS_IN_JOB:-NO}" == "YES" ]]; then
    run_transfer
    exit $?
fi

ACCOUNT="fv3-cpu"
PARTITION="u1-service"
QOS=""
WALLTIME="08:00:00"
BUCKET="gs://wcoss-anton-space1"
PREFIX="dir_name_bucket"
STAGING="/scratch3/NCEPDEV/global/${USER}/hpss_to_gcs"
LOG_DIR="${HOME}/hpss_to_gcs/logs"
SDK_DIR="${HOME}/google-cloud-sdk"
GCP_PROJECT="wcoss-eae-project-1"
REMOVE_STAGED="NO"
RUN_LOCAL="NO"
DRY_RUN="NO"
HPSS_TARS=""
HPSS_DIRS=""

while getopts "A:p:q:t:H:F:b:d:s:g:j:rLnh" opt; do
    case "${opt}" in
        A) ACCOUNT="${OPTARG}" ;;
        p) PARTITION="${OPTARG}" ;;
        q) QOS="${OPTARG}" ;;
        t) WALLTIME="${OPTARG}" ;;
        H | F)
            # Also accept several values after one option: -H a.tar b.tar
            values=("${OPTARG}")
            while ((OPTIND <= $#)) && [[ "${*:OPTIND:1}" != -* ]]; do
                values+=("${*:OPTIND:1}")
                OPTIND=$((OPTIND + 1))
            done
            for value in "${values[@]}"; do
                if [[ "${opt}" == "H" ]]; then
                    HPSS_TARS+="${value}"$'\n'
                else
                    HPSS_DIRS+="${value%/}"$'\n'
                fi
            done
            ;;
        b) BUCKET="${OPTARG%/}" ;;
        d)
            PREFIX="${OPTARG#/}"
            PREFIX="${PREFIX%/}"
            ;;
        s) STAGING="${OPTARG}" ;;
        g) SDK_DIR="${OPTARG}" ;;
        j) GCP_PROJECT="${OPTARG}" ;;
        r) REMOVE_STAGED="YES" ;;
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

(($# == 0)) || fail "unexpected arguments: $*"
[[ -n "${HPSS_TARS}" || -n "${HPSS_DIRS}" ]] ||
    fail "at least one -H HPSS_TAR or -F HPSS_DIRECTORY is required"
[[ "${BUCKET}" == gs://* ]] || fail "-b must be a gs:// bucket URL"
if [[ "${RUN_LOCAL}" == "NO" ]]; then
    [[ -n "${ACCOUNT}" ]] || fail "-A ACCOUNT cannot be empty"
    [[ -n "${PARTITION}" ]] || fail "-p PARTITION cannot be empty"
fi

export HPSS2GCS_IN_JOB="YES"
export HPSS_TARS HPSS_DIRS BUCKET PREFIX STAGING SDK_DIR GCP_PROJECT REMOVE_STAGED

if [[ "${RUN_LOCAL}" == "YES" ]]; then
    run_transfer
    exit $?
fi

mkdir -p "${LOG_DIR}" || fail "cannot create log directory ${LOG_DIR}"

sbatch_cmd=(sbatch --parsable
    --job-name=hpss_to_gcs
    --account="${ACCOUNT}"
    --partition="${PARTITION}"
    --nodes=1 --ntasks=1
    --time="${WALLTIME}"
    --output="${LOG_DIR}/hpss_to_gcs.%j.out"
    --export=ALL)
if [[ -n "${QOS}" ]]; then
    sbatch_cmd+=(--qos="${QOS}")
fi
sbatch_cmd+=("$(readlink -f "${BASH_SOURCE[0]}")")

if [[ "${DRY_RUN}" == "YES" ]]; then
    echo "${sbatch_cmd[*]}"
    exit 0
fi

mkdir -p "${STAGING}" || fail "cannot create ${STAGING}"
jobid=$("${sbatch_cmd[@]}") || fail "sbatch failed"
echo "Submitted batch job ${jobid}"
echo "Log: ${LOG_DIR}/hpss_to_gcs.${jobid}.out"
