#!/bin/bash
#
# hpss_to_gcs.sh: copy tar archives from HPSS to Ursa scratch, then upload them
# to a Google Cloud Storage (GCS) bucket. Both stages run in one Slurm job by
# default, or either stage can be run alone.
#
# Usage:
#   hpss_to_gcs.sh [-D | -U] [-H HPSS_TAR ... | -F HPSS_DIRECTORY] [options]
#
# Run it on an Ursa login node. By default it submits itself with sbatch, so the
# transfer runs on a compute/service node. See docs/ursa_hpss_to_gcs.md.
#
# Stage selection (if neither is given, both stages run for each file):
#   -D            Download only: HPSS -> Ursa staging directory
#   -U            Upload only: staging directory -> GCS bucket (with checksum check)
#                 Give -H/-F to pick files by name, or omit both to upload every
#                 *.tar file already in the staging directory
#
# Defaults:
#   -A ACCOUNT    Slurm account (default: fv3-cpu)
#   -p PARTITION  Slurm partition (default: u1-service)
#   -b BUCKET     Bucket URL (default: gs://wcoss-anton-space1)
#   -d PREFIX     Bucket prefix (default: dir_name_bucket)
#   -j PROJECT    GCP project ID (default: wcoss-eae-project-1)
#
# Files (required unless -U is used alone):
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
#   -r            Remove the staged copy after the upload is verified (not valid with -D)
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

require_cmd() {
    command -v "$1" > /dev/null 2>&1 || fail "$1 not found; $2"
}

# Print the crc32c hash of a local file or gs:// object (empty if unavailable)
get_crc32c() {
    gcloud storage hash "$1" 2> /dev/null | awk 'tolower($0) ~ /crc32c_hash/ {print $NF; exit}'
}

setup_gcloud() {
    if ! command -v gcloud > /dev/null 2>&1 && [[ -f "${SDK_DIR}/path.bash.inc" ]]; then
        # shellcheck disable=SC1091
        source "${SDK_DIR}/path.bash.inc"
    fi
    require_cmd gcloud "check -g (${SDK_DIR})"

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
}

# Fill the global array FILES with the entries to process.
# Download stage: full HPSS paths. Upload-only: base names of staged files.
resolve_files() {
    local hpss_dir hpss_list entry name duplicates
    local -a requested hpss_dirs

    mapfile -t requested < <(printf '%s' "${HPSS_TARS}" | awk 'NF')
    mapfile -t hpss_dirs < <(printf '%s' "${HPSS_DIRS}" | awk 'NF')

    # Loop over arrays, not "while read": hsi reads stdin and would consume the
    # rest of the list, so only the first entry would be transferred.
    for hpss_dir in "${hpss_dirs[@]}"; do
        require_cmd hsi "HPSS access is required to list ${hpss_dir}"
        echo "Listing HPSS tar files in ${hpss_dir}"
        hpss_list=$(hsi -q "ls -1 ${hpss_dir}" 2>&1 < /dev/null) ||
            fail "cannot list HPSS directory ${hpss_dir}"
        while read -r entry; do
            entry=$(basename "${entry}" | tr -d '\r')
            [[ "${entry}" == *.tar ]] && requested+=("${hpss_dir}/${entry}")
        done <<< "$(printf '%s\n' "${hpss_list}" | awk '{print $NF}' | sort -u)"
    done

    if ((${#requested[@]} == 0)) && [[ "${DO_DOWNLOAD}" == "NO" ]]; then
        # Upload only and no names given: use whatever is staged
        mapfile -t requested < <(find . -maxdepth 1 -type f -name '*.tar' -printf '%f\n' | sort)
    fi
    ((${#requested[@]} > 0)) || fail "no .tar files were found for the requested inputs"

    mapfile -t FILES < <(printf '%s\n' "${requested[@]}" | awk '!seen[$0]++')
    if [[ "${DO_DOWNLOAD}" == "NO" ]]; then
        FILES=("${FILES[@]##*/}")
    fi

    # Files are staged and uploaded by base name, so names must be unique
    duplicates=$(printf '%s\n' "${FILES[@]##*/}" | sort | uniq -d)
    [[ -z "${duplicates}" ]] ||
        fail "different files have the same name; transfer them separately with different -s and -d: ${duplicates//$'\n'/ }"

    echo "Files to process: ${#FILES[@]}"
    printf '  %s\n' "${FILES[@]}"
}

# Copy one tar from HPSS into the current (staging) directory
download_from_hpss() {
    local hpss_tar="$1" name="$2"

    if [[ -s "${name}" ]]; then
        echo "Staged copy exists, skipping HPSS download: ${name}"
    else
        echo "Downloading ${hpss_tar} from HPSS"
        if ! hsi -q "get ${name}.partial : ${hpss_tar}" < /dev/null; then
            rm -f "${name}.partial"
            fail "hsi get failed for ${hpss_tar}"
        fi
        mv "${name}.partial" "${name}" || fail "cannot rename ${name}.partial"
    fi
    ls -l "${name}"
    echo "DOWNLOAD COMPLETE: ${hpss_tar} -> ${STAGING}/${name}"
}

# Upload one staged tar and verify its checksum in the bucket
upload_to_gcs() {
    local name="$1" dest="$2"
    local local_crc remote_crc

    [[ -s "${name}" ]] || fail "${STAGING}/${name} not found; run the download stage (-D) first"
    ls -l "${name}"

    local_crc=$(get_crc32c "${name}")
    remote_crc=$(get_crc32c "${dest}/${name}")
    if [[ -n "${local_crc}" && "${local_crc}" == "${remote_crc}" ]]; then
        echo "Already in the bucket with a matching checksum, skipping upload: ${name}"
    else
        echo "Uploading ${name} to ${dest}/"
        gcloud storage cp "${name}" "${dest}/${name}" || fail "upload failed for ${name}"
        remote_crc=$(get_crc32c "${dest}/${name}")
    fi

    echo "local  crc32c: ${local_crc}"
    echo "remote crc32c: ${remote_crc}"
    if [[ -z "${local_crc}" || "${local_crc}" != "${remote_crc}" ]]; then
        fail "checksum comparison failed for ${name}"
    fi
    echo "TRANSFER COMPLETE: ${name} -> ${dest}/${name}"
}

run_transfer() {
    local dest="${BUCKET}"
    [[ -z "${PREFIX}" ]] || dest="${BUCKET}/${PREFIX}"

    mkdir -p "${STAGING}" || fail "cannot create ${STAGING}"
    cd "${STAGING}" || fail "cannot cd to ${STAGING}"

    # Check access before any long download
    if [[ "${DO_DOWNLOAD}" == "YES" ]]; then
        require_cmd hsi "HPSS access is required"
    fi
    if [[ "${DO_UPLOAD}" == "YES" ]]; then
        setup_gcloud
    fi

    local -a FILES=()
    resolve_files

    local entry name
    local count=0
    for entry in "${FILES[@]}"; do
        name="${entry##*/}"
        if [[ "${DO_DOWNLOAD}" == "YES" ]]; then
            download_from_hpss "${entry}" "${name}"
        fi
        if [[ "${DO_UPLOAD}" == "YES" ]]; then
            upload_to_gcs "${name}" "${dest}"
            if [[ "${REMOVE_STAGED}" == "YES" ]]; then
                rm -f "${name}"
                echo "Removed staged copy ${name}"
            fi
        fi
        count=$((count + 1))
        echo "DONE ${name} (${count} of ${#FILES[@]})"
    done

    if [[ "${DO_UPLOAD}" == "YES" ]]; then
        gcloud storage ls -l "${dest}/"
    fi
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
DO_DOWNLOAD="NO"
DO_UPLOAD="NO"
REMOVE_STAGED="NO"
RUN_LOCAL="NO"
DRY_RUN="NO"
HPSS_TARS=""
HPSS_DIRS=""

while getopts "A:p:q:t:H:F:b:d:s:g:j:DUrLnh" opt; do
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
        D) DO_DOWNLOAD="YES" ;;
        U) DO_UPLOAD="YES" ;;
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

# No stage flag means run everything
if [[ "${DO_DOWNLOAD}" == "NO" && "${DO_UPLOAD}" == "NO" ]]; then
    DO_DOWNLOAD="YES"
    DO_UPLOAD="YES"
fi

(($# == 0)) || fail "unexpected arguments: $*"
if [[ "${DO_DOWNLOAD}" == "YES" && -z "${HPSS_TARS}" && -z "${HPSS_DIRS}" ]]; then
    fail "at least one -H HPSS_TAR or -F HPSS_DIRECTORY is required to download"
fi
if [[ "${REMOVE_STAGED}" == "YES" && "${DO_UPLOAD}" == "NO" ]]; then
    fail "-r only applies when the upload stage runs; it cannot be used with -D alone"
fi
[[ "${BUCKET}" == gs://* ]] || fail "-b must be a gs:// bucket URL"
if [[ "${RUN_LOCAL}" == "NO" ]]; then
    [[ -n "${ACCOUNT}" ]] || fail "-A ACCOUNT cannot be empty"
    [[ -n "${PARTITION}" ]] || fail "-p PARTITION cannot be empty"
fi

export HPSS2GCS_IN_JOB="YES"
export HPSS_TARS HPSS_DIRS BUCKET PREFIX STAGING SDK_DIR GCP_PROJECT
export DO_DOWNLOAD DO_UPLOAD REMOVE_STAGED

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
    echo "Stages: download=${DO_DOWNLOAD} upload=${DO_UPLOAD}"
    echo "${sbatch_cmd[*]}"
    exit 0
fi

mkdir -p "${STAGING}" || fail "cannot create ${STAGING}"
jobid=$("${sbatch_cmd[@]}") || fail "sbatch failed"
echo "Submitted batch job ${jobid} (download=${DO_DOWNLOAD} upload=${DO_UPLOAD})"
echo "Log: ${LOG_DIR}/hpss_to_gcs.${jobid}.out"
