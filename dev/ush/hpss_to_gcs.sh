#!/bin/bash
#
# hpss_to_gcs.sh: copy tar archives from HPSS to Ursa scratch, then upload them
# to a Google Cloud Storage (GCS) bucket. Both stages run in one Slurm job by
# default, or either stage can be run alone.
#
# Usage:
#   hpss_to_gcs.sh [-D | -U | -UD] [-H LOCAL_OR_HPSS_INPUT ...] [options]
#
# Run it on an Ursa login node. By default it submits itself with sbatch, so the
# transfer runs on a compute/service node. See docs/ursa_hpss_to_gcs.md.
#
# Stage selection (if neither is given, both stages run for each file):
#   -D            Download only: HPSS -> Ursa staging directory
#   -U            Upload only: staging directory -> GCS bucket (with checksum check)
#   -UD           Download and upload: HPSS -> Ursa staging -> GCS bucket
#                 If neither -D nor -U is given, download and upload also run
#                 Give -H to pick staged files by name, glob, directory or
#                 colon-separated list, or omit -H to upload every *.tar file
#                 already in the staging directory
#
# Defaults:
#   -A ACCOUNT    Slurm account (default: fv3-cpu)
#   -p PARTITION  Slurm partition (default: u1-service)
#   -b BUCKET     Bucket name or URL (default: wcoss-anton-space1)
#   -d PREFIX     Bucket prefix (default: dir_name_bucket)
#   -j PROJECT    GCP project ID (default: wcoss-eae-project-1)
#
# Files (required unless -U is used alone):
#   -H INPUT      Local staged file, directory, glob or colon-separated list.
#                 With -D, -H is a base name/glob and -R supplies the HPSS location.
#                 Repeat -H or use tar1.tar:tar2.tar:*.tar.
#   -R HPSS_LOCATION
#                 Full HPSS archive path or HPSS directory; archive names need not
#                 have a .tar suffix. Repeat or colon-separate.
#                 Used by -D and by combined download/upload mode.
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

monitor_upload_progress() {
    local name="$1"
    local pid="$2"
    local source="${PWD}/${name}"
    local size pos fd target percent mib
    local start_epoch now_epoch elapsed seconds remaining reported=0

    format_duration() {
        local total_seconds="$1"
        local hours minutes
        hours=$((total_seconds / 3600))
        minutes=$(((total_seconds % 3600) / 60))
        seconds=$((total_seconds % 60))
        if ((hours > 0)); then
            printf '%02d:%02d:%02d' "${hours}" "${minutes}" "${seconds}"
        else
            printf '%02d:%02d' "${minutes}" "${seconds}"
        fi
    }

    size=$(stat -c '%s' "${source}" 2> /dev/null || printf '0')
    [[ "${size}" =~ ^[0-9]+$ ]] || size=0
    start_epoch=$(date +%s)

    while kill -0 "${pid}" 2> /dev/null; do
        sleep 5
        pos=0
        if [[ -d "/proc/${pid}/fd" ]]; then
            for fd in "/proc/${pid}"/fd/*; do
                [[ -e "${fd}" ]] || continue
                target=$(readlink "${fd}" 2> /dev/null || true)
                [[ "${target}" == "${source}" || "${target}" == *"/${name}" ]] || continue
                fdinfo="/proc/${pid}/fdinfo/${fd##*/}"
                if [[ -r "${fdinfo}" ]]; then
                    pos=$(awk '$1 == "pos:" {print $2; exit}' "${fdinfo}")
                    [[ "${pos}" =~ ^[0-9]+$ ]] || pos=0
                    break
                fi
            done
        fi
        if ((size > 0)); then
            ((pos > size)) && pos=${size}
            percent=$((pos * 100 / size))
        else
            percent=0
        fi
        if ((percent >= 5)); then
            percent=$((percent / 5 * 5))
        fi
        if ((percent > reported)); then
            now_epoch=$(date +%s)
            elapsed=$((now_epoch - start_epoch))
            remaining=0
            if ((percent > 0 && pos > 0)); then
                remaining=$(((size - pos) * elapsed / pos))
            fi
            elapsed_text=$(format_duration "${elapsed}")
            remaining_text=$(format_duration "${remaining}")
            mib=$(awk -v pos="${pos}" -v mib="$((1024 * 1024))" 'BEGIN {printf "%.1f", pos / mib}')
            total_mib=$(awk -v size="${size}" -v mib="$((1024 * 1024))" 'BEGIN {printf "%.1f", size / mib}')
            echo "$(date -u '+%Y-%m-%d %H:%M:%S UTC') ${name}: ${percent}% done (${mib}/${total_mib} MiB); elapsed=${elapsed_text}; remaining=${remaining_text}"
            reported=${percent}
        fi
    done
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
    local hpss_dir hpss_list entry name duplicates input match
    local -a requested=() hpss_dirs=() hpss_locations=() local_inputs=() matches=()

    mapfile -t hpss_locations < <(printf '%s' "${HPSS_LOCATIONS}" | awk 'NF')
    mapfile -t local_inputs < <(printf '%s' "${LOCAL_INPUTS}" | awk 'NF')
    mapfile -t hpss_dirs < <(printf '%s' "${HPSS_DIRS}" | awk 'NF')

    for hpss_location in "${hpss_locations[@]}"; do
        require_cmd hsi "HPSS access is required to check ${hpss_location}"
        if hsi -q "ls -l ${hpss_location}" 2>&1 < /dev/null; then
            requested+=("${hpss_location}")
        elif hsi -q "ls -1 ${hpss_location}" 2>&1 < /dev/null; then
            hpss_dirs+=("${hpss_location%/}")
        else
            fail "HPSS location not found: ${hpss_location}"
        fi
    done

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

    if [[ "${DO_DOWNLOAD}" == "YES" ]]; then
        if ((${#local_inputs[@]} > 0)); then
            local -a selected=()
            for input in "${local_inputs[@]}"; do
                # Preserve backward compatibility: a full HPSS path is already a file request.
                if [[ "${input}" == /* && "${input}" == *.tar ]]; then
                    selected+=("${input}")
                    continue
                fi
                for match in "${requested[@]}"; do
                    name="${match##*/}"
                    # The right-hand side is intentionally a caller-provided glob.
                    # shellcheck disable=SC2053
                    if [[ "${name}" == ${input} ]]; then
                        selected+=("${match}")
                    fi
                done
            done
            requested=("${selected[@]}")
        fi
        ((${#requested[@]} > 0)) || fail "no HPSS .tar files were found for the requested inputs"
    else
        if ((${#local_inputs[@]} == 0)); then
            mapfile -t requested < <(find . -maxdepth 1 -type f -name '*.tar' -printf '%f\n' | sort)
        else
            requested=()
            for input in "${local_inputs[@]}"; do
                matches=()
                if [[ -d "${input}" ]]; then
                    mapfile -t matches < <(find "${input%/}" -maxdepth 1 -type f -name '*.tar' -printf '%p\n' | sort)
                elif [[ "${input}" == *'*'* || "${input}" == *'?'* || "${input}" == *'['* ]]; then
                    if [[ "${input}" == /* ]]; then
                        mapfile -t matches < <(compgen -G "${input}" | sort)
                    else
                        mapfile -t matches < <(compgen -G "${PWD}/${input}" | sort)
                    fi
                elif [[ -f "${input}" ]]; then
                    matches+=("${input}")
                elif [[ -f "${PWD}/${input}" ]]; then
                    matches+=("${PWD}/${input}")
                else
                    fail "staged upload input not found: ${input}"
                fi
                requested+=("${matches[@]}")
            done
        fi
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
    local upload_pid monitor_pid upload_status size
    local local_crc remote_crc start_epoch end_epoch elapsed elapsed_text

    [[ -s "${name}" ]] || fail "${STAGING}/${name} not found; run the download stage (-D) first"
    ls -l "${name}"

    remote_crc=$(get_crc32c "${dest}/${name}")
    if [[ -n "${remote_crc}" ]]; then
        local_crc=$(get_crc32c "${name}")
        if [[ "${local_crc}" == "${remote_crc}" ]]; then
            echo "Already in the bucket with a matching checksum, skipping upload: ${name}"
            echo "local  crc32c: ${local_crc}"
            echo "remote crc32c: ${remote_crc}"
            return 0
        fi
    fi

    echo "Uploading ${name} to ${dest}/"
    start_epoch=$(date +%s)
    gcloud storage cp "${name}" "${dest}/${name}" &
    upload_pid=$!
    monitor_upload_progress "${name}" "${upload_pid}" &
    monitor_pid=$!
    wait "${upload_pid}"
    upload_status=$?
    kill "${monitor_pid}" 2> /dev/null || true
    wait "${monitor_pid}" 2> /dev/null || true
    ((upload_status == 0)) || fail "upload failed for ${name}"
    end_epoch=$(date +%s)
    elapsed=$((end_epoch - start_epoch))
    elapsed_text=$(printf '%02d:%02d:%02d' "$((elapsed / 3600))" "$(((elapsed % 3600) / 60))" "$((elapsed % 60))")
    size=$(stat -c '%s' "${name}" 2> /dev/null || printf '0')
    echo "$(date -u '+%Y-%m-%d %H:%M:%S UTC') ${name}: 100% done (${size} bytes); elapsed=${elapsed_text}"

    echo "Calculating local and remote CRC32C checksums..."
    local_crc=$(get_crc32c "${name}")
    remote_crc=$(get_crc32c "${dest}/${name}")
    if [[ -n "${local_crc}" && "${local_crc}" == "${remote_crc}" ]]; then
        echo "CRC32C verification passed"
    else
        fail "checksum comparison failed for ${name}"
    fi

    echo "local  crc32c: ${local_crc}"
    echo "remote crc32c: ${remote_crc}"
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
HPSS_DIRS=""
HPSS_LOCATIONS=""
LOCAL_INPUTS=""

while getopts "A:p:q:t:H:R:F:b:d:s:g:j:DUrLnh" opt; do
    case "${opt}" in
        A) ACCOUNT="${OPTARG}" ;;
        p) PARTITION="${OPTARG}" ;;
        q) QOS="${OPTARG}" ;;
        t) WALLTIME="${OPTARG}" ;;
        H | R | F)
            # Accept colon-separated values or several values after one option.
            values=("${OPTARG}")
            while ((OPTIND <= $#)) && [[ "${*:OPTIND:1}" != -* ]]; do
                values+=("${*:OPTIND:1}")
                OPTIND=$((OPTIND + 1))
            done
            for value in "${values[@]}"; do
                IFS=':' read -r -a colon_values <<< "${value}"
                for colon_value in "${colon_values[@]}"; do
                    [[ -n "${colon_value}" ]] || continue
                    if [[ "${opt}" == "H" ]]; then
                        LOCAL_INPUTS+="${colon_value}"$'\n'
                    elif [[ "${opt}" == "R" ]]; then
                        HPSS_LOCATIONS+="${colon_value%/}"$'\n'
                    else
                        HPSS_DIRS+="${colon_value%/}"$'\n'
                    fi
                done
            done
            ;;
        b)
            BUCKET="${OPTARG%/}"
            BUCKET="${BUCKET#gs://}"
            BUCKET="gs://${BUCKET}"
            ;;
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

# Combined stage aliases: neither stage flag or -UD means run everything.
if [[ "${DO_DOWNLOAD}" == "NO" && "${DO_UPLOAD}" == "NO" ]]; then
    DO_DOWNLOAD="YES"
    DO_UPLOAD="YES"
fi

(($# == 0)) || fail "unexpected arguments: $*"
if [[ "${DO_DOWNLOAD}" == "YES" &&
    -z "${HPSS_LOCATIONS}" &&
    -z "${HPSS_DIRS}" &&
    -z "${LOCAL_INPUTS}" ]]; then
    fail "at least one -H archive name, -R HPSS_LOCATION or -F HPSS_DIRECTORY is required to download"
fi
if [[ "${REMOVE_STAGED}" == "YES" && "${DO_UPLOAD}" == "NO" ]]; then
    fail "-r only applies when the upload stage runs; it cannot be used with -D alone"
fi
if [[ "${RUN_LOCAL}" == "NO" ]]; then
    [[ -n "${ACCOUNT}" ]] || fail "-A ACCOUNT cannot be empty"
    [[ -n "${PARTITION}" ]] || fail "-p PARTITION cannot be empty"
fi

export HPSS2GCS_IN_JOB="YES"
export HPSS_LOCATIONS HPSS_DIRS LOCAL_INPUTS BUCKET PREFIX STAGING SDK_DIR GCP_PROJECT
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
    echo "Log: ${LOG_DIR}/hpss_to_gcs.<jobid>.out"
    exit 0
fi

mkdir -p "${STAGING}" || fail "cannot create ${STAGING}"
jobid=$("${sbatch_cmd[@]}") || fail "sbatch failed"
echo "Submitted batch job ${jobid}"
echo "Log: ${LOG_DIR}/hpss_to_gcs.${jobid}.out"
