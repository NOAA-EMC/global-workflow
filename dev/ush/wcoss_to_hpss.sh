#!/bin/bash
#PBS -N to_hpss
#PBS -j oe
#PBS -A GFS-DEV
#PBS -q dev_transfer
#PBS -l select=1:ncpus=1:mem=3GB
#PBS -l place=vscatter:shared
#PBS -l walltime=06:00:00
#
# wcoss_to_hpss.sh: archive local /lfs directories and copy them to HPSS.
#
# On a WCOSS2 login node, this script submits a dev_transfer PBS job (6 hour
# walltime by default). It can also be submitted directly with qsub -v, using
# LOCAL_DIR, LOCAL_DIRS (colon separated), LOCAL_DIR_SUBS (colon separated),
# ARCHIVE_NAME and HPSS_DIR. To change the walltime with qsub, use
# "qsub -l walltime=HH:MM:SS"; a "walltime=..." value inside -v is ignored.
#
# Inside the job it creates one tar for each planned archive piece. Directories
# larger than 500 GiB are split at top-level subdirectories until every archive
# piece is below the limit, unless an individual file or directory cannot be
# subdivided.
#
# Usage:
#   wcoss_to_hpss.sh --local-dir DIR [--local-dir DIR ...]
#                    --archive-name NAME [--hpss-dir DIR]
#                    [--local-dir-sub DIR ...]
#                    [--account GFS-DEV] [--queue dev_transfer]
#                    [--walltime 06:00:00] [--dry-run] [--local]

set -euo pipefail

# Values passed with qsub -v; read before LOCAL_DIRS is declared as an array
QSUB_LOCAL_DIR="${LOCAL_DIR:-}"
QSUB_LOCAL_DIRS="${LOCAL_DIRS:-}"
QSUB_LOCAL_DIR_SUBS="${LOCAL_DIR_SUBS:-}"

DEFAULT_USER="${USER:-$(id -un 2> /dev/null || echo unknown)}"
DEFAULT_HPSS_DIR="/NCEPDEV/emc-global/1year/${DEFAULT_USER}/wcoss2_transfers"
MAX_ARCHIVE_BYTES=$((500 * 1024 * 1024 * 1024))
LOG_DIR="${HOME}/hpss_transfer_outputs"

ACCOUNT="GFS-DEV"
QUEUE="dev_transfer"
WALLTIME="06:00:00"
HPSS_DIR="${HPSS_DIR:-${DEFAULT_HPSS_DIR}}"
ARCHIVE_NAME="${ARCHIVE_NAME:-}"
RUN_LOCAL="NO"
DRY_RUN="NO"
declare -a LOCAL_DIRS=()
declare -a LOCAL_DIR_SUBS=()

usage() {
    cat << EOF
Usage: ${0} --local-dir DIR [--local-dir DIR ...] --archive-name NAME
       [--hpss-dir DIR] [--local-dir-sub DIR ...]
       [--account GFS-DEV] [--queue dev_transfer]
       [--walltime 06:00:00] [--dry-run] [--local]

Options:
  --local-dir DIR       Add an exact /lfs directory to the archive.
                        Repeat to include multiple directories.
  --local-dir-sub DIR   Add a subdirectory below one --local-dir.
                        Repeat to select multiple subdirectories.
  --archive-name NAME   Base archive name in HPSS. A .tar suffix is added if omitted.
  --hpss-dir DIR        HPSS destination. Default: ${DEFAULT_HPSS_DIR}
  --account ACCOUNT     PBS account. Default: GFS-DEV
  --queue QUEUE         PBS queue. Default: dev_transfer
  --walltime TIME       PBS walltime. Default: 06:00:00
  --dry-run             Print the qsub command and split plan, but submit nothing.
  --local               Run in the current shell instead of submitting a job.
  -h, --help            Show this help.
EOF
}

fail() {
    echo "ERROR: $*" >&2
    exit 1
}

while (($# > 0)); do
    case "$1" in
        --local-dir)
            (($# >= 2)) || fail "--local-dir requires a directory"
            LOCAL_DIRS+=("$2")
            shift 2
            ;;
        --local-dir-sub)
            (($# >= 2)) || fail "--local-dir-sub requires a directory"
            LOCAL_DIR_SUBS+=("$2")
            shift 2
            ;;
        --archive-name)
            (($# >= 2)) || fail "--archive-name requires a name"
            ARCHIVE_NAME="$2"
            shift 2
            ;;
        --hpss-dir)
            (($# >= 2)) || fail "--hpss-dir requires a path"
            HPSS_DIR="$2"
            shift 2
            ;;
        --account)
            (($# >= 2)) || fail "--account requires a value"
            ACCOUNT="$2"
            shift 2
            ;;
        --queue)
            (($# >= 2)) || fail "--queue requires a value"
            QUEUE="$2"
            shift 2
            ;;
        --walltime)
            (($# >= 2)) || fail "--walltime requires a value"
            WALLTIME="$2"
            shift 2
            ;;
        --dry-run)
            DRY_RUN="YES"
            shift
            ;;
        --local)
            RUN_LOCAL="YES"
            shift
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        *)
            fail "unknown argument: $1"
            ;;
    esac
done

if [[ -n "${LOCAL_DIRS_ENV:-}" || -n "${QSUB_LOCAL_DIRS}" ]]; then
    IFS=':' read -r -a env_dirs <<< "${LOCAL_DIRS_ENV:-${QSUB_LOCAL_DIRS}}"
    LOCAL_DIRS=("${env_dirs[@]}")
elif [[ -n "${QSUB_LOCAL_DIR}" ]]; then
    LOCAL_DIRS=("${QSUB_LOCAL_DIR}")
fi
if [[ -n "${LOCAL_DIR_SUBS_ENV:-}" || -n "${QSUB_LOCAL_DIR_SUBS}" ]]; then
    IFS=':' read -r -a env_subdirs <<< "${LOCAL_DIR_SUBS_ENV:-${QSUB_LOCAL_DIR_SUBS}}"
    LOCAL_DIR_SUBS=("${env_subdirs[@]}")
fi
if [[ -n "${ARCHIVE_NAME_ENV:-}" ]]; then
    ARCHIVE_NAME="${ARCHIVE_NAME_ENV}"
fi
if [[ -n "${HPSS_DIR_ENV:-}" ]]; then
    HPSS_DIR="${HPSS_DIR_ENV}"
fi

((${#LOCAL_DIRS[@]} > 0)) || fail "at least one --local-dir is required"
[[ -n "${ARCHIVE_NAME}" ]] || fail "--archive-name is required"
[[ "${ARCHIVE_NAME}" != */* ]] || fail "archive name must not contain a path"
if [[ "${ARCHIVE_NAME}" != *.tar ]]; then
    ARCHIVE_NAME="${ARCHIVE_NAME}.tar"
fi

for local_dir in "${LOCAL_DIRS[@]}"; do
    local_dir="${local_dir%/}"
    [[ "${local_dir}" == /lfs/* ]] ||
        fail "local path must begin with /lfs/: ${local_dir}"
    [[ -d "${local_dir}" ]] ||
        fail "local directory does not exist: ${local_dir}"
done

if ((${#LOCAL_DIR_SUBS[@]} > 0)); then
    ((${#LOCAL_DIRS[@]} == 1)) ||
        fail "--local-dir-sub requires exactly one --local-dir"
    for subdir in "${LOCAL_DIR_SUBS[@]}"; do
        if [[ "${subdir}" == /* ||
            "${subdir}" == ".." ||
            "${subdir}" == ../* ||
            "${subdir}" == */../* ||
            "${subdir}" == */.. ]]; then
            fail "invalid subdirectory: ${subdir}"
        fi
        [[ -d "${LOCAL_DIRS[0]%/}/${subdir}" ]] ||
            fail "subdirectory does not exist: ${LOCAL_DIRS[0]%/}/${subdir}"
    done
fi

declare -a PLAN_PATHS=()
declare -a PLAN_SIZES=()
declare -a PIECES=()
declare -a PIECE_SIZES=()

size_bytes() {
    # -L because htar -h archives the targets of symbolic links
    du -sL -B1 "$1" 2> /dev/null | awk '{print $1}'
}

human_size() {
    numfmt --to=iec-i --suffix=B "$1" 2> /dev/null || echo "${1} bytes"
}

split_directory() {
    local root="$1"
    local root_label="$2"
    local root_size
    local entry entry_size entry_label
    local -a entries=()
    local current_paths=""
    local current_size=0

    root_size=$(size_bytes "${root}") || root_size=0
    if ((root_size <= MAX_ARCHIVE_BYTES)); then
        PIECES+=("${root_label}")
        PIECE_SIZES+=("${root_size}")
        return
    fi

    mapfile -d '' entries < <(find "${root}" -mindepth 1 -maxdepth 1 -print0 | sort -z)
    ((${#entries[@]} > 0)) || fail "cannot split empty directory: ${root}"

    echo "Splitting ${root_label:-${root}}: $(human_size "${root_size}")"
    for entry in "${entries[@]}"; do
        entry_size=$(size_bytes "${entry}") || entry_size=0
        if [[ "${entry}" == "${root}"/* ]]; then
            entry_label="${entry#"${root}"/}"
        else
            entry_label="${entry}"
        fi
        if [[ -n "${root_label}" ]]; then
            full_entry_label="${root_label}/${entry_label}"
        else
            full_entry_label="${entry_label}"
        fi

        if [[ -d "${entry}" ]] && ((entry_size > MAX_ARCHIVE_BYTES)); then
            if [[ -n "${current_paths}" ]]; then
                PIECES+=("${current_paths}")
                PIECE_SIZES+=("${current_size}")
                current_paths=""
                current_size=0
            fi
            split_directory "${entry}" "${full_entry_label}"
        elif ((entry_size > MAX_ARCHIVE_BYTES)); then
            if [[ -n "${current_paths}" ]]; then
                PIECES+=("${current_paths}")
                PIECE_SIZES+=("${current_size}")
                current_paths=""
                current_size=0
            fi
            echo "WARNING: cannot split item above 500 GiB: ${full_entry_label} ($(human_size "${entry_size}"))"
            PIECES+=("${full_entry_label}")
            PIECE_SIZES+=("${entry_size}")
        elif ((current_size + entry_size > MAX_ARCHIVE_BYTES)); then
            PIECES+=("${current_paths}")
            PIECE_SIZES+=("${current_size}")
            current_paths="${full_entry_label}"
            current_size="${entry_size}"
        else
            if [[ -n "${current_paths}" ]]; then
                current_paths+=":${full_entry_label}"
            else
                current_paths="${full_entry_label}"
            fi
            current_size=$((current_size + entry_size))
        fi
    done
    if [[ -n "${current_paths}" ]]; then
        PIECES+=("${current_paths}")
        PIECE_SIZES+=("${current_size}")
    fi
}

build_plan() {
    local local_dir base entry subdir total=0
    PIECES=()
    PIECE_SIZES=()

    if ((${#LOCAL_DIR_SUBS[@]} > 0)); then
        local_dir="${LOCAL_DIRS[0]%/}"
        PLAN_PATHS=()
        PLAN_SIZES=()
        for subdir in "${LOCAL_DIR_SUBS[@]}"; do
            PLAN_PATHS+=("${subdir}")
            PLAN_SIZES+=("$(size_bytes "${local_dir}/${subdir}")")
        done
        total=0
        for entry in "${PLAN_SIZES[@]}"; do
            total=$((total + entry))
        done
        if ((total <= MAX_ARCHIVE_BYTES)); then
            PIECES+=("$(
                IFS=:
                echo "${PLAN_PATHS[*]}"
            )")
            PIECE_SIZES+=("${total}")
        else
            # Selected subdirectories are independent top-level pieces.
            for subdir in "${LOCAL_DIR_SUBS[@]}"; do
                split_directory "${local_dir}/${subdir}" "${subdir}"
            done
        fi
    elif ((${#LOCAL_DIRS[@]} == 1)); then
        local_dir="${LOCAL_DIRS[0]%/}"
        base="$(basename "${local_dir}")"
        if (($(size_bytes "${local_dir}") <= MAX_ARCHIVE_BYTES)); then
            PIECES+=("${base}")
            PIECE_SIZES+=("$(size_bytes "${local_dir}")")
        else
            split_directory "${local_dir}" ""
        fi
    else
        current_paths=""
        current_size=0
        for local_dir in "${LOCAL_DIRS[@]}"; do
            local_dir="${local_dir%/}"
            entry_size=$(size_bytes "${local_dir}") || entry_size=0
            if [[ "${entry_size}" -gt "${MAX_ARCHIVE_BYTES}" ]]; then
                split_directory "${local_dir}" "${local_dir}"
            elif ((current_size + entry_size > MAX_ARCHIVE_BYTES)); then
                PIECES+=("${current_paths}")
                PIECE_SIZES+=("${current_size}")
                current_paths="${local_dir}"
                current_size="${entry_size}"
            else
                if [[ -n "${current_paths}" ]]; then
                    current_paths+=":${local_dir}"
                else
                    current_paths="${local_dir}"
                fi
                current_size=$((current_size + entry_size))
            fi
        done
        if [[ -n "${current_paths}" ]]; then
            PIECES+=("${current_paths}")
            PIECE_SIZES+=("${current_size}")
        fi
    fi
}

print_plan() {
    local i piece archive_name
    echo "500 GiB archive limit: $(human_size "${MAX_ARCHIVE_BYTES}")"
    echo "Archive pieces planned: ${#PIECES[@]}"
    if ((${#PIECES[@]} == 1)); then
        archive_name="${ARCHIVE_NAME}"
    fi
    for i in "${!PIECES[@]}"; do
        if ((${#PIECES[@]} == 1)); then
            archive_name="${ARCHIVE_NAME}"
        else
            archive_name="${ARCHIVE_NAME%.tar}.part$(printf '%02d' "$((i + 1))").tar"
        fi
        echo "  ${archive_name}: $(human_size "${PIECE_SIZES[${i}]}")"
        piece="${PIECES[${i}]}"
        IFS=':' read -r -a piece_items <<< "${piece}"
        printf '    %s\n' "${piece_items[@]}"
    done
}

mkdir -p "${LOG_DIR}" || fail "cannot create ${LOG_DIR}"

# A PBS job has the job ID and runs the payload below.
if [[ -n "${PBS_JOBID:-}" ]] || [[ "${RUN_LOCAL}" == "YES" ]]; then
    if [[ -n "${PBS_JOBID:-}" ]]; then
        LOG_FILE="${LOG_DIR}/to_hpss.${PBS_JOBID}.log"
    else
        LOG_FILE="${LOG_DIR}/to_hpss.manual.log"
    fi
    exec > "${LOG_FILE}" 2>&1

    echo "===== HPSS transfer job started: $(date -u '+%Y-%m-%d %H:%M:%S UTC') ====="
    echo "Log file: ${LOG_FILE}"
    echo "HPSS destination: ${HPSS_DIR}"

    for local_dir in "${LOCAL_DIRS[@]}"; do
        echo "Local directory: ${local_dir%/}"
    done

    build_plan
    print_plan

    if hsi "ls -d ${HPSS_DIR}" > /dev/null 2>&1; then
        echo "HPSS directory exists; skipping creation: ${HPSS_DIR}"
    else
        echo "Creating HPSS directory: ${HPSS_DIR}"
        hsi "mkdir -p ${HPSS_DIR}"
    fi

    trap 'rc=$?; echo "TRANSFER FAILED"; echo "Log file: ${LOG_FILE}"; exit ${rc}' ERR

    for i in "${!PIECES[@]}"; do
        if ((${#PIECES[@]} == 1)); then
            archive_name="${ARCHIVE_NAME}"
        else
            archive_name="${ARCHIVE_NAME%.tar}.part$(printf '%02d' "$((i + 1))").tar"
        fi
        hpss_tar="${HPSS_DIR}/${archive_name}"
        hpss_index="${hpss_tar}.idx"

        if hsi "ls ${hpss_tar}" > /dev/null 2>&1; then
            echo "Overwriting existing HPSS archive: ${hpss_tar}"
            hsi "rm ${hpss_tar}"
        fi
        if hsi "ls ${hpss_index}" > /dev/null 2>&1; then
            echo "Overwriting existing HPSS index: ${hpss_index}"
            hsi "rm ${hpss_index}"
        fi

        piece="${PIECES[${i}]}"
        IFS=':' read -r -a piece_items <<< "${piece}"
        echo "Creating archive $((i + 1)) of ${#PIECES[@]}: ${hpss_tar}"

        if ((${#LOCAL_DIR_SUBS[@]} > 0)); then
            cd "${LOCAL_DIRS[0]%/}"
            htar -cvhPf "${hpss_tar}" "${piece_items[@]}"
        elif ((${#LOCAL_DIRS[@]} == 1)); then
            local_dir="${LOCAL_DIRS[0]%/}"
            if [[ "${piece}" == "$(basename "${local_dir}")" ]]; then
                cd "$(dirname "${local_dir}")"
                htar -cvhPf "${hpss_tar}" "$(basename "${local_dir}")"
            else
                cd "${local_dir}"
                htar -cvhPf "${hpss_tar}" "${piece_items[@]}"
            fi
        else
            htar_args=("${piece_items[@]}")
            htar -cvhPf "${hpss_tar}" "${htar_args[@]}"
        fi

        hsi "ls -l ${hpss_tar}"
        echo "TRANSFER SUCCESSFUL: ${hpss_tar}"
    done

    trap - ERR
    echo "===== All HPSS transfer pieces finished: $(date -u '+%Y-%m-%d %H:%M:%S UTC') ====="
    echo "Log file: ${LOG_FILE}"
    exit 0
fi

# Login-node path: submit the same script as a PBS dev_transfer job.
mkdir -p "${LOG_DIR}" || fail "cannot create ${LOG_DIR}"

IFS=':' joined_dirs="${LOCAL_DIRS[*]}"
IFS=':' joined_subdirs="${LOCAL_DIR_SUBS[*]}"
export_vars="LOCAL_DIRS_ENV=${joined_dirs},LOCAL_DIR_SUBS_ENV=${joined_subdirs},ARCHIVE_NAME_ENV=${ARCHIVE_NAME},HPSS_DIR_ENV=${HPSS_DIR}"

qsub_cmd=(qsub
    -N "to_hpss"
    -j oe
    -A "${ACCOUNT}"
    -q "${QUEUE}"
    -l "select=1:ncpus=1:mem=3GB"
    -l "place=vscatter:shared"
    -l "walltime=${WALLTIME}"
    -o "${LOG_DIR}/to_hpss.out"
    -v "${export_vars}"
    "$(readlink -f "${BASH_SOURCE[0]}")")

if [[ "${DRY_RUN}" == "YES" ]]; then
    build_plan
    print_plan
    echo "qsub command:"
    printf '  %q' "${qsub_cmd[@]}"
    echo
    echo "The job recalculates this plan and logs it in:"
    echo "  ${LOG_DIR}/to_hpss.<PBS_JOBID>.log"
    exit 0
fi

jobid=$("${qsub_cmd[@]}") || fail "qsub failed"
echo "Submitted PBS job ${jobid}"
echo "Log: ${LOG_DIR}/to_hpss.${jobid}.log"
