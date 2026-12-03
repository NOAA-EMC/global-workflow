#! /usr/bin/env bash

#######
# Shell environment setup for all J-Jobs.
#
# Source after jjob_standard_vars.sh at the top of every J-Job.
#
# Handles:
#   - Sourcing utility functions (wait_for_file, dataroot_com_path, timer,
#       postamble)
#   - Setting shell options (nullglob)
#   - Each utility script exports its own functions via declare -xf
#   - Setting up the postamble EXIT trap for script timing and cleanup
#   - Running setpdy.sh and sourcing PDY date variables
#
# Requires in environment:
#   HOMEglobal (mandatory)
#   USHglobal, start_time (defaulted here if not already set)
#######

##############################################
# Shell defaults (allow sourcing without jjob_standard_vars.sh)
##############################################
# Ensure USHglobal is set for scripts that source this file directly
# (e.g. run_mpmd.sh)
export USHglobal="${USHglobal:-${HOMEglobal}/ush}"
export start_time=${start_time:-$(date +%s)}
export _calling_script=${_calling_script:-$(basename "${BASH_SOURCE[1]}")}

##############################################
# Utility functions
##############################################
source "${USHglobal}/wait_for_file.sh"
source "${USHglobal}/dataroot_com_path.sh"
source "${USHglobal}/timer.sh"
if command -v err_exit > /dev/null 2>&1; then
    err_exit() {
        export -n SHELLOPTS
        command err_exit "$@"
    }
    declare -xf err_exit
else
    echo "FATAL ERROR: err_exit is undefined!"
    exit 1
fi
shopt -s nullglob # Allow null globs instead of treating * as literal

##############################################
# Shell options
##############################################
export SHELLOPTS
##############################################
# Create and enter the working directory
##############################################
source "${USHglobal}/setup_data_dir.sh" "${DATA}"

# pgmout is a relative path read by err_exit; must exist once we're in $DATA
[[ -e "${pgmout}" ]] || touch "${pgmout}"

# Activate tracing
set -x

##############################################
# Exit trap: run postamble on exit to report elapsed time and clean up
##############################################
if [[ "${TRAP_POSTAMBLE:-NO}" == "YES" ]]; then
    # shellcheck disable=SC2064
    trap "${USHglobal}/postamble.sh ${start_time}" EXIT
fi

##############################################
# Temporal variables: PDY, PDYm#, PDYp# (via setpdy.sh)
##############################################
# setpdy.sh may not be available in all environments; failures are non-fatal
setpdy.sh || true
source ./PDY || true
