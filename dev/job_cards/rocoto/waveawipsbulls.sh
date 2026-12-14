#! /usr/bin/env bash

set -x

###############################################################
# Source FV3GFS workflow modules
source "${HOMEglobal}/dev/ush/load_modules.sh" run
status=$?
if [[ ${status} -ne 0 ]]; then
    exit "${status}"
fi

if [[ "${MACHINE_ID}" == "nimbus" ]]; then
    # TODO: Remove this temporary util_shared setup when an official Nimbus module is available.
    util_shared_root="/lfs-c1b/work/russ_treadon/prod/util_shared.v1.5.1_nimbus"
    util_shared_bin="${util_shared_root}/bin_nimbus"

    export UTILSHAREDROOT="${util_shared_root}"
    export USHshared="${util_shared_root}/ush"
    export FIXshared="${util_shared_root}/fix"
    export PARMshared="${util_shared_root}/parm"

    export ANOMGB="${util_shared_bin}/anomgb"
    export BULL2SEQ="${util_shared_bin}/bull2seq"
    export BULLPROI="${util_shared_bin}/bullproi"
    export SUPVIT="${util_shared_bin}/supvit"
    export MKGRB25="${util_shared_bin}/mkgrb25"
    export ASCII2SHP="${util_shared_bin}/ascii2shp"
    export OVERGRIDID="${util_shared_bin}/overgridid"
    export OVERDATEGRIB="${util_shared_bin}/overdate.grib"
    export DEBUFR="${util_shared_root}/bin/debufr"
    export CWORDSH="${util_shared_bin}/cwordsh"
    export UKAUXFLD="${util_shared_bin}/ukauxfld"
    export UNPMGRB1="${util_shared_bin}/unpmgrb1"
    export MK125FLS="${util_shared_bin}/mk125fls"
    export MK125FLW="${util_shared_bin}/mk125flw"
    export WEBTITLE="${util_shared_bin}/webtitle"

    export PATH="${util_shared_root}/ush:${PATH}"
fi

export job="waveawipsbulls"
export jobid="${job}.$$"

###############################################################
# Execute the JJOB
"${HOMEglobal}/dev/jobs/JGFS_WAVE_AWIPS_BULLS"
status=$?

exit "${status}"
