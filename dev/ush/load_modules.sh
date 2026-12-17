#! /usr/bin/env bash

###############################################################
# Consolidated module loading script for global-workflow
# Usage: source load_modules.sh [module_type]
# where module_type can be: run, gsi, verif, ufsda, ufswm, setup
# Default module_type is 'run'
###############################################################

if [[ "$-" == *x* ]]; then
    set_x=YES
else
    set_x=NO
fi

if [[ "${DEBUG_WORKFLOW:-NO}" == "NO" ]]; then
    echo "Loading modules quietly..."
    set +x
fi

# Parse module type argument
MODULE_TYPE="${1:-run}"

# For backwards compatibility, handle ufsda options
UFSDA_MODS="GDAS"
if [[ "${MODULE_TYPE}" == "--eva" ]]; then
    MODULE_TYPE="ufsda"
    UFSDA_MODS="EVA"
elif [[ "${MODULE_TYPE}" == "--gdas" ]]; then
    MODULE_TYPE="ufsda"
    UFSDA_MODS="GDAS"
fi

# Setup runtime environment by loading modules
ulimit_s=$(ulimit -S -s)

# Test if HOMEglobal is defined.  If not, then try to determine it with git rev-parse
_unset_homegfs="NO"
if [[ -z ${HOMEglobal+x} ]]; then
    echo "INFO: HOMEglobal is not defined.  Attempting to find the global-workflow root directory"
    # HOMEglobal will be removed from the environment at the end of this script
    _unset_homegfs="YES"

    script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" &> /dev/null && pwd)
    HOMEglobal=$(cd "${script_dir}" && git rev-parse --show-toplevel)
    export HOMEglobal
    err=$?
    if [[ ${err} -ne 0 ]]; then
        is_git_dir=$(cd -- "${script_dir}" &> /dev/null && git rev-parse --is-inside-work-tree)
        git_stat=$?
        if [[ ${git_stat} -ne 0 || ${is_git_dir} != "true" ]]; then
            echo "FATAL ERROR: unable to determine the root because it is not a git repository."
        else
            echo "FATAL ERROR: unable to determine the root because git rev-parse --show-toplevel failed for an unknown reason"
        fi
        echo "FATAL ERROR: Unable to load modules.  Exiting"
        exit 1
    fi
fi

# Find module command and purge:
source "${HOMEglobal}/ush/detect_machine.sh"
source "${HOMEglobal}/ush/module-setup.sh"

# Use cache-independent module discovery on Nimbus, where compute and login
# nodes can expose different software stacks.
if [[ "${MACHINE_ID}" == "nimbus" ]]; then
    module_use() {
        module --ignore_cache use "$@"
    }
    module_load() {
        module --ignore_cache load "$@"
    }
    module_is_avail() {
        module --ignore_cache is-avail "$@"
    }
else
    module_use() {
        module use "$@"
    }
    module_load() {
        module load "$@"
    }
    module_is_avail() {
        module is-avail "$@"
    }
fi

# Handle different module types
case "${MODULE_TYPE}" in
    "ufswm")
        # UFS Weather Model modules - special handling
        source "${HOMEglobal}/versions/run.ver"
        module_use "${HOMEglobal}/sorc/ufs_model.fd/modulefiles"
        if [[ "${MACHINE_ID}" == "nimbus" ]]; then
            ufs_module="ufs_nimbus.oneapi"
        else
            ufs_module="ufs_${MACHINE_ID}.intel"
        fi
        module_load "${ufs_module}"
        export err=$?
        if [[ ${err} -ne 0 ]]; then
            echo "FATAL ERROR: Failed to load ${ufs_module}"
            exit 1
        fi
        if [[ -z "${ECF_JOB:-}" ]]; then
            if [[ "${MACHINE_ID}" == "nimbus" ]]; then
                module_use "${HOMEglobal}/modulefiles"
                module_load gw_setup.nimbus
            else
                module_load prod_util
            fi
        fi
        if [[ "${MACHINE_ID}" == "wcoss2" ]]; then
            module_load "cray-pals/${cray_pals_ver}"
            module_load "cfp/${cfp_ver}"
            module_load "libjpeg/${libjpeg_ver}"
            module_load "python/${python_ver}"
            module_load "ve/gfs/${ve_gfs_ver}"
            module_load craype-network-ucx
            module_load "cray-mpich-ucx/${cray_mpich_ver}"
            module_load "wgrib2/${wgrib2_ver}"
        else
            export UTILROOT=${prod_util_ROOT}
            source "${HOMEglobal}/versions/run.ver"
            module_load "wgrib2/${wgrib2_ver}"
        fi
        export WGRIB2=wgrib2

        module list
        ;;

    "ufsda")
        # UFSDA modules - special handling
        module_use "${HOMEglobal}/sorc/gdas.cd/modulefiles"

        case "${MACHINE_ID}" in
            "hera" | "orion" | "hercules" | "wcoss2" | "gaeac5" | "gaeac6" | "nimbus" | "ursa" | "noaacloud")
                #TODO: Remove LMOD_TMOD_FIND_FIRST line when spack-stack on WCOSS2
                if [[ "${MACHINE_ID}" == "wcoss2" ]]; then
                    export LMOD_TMOD_FIND_FIRST=yes
                    # TODO: Add path to GDASApp libraries and cray-mpich as temporary patches
                    export LD_LIBRARY_PATH="${LD_LIBRARY_PATH}:${HOMEglobal}/sorc/gdas.cd/build/lib"
                    # TODO: Remove LD_LIBRARY_PATH line as soon as permanent solution is available
                    export LD_LIBRARY_PATH="${LD_LIBRARY_PATH}:/opt/cray/pe/mpich/8.1.29/ofi/intel/2022.1/lib"
                fi
                if [[ "${MACHINE_ID}" == "nimbus" ]]; then
                    module_use "/lfs-c1b/work/alexander_richert/stack/spack-stack/envs/nco-sci-oneapi-2026.1.0/modules_flat/Core"
                    module_load "${UFSDA_MODS}/nimbus.intel"
                else
                    module_load "${UFSDA_MODS}/${MACHINE_ID}"
                fi
                export err=$?
                if [[ ${err} -ne 0 ]]; then
                    echo "FATAL ERROR: Failed to load ${UFSDA_MODS}/${MACHINE_ID}"
                    exit 1
                fi
                if [[ "${MACHINE_ID}" == "nimbus" && -z "${ECF_JOB:-}" ]]; then
                    module_use "${HOMEglobal}/modulefiles"
                    module_load gw_setup.nimbus
                    export err=$?
                    if [[ ${err} -ne 0 ]]; then
                        echo "FATAL ERROR: Failed to load gw_setup.nimbus"
                        exit 1
                    fi
                fi
                ncdump=$(command -v ncdump)
                NETCDF=$(echo "${ncdump}" | cut -d " " -f 3)
                export NETCDF
                ;;
            "acorn")
                echo WARNING: UFSDA NOT SUPPORTED ON 'acorn'
                ;;
            *)
                echo "WARNING: UNKNOWN PLATFORM"
                ;;
        esac

        module list

        if [[ "${set_x}" == "YES" ]]; then
            set -x
        fi

        pip list
        ;;

    "verif")
        # EMC_verif-global modules -- use that submodule's module files
        if [[ "${MACHINE_ID}" == "wcoss2" ]]; then
            source "${HOMEglobal}/sorc/verif-global.fd/versions/run.ver"
        fi
        module_use "${HOMEglobal}/sorc/verif-global.fd/modulefiles"
        module_load "emc_verif_global_${MACHINE_ID}"
        export err=$?
        if [[ ${err} -ne 0 ]]; then
            echo "FATAL ERROR: Failed to load emc_verif_global_${MACHINE_ID}"
            exit 1
        fi
        module list

        ;;

    "run" | "gsi" | "setup" | "upp")

        # Test that the version file exists
        if [[ ! -f "${HOMEglobal}/versions/run.ver" ]]; then
            echo "FATAL ERROR: ${HOMEglobal}/versions/run.ver does not exist!"
            echo "HINT: Run link_workflow.sh first."
            exit 1
        fi

        # Load our modules:
        module_use "${HOMEglobal}/modulefiles"

        # Determine target module based on type and machine
        target_module="gw_${MODULE_TYPE}.${MACHINE_ID}"

        # Check if the target module file exists, fall back to gw_run if not
        if ! module_is_avail "${target_module}" 2> /dev/null; then
            if [[ "${MODULE_TYPE}" != "run" ]]; then
                echo "INFO: ${target_module} module not available, falling back to gw_run.${MACHINE_ID}"
                mod_type="run"
            fi
            target_module="gw_run.${MACHINE_ID}"
        else
            mod_type="${MODULE_TYPE}"
        fi

        # Source versions file
        if [[ "${mod_type}" != "verif" ]]; then
            source "${HOMEglobal}/versions/run.ver"
        fi

        #### Work around for upp module loading issues that is inconsistance with non-wcoss2 run.ver
        if [[ "${mod_type}" == "upp" && "${MACHINE_ID}" != "wcoss2" ]]; then
            export hdf5_ver="1.10.6"
            export netcdf_ver="4.7.4"
            export g2tmpl_ver="1.16.0"
            export crtm_ver="2.4.0.1" #### gfs_goesupp
            #### Workaround for access ${HOMEglobal}/sorc location
            export PYTHONPATH=${HOMEglobal}/sorc/wxflow/src:/apps/dev/ve/intel/19.1.3.304/python/3.12.0/gw/1.0/lib/python3.12/site-packages:${HOMEglobal}/ush/python
        fi
        if [[ "${mod_type}" == "run" ]]; then
            export PYTHONPATH=${HOMEglobal}/sorc/wxflow/src:/apps/ops/prod/nco/core/prod_util.v2.0.9/ush:/apps/dev/ve/intel/19.1.3.304/python/3.12.0/gw/1.0/lib/python3.12/site-packages:${HOMEglobal}/ush/python
        fi

        if [[ -n "${target_module}" ]]; then
            module_load "${target_module}"
            export err=$?
            if [[ ${err} -ne 0 ]]; then
                echo "FATAL ERROR: Failed to load ${target_module}"
                exit 1
            fi
        else
            echo "FATAL ERROR: Could not determine target module for MODULE_TYPE='${MODULE_TYPE}' and MACHINE_ID='${MACHINE_ID}'"
            exit 1
        fi

        module list

        if [[ "${set_x}" == "YES" ]]; then
            set -x
        fi
        ;;

    *)
        echo "FATAL ERROR: Unknown module type '${MODULE_TYPE}'"
        echo "Valid types: run, gsi, verif, ufsda, ufswm, setup"
        ;;

esac

# Set up the PYTHONPATH to include wxflow from HOMEglobal
if [[ -d "${HOMEglobal}/sorc/wxflow/src" ]]; then
    PYTHONPATH="${HOMEglobal}/sorc/wxflow/src${PYTHONPATH:+:${PYTHONPATH}}"
fi

# Add HOMEglobal/ush/python to PYTHONPATH
PYTHONPATH="${PYTHONPATH:+${PYTHONPATH}:}${HOMEglobal}/ush/python"
export PYTHONPATH

# Restore stack soft limit:
ulimit -S -s "${ulimit_s}"
unset ulimit_s

# Unset HOMEglobal if it was not set at the beginning of this script
if [[ ${_unset_homegfs} == "YES" ]]; then
    unset HOMEglobal
fi
