#!/bin/bash

#===============================================================================
#
#   FILE: module-setup.sh
#
#   DESCRIPTION: This script initializes the environment module system (e.g., Lmod)
#                and establishes a clean baseline by purging or resetting currently
#                loaded modules. It dynamically adapts to the host machine by
#                sourcing a detection script and applying the correct initialization
#                paths and default module parameters for various supported HPC
#                and cloud platforms.

set -u

source "${HOMEglobal}/ush/detect_machine.sh"

if [[ ${MACHINE_ID} = hera* ]]; then
    # We are on NOAA Hera
    if (! eval module help > /dev/null 2>&1); then
        source /apps/lmod/lmod/init/bash
    fi
    export LMOD_SYSTEM_DEFAULT_MODULES=contrib
    set +u
    module reset
    set -u

elif [[ ${MACHINE_ID} = ursa* ]]; then
    # We are on NOAA Ursa
    # The PATH is not set correctly in non-interactive shells on Ursa, so we add the slurm bin directory to the PATH here.
    if ! type sbatch > /dev/null 2>&1; then
        PATH="${PATH}:/apps/slurm/default/bin"
    fi

    if (! eval module help > /dev/null 2>&1); then
        set +u
        source /apps/lmod/lmod/init/bash
        set -u
    fi
    export LMOD_SYSTEM_DEFAULT_MODULES=lmod
    # MODULEPATH sometimes isn't set properly in non-interactive shells on Ursa, so we set it explicitly here.
    export MODULEPATH="${MODULEPATH:-/apps/lmod/lmod/modulefiles/Core:/apps/spack/modules/linux-rocky9-x86_64/Core:/apps/modules/modulefiles}"
    set +u
    module reset
    set -u

elif [[ ${MACHINE_ID} = hercules* ]]; then
    # We are on Hercules
    # The PATH is not set correctly in non-interactive shells on Hercules, so we add the slurm bin directory to the PATH here.
    echo "PATH before: ${PATH}"
    if ! type sbatch > /dev/null 2>&1; then
        echo "Slurm not in PATH, adding /opt/slurm/bin/sbatch to PATH"
        PATH="${PATH}:/opt/slurm/bin/sbatch"
    fi
    echo "PATH after: ${PATH}"
    if (! eval module help > /dev/null 2>&1); then
        source /apps/other/lmod/lmod/init/bash
    fi
    export LMOD_SYSTEM_DEFAULT_MODULES=contrib
    # MODULEPATH sometimes isn't set properly in non-interactive shells on Hercules, so we set it explicitly here.
    export MODULEPATH="${MODULEPATH:-/apps/spack-managed/modulefiles/linux-rocky9-x86_64/Core:/apps/other/modulefiles:/apps/containers/modulefiles:/apps/licensed/modulefiles:/apps/contrib/modulefiles}"
    set +u
    module reset
    set -u
    echo "PATH final: ${PATH}"

elif [[ ${MACHINE_ID} = orion* ]]; then
    # We are on Orion
    if (! eval module help > /dev/null 2>&1); then
        source /apps/lmod/lmod/init/bash
    fi
    #export LMOD_SYSTEM_DEFAULT_MODULES=git/2.28.0  # contrib has a lot of stuff we shouldn't put in MODULEPATH
    #set +u
    module purge # reset causes issues on Orion sometimes.
    #set -u

elif [[ ${MACHINE_ID} = wcoss2 ]]; then
    # We are on WCOSS2
    # Ignore default modules of the same version lower in the search path (req'd by spack-stack)
    #export LMOD_TMOD_FIND_FIRST=yes #TODO: Uncomment this when using spack-stack for the entire workflow
    # Do not reset on an ecflow system
    if [[ -z "${ECF_JOB:-}" ]]; then
        module reset
    fi

elif [[ ${MACHINE_ID} = cheyenne* ]]; then
    # We are on NCAR Cheyenne
    if (! eval module help > /dev/null 2>&1); then
        source /glade/u/apps/ch/modulefiles/default/localinit/localinit.sh
    fi
    module purge

elif [[ ${MACHINE_ID} = stampede* ]]; then
    # We are on TACC Stampede
    if (! eval module help > /dev/null 2>&1); then
        source /opt/apps/lmod/lmod/init/bash
    fi
    module purge

elif [[ ${MACHINE_ID} = gaeac6 ]]; then
    # We are on GAEA C6.
    if (! eval module help > /dev/null 2>&1); then
        source /opt/cray/pe/lmod/lmod/init/bash
    fi
    # Ensure the Cray PE default-modules variable is set before resetting.
    # Shells started with --export=NONE (e.g. Rocoto Slurm jobs) need this
    # sourced explicitly; interactive and login shells already have it.
    set +u
    if [[ -z "${LMOD_SYSTEM_DEFAULT_MODULES:-}" ]]; then
        source /opt/cray/pe/lmod/lmod/init/crayPE_lmod.sh 2> /dev/null ||
            source /etc/cray-pe.d/cray-pe-configuration.sh 2> /dev/null ||
            true
    fi
    module reset
    set -u

elif [[ ${MACHINE_ID} = expanse* ]]; then
    # We are on SDSC Expanse
    if (! eval module help > /dev/null 2>&1); then
        source /etc/profile.d/modules.sh
    fi
    module purge
    module load slurm/expanse/20.02.3

elif [[ ${MACHINE_ID} = discover* ]]; then
    # We are on NCCS discover
    export SPACK_ROOT=/discover/nobackup/mapotts1/spack
    export PATH=${PATH}:${SPACK_ROOT}/bin
    . "${SPACK_ROOT}"/share/spack/setup-env.sh

elif [[ ${MACHINE_ID} = aws-ec* ]]; then
    # We are on AWS ec2
    if (! eval module help > /dev/null 2>&1); then
        source /usr/share/lmod/lmod/init/bash
    fi
    module purge

elif [[ ${MACHINE_ID} = derecho ]]; then
    # We are on NSF NCAR Derecho
    if (! eval module help > /dev/null 2>&1); then
        source /glade/u/apps/derecho/24.12/spack/opt/spack/lmod/8.7.37/gcc/12.4.0/nr3e/lmod/lmod/init/bash
    fi
    module --force purge

# TODO: This can likely be made more general once other cloud
# platforms come online.
elif [[ ${MACHINE_ID} = "noaacloud" ]]; then
    # We are on NOAA Cloud
    module purge

else
    echo WARNING: UNKNOWN PLATFORM 1>&2
fi

set +u
