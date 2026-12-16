date
hostname
set -xe  # print commands as they are executed and enable signal trapping

export PS4='+ $SECONDS + '

# Variables needed for communication with ecFlow
export ECF_NAME=%ECF_NAME%
export ECF_HOST=%ECF_LOGHOST%
export ECF_PORT=%ECF_PORT%
export ECF_PASS=%ECF_PASS%
export ECF_TRYNO=%ECF_TRYNO%
export ECF_RID=${ECF_RID:-${PBS_JOBID:-$(hostname -s).$$}}
export ECF_JOB=%ECF_JOB%
export ECF_JOBOUT=%ECF_JOBOUT%
export ecflow_ver=%ecflow_ver%

if [ -d /apps/ops/prod ]; then # On WCOSS2
  set +x
  echo "Running 'module reset'"
  module reset
  set -x
fi

set +x
echo "Load prod_util"
if [[ -d /lfs-c1b ]]; then # On Nimbus
  # Temporary Nimbus configuration until prod_util is provided by the platform stack.
  prod_util_root="/lfs-c1b/work/russell_manser/software/prod_util.v2.0.14"
  export PATH="${prod_util_root}/ush${PATH:+:${PATH}}"
  export PATH="${prod_util_root}/exec${PATH:+:${PATH}}"
  export PYTHONPATH="${prod_util_root}/ush${PYTHONPATH:+:${PYTHONPATH}}"
  export UTILROOT="${prod_util_root}"
  export prod_util_ROOT="${prod_util_root}"
  export FSYNC="${prod_util_root}/exec/fsync_file"
else
  module load prod_util
fi
set -x
# Determine the PDY for this cycle.
#   In NCO/production the operational date file is authoritative, so PDY is
#   always read from it.  In a development / near-real-time environment the
#   ecFlow suite manages its own PDY (advanced and published by the cycle_begin
#   script).  This lets the suite process the actual date of interest even
#   when it lags behind real time -- reading the operational date file in that
#   situation would yield the wrong (current operational) PDY and stall the
#   workflow.  See NOAA-EMC/global-workflow#5116.
if [ "%MACHINE_SITE%" = "development" ]; then
  # Set PDYstart if starting on a date before current PDY
  ecf_PDYstart="%PDYstart:%"
  if [ -z "${ecf_PDYstart}" ]; then
    export PDYstart=
  fi
  # Prefer the suite-provided PDY (the ecFlow PDY variable set by cycle_begin).
  # Fall back to the operational date file when it is not yet set, e.g. on the
  # very first cycle before cycle_begin has run.
  export ecf_pdy_set="YES"
  export PDY="%PDY:%"
  if [ -z "${PDY}" ]; then
    if [ -z "${PDYstart}" ]; then
      suite=%SUITE%
      echo "WARNING -- ecFlow PDY and PDYstart variables are unset, falling back to operational date file"
      echo " If you wish to run a different PDY, set the ecflow PDYstart variable prior to running the suite via"
      echo "   ecflow_client --alter add variable PDYstart YYYYMMDD /${suite}"
      export PDY=$(cut -c7-14 /lfs/h1/ops/prod/com/date/t%CYC%z)
      # Let cycle_begin know that ecflow's PDY variable is unset
    else
      export PDY="${PDYstart}"
    fi
    ecf_pdy_set="NO"
  fi
else
  export PDY=$(cut -c7-14 /lfs/h1/ops/prod/com/date/t%CYC%z)
fi

if [ -d /apps/ops/prod ]; then # On WCOSS2
  set +x
  echo "Running "module reset""
  module reset
  set -x
fi

# Setting the model package location
modelhome=%PACKAGEHOME:%
eval "export HOME${model:?'model undefined'}=$modelhome"
eval "versionfile=\$HOME${model}/versions/run.ver"
if [ -f "$versionfile" ]; then . $versionfile ; fi
modelver=$(echo ${modelhome} | perl -pe "s:.*?/${model}\.(v[\d\.a-z]+).*:\1:")
eval "export ${model}_ver=$modelver"

export envir=%ENVIR%
export MACHINE_SITE=%MACHINE_SITE%
export RUN_ENVIR=${RUN_ENVIR:-nco}
export SENDECF=${SENDECF:-YES}
export SENDCOM=${SENDCOM:-YES}
if [ -n "%PDY:%" ]; then export PDY=${PDY:-%PDY:%}; fi
if [ -n "%PARATEST:%" ]; then export PARATEST=${PARATEST:-%PARATEST:%}; fi
if [ -n "%COMPATH:%" ]; then export COMPATH=${COMPATH:-%COMPATH:%}; fi
if [ -n "%MAILTO:%" ]; then export MAILTO=${MAILTO:-%MAILTO:%}; fi
if [ -n "%DBNLOG:%" ]; then export DBNLOG=${DBNLOG:-%DBNLOG:%}; fi
export KEEPDATA=NO
export SENDDBN=${SENDDBN:-%SENDDBN:YES%}
export DBNLOG=${DBNLOG:-%DBNLOG:YES%}
export SENDDBN_NTC=${SENDDBN_NTC:-%SENDDBN_NTC:YES%}
if [ -n "%DBNLOGDIR:%" ]; then export DBNLOGDIR="%DBNLOGDIR:%"; fi
if [ -n "%DATAROOT:%" ]; then export DATAROOT="%DATAROOT:%"; fi
if [ -n "%EXPDIR:%" ]; then export EXPDIR="%EXPDIR:%"; fi

if [ -d /apps/ops/prod ]; then # On WCOSS2
  set +x
  if [ $(whoami) == ops.para ]; then
    module use -a /apps/ops/para/nco/modulefiles/core
  fi
  echo "Running module load ecflow/$ecflow_ver"
  module load ecflow/$ecflow_ver
  echo "ecflow module location: $(module display ecflow |& head -2 | tail -1 | sed 's/:$//')"
  set -x
  . ${ECF_ROOT}/versions/run.ver
  set +x
  module load prod_util/${prod_util_ver}
  module load prod_envir/${prod_envir_ver}
  echo "Listing modules from head.h:"
  module list
  set -x
  if [[ ! " ops.prod ops.para " =~ " $(whoami) " ]]; then
    echo "Allow over-riding defaults for developers"
    if [ -n "%COMROOT:%" ]; then export COMROOT="%COMROOT:%"; fi
    if [ -n "%DATAROOT:%" ]; then export DATAROOT="%DATAROOT:%"; fi
    if [ -n "%DCOMROOT:%" ]; then export DCOMROOT="%DCOMROOT:%"; fi
  fi
fi

timeout 300 ecflow_client --init=${ECF_RID}

if [[ " ops.prod ops.para " =~ " $(whoami) " ]]; then
  POST_OUT=${POST_OUT:-/lfs/h1/ops/%ENVIR%/tmp/posts/ecflow_post_in.${ECF_RID}}
  echo 'export ECF_NAME=${ECF_NAME}' > $POST_OUT
  echo 'export ECF_HOST=${ECF_HOST}' >> $POST_OUT
  echo 'export ECF_PORT=${ECF_PORT}' >> $POST_OUT
  echo 'export ECF_PASS=${ECF_PASS}' >> $POST_OUT
  echo 'export ECF_TRYNO=${ECF_TRYNO}' >> $POST_OUT
  echo 'export ECF_RID=${ECF_RID}' >> $POST_OUT
fi

# Define error handler
ERROR() {
  set +ex
  if [ "$1" -eq 0 ]; then
     msg="Killed by signal (likely via qdel)"
  else
     msg="Killed by signal $1"
  fi
  #To send email about failure, uncomment next line and update email list:
#echo "${ECF_NAME} log file: ${ECF_JOBOUT}" | mail -s "GFSv17 ecflow realtime job failure: ${ECF_NAME}" ${USER}@noaa.gov
  ecflow_client --abort="$msg"
  echo $msg
  if [[ " ops.prod ops.para " =~ " $(whoami) " ]]; then
    echo "# Trap Caught" >>$POST_OUT
  fi
  trap $1; exit $1
}
# Trap all error and exit signals
trap 'ERROR $?' ERR EXIT
