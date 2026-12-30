#! /usr/bin/env bash
set -x

# Set strict mode which will exit on error or undefined variable
# and exit on error in a pipeline (e.g. if a command in "cmd | cmd2" fails)
source "${USHglobal}/set_strict.sh"

# File Service Manager (FSM) for Global Workflow
# WGF (Workflow Group Family Assignment) - atmos, marine
# RJN (Request Job Name) - prep, forecast

# Helper function to scan forecast output files in chronological order and
# trigger ecFlow release events as each file becomes ready.
# Usage: scan_and_release <scan_flag_var> <state_array_name> <event_prefix> \
#                         <file_template_with_%s_for_fhr3d> <min_bytes> <fhr_list...>
scan_and_release() {
    local flag_var=$1
    local arr_name=$2
    local event=$3
    local tmpl=$4
    local min_bytes=$5
    shift 5

    # shellcheck disable=SC2034
    local -n scan_flag="${flag_var}"
    # shellcheck disable=SC2034
    local -n state="${arr_name}"
    local skip_this_scan="NO"
    local fhr fhr_idx fhr_3d file actual_size

    scan_flag="NO"
    echo "Proceeding with ${flag_var}"

    for fhr in "$@"; do
        fhr_idx=$((10#${fhr}))
        fhr_3d=$(printf "%03d" "${fhr_idx}")
        # shellcheck disable=SC2059
        printf -v file "${tmpl}" "${fhr_3d}"

        if [[ "${state[fhr_idx]:-}" == "YES" ]]; then
            echo "Skip found FHR${fhr_3d}"
            continue
        fi

        if [[ "${skip_this_scan}" == "NO" ]]; then
            if [[ -s "${file}" ]]; then
                if ((min_bytes > 0)); then
                    actual_size=$(stat -c%s "${file}")
                else
                    actual_size=0
                fi
                if ((min_bytes == 0 || actual_size >= min_bytes)); then
                    state[fhr_idx]="YES"
                    ecflow_client --event "${event}_f${fhr_3d}"
                    continue
                fi
            fi

            if [[ "${state[fhr_idx]:-}" == "NO" ]]; then
                echo "FSM ${event} is waiting for file: ${file}"
                skip_this_scan="YES"
                # shellcheck disable=SC2034
                scan_flag="YES"
                proceed_trigger_scan="YES"
                break
            fi
        fi
    done
}

previous_cycle=$(date --utc -d "${PDY} ${cyc} - ${assim_freq:-6} hours" +%Y%m%d%H)
previous_cycle_PDY="${previous_cycle:0:8}"
previous_cycle_cyc="${previous_cycle:8:2}"

# Initialize switch
scan_release_gfs_atmos_prep="NO"
scan_release_gdas_atmos_prep="NO"
scan_release_gfs_marine_prepoceanobs="NO"
scan_release_gfs_atmos_product="NO"
scan_release_gfs_ocean_product="NO"
scan_release_gfs_ice_product="NO"
scan_release_gdas_atmos_product="NO"
scan_release_gfs_wave_post_gridded="NO"
scan_release_gdas_marine_prepoceanobs="NO"
scan_release_gdas_wave_post_gridded="NO"
scan_release_gfs_atmos_goesupp="NO"

# Initialize sleep time for as long as 5 hours
sleep_time_interval=1

if [[ "${RUN}" == "gfs" ]]; then
    if [[ "${RJN:-}" == "prep" ]]; then
        if [[ "${WGF:-}" == "atmos" ]]; then
            scan_release_gfs_atmos_prep="YES"
        elif [[ "${WGF:-}" == "marine" ]]; then
            scan_release_gfs_marine_prepoceanobs="YES"
        fi
    fi
fi

if [[ "${RUN}" == "gdas" ]]; then
    if [[ "${RJN:-}" == "prep" ]]; then
        if [[ "${WGF:-}" == "atmos" ]]; then
            scan_release_gdas_atmos_prep="YES"
        elif [[ "${WGF:-}" == "marine" ]]; then
            scan_release_gdas_marine_prepoceanobs="YES"
        fi
    fi
fi

if [[ "${RJN:-}" == "forecast" ]]; then
    if [[ "${RUN}" == "gfs" ]]; then
        scan_release_gfs_atmos_product="YES"
        scan_release_gfs_wave_post_gridded="YES"
        scan_release_gfs_ocean_product="YES"
        scan_release_gfs_ice_product="YES"
        scan_release_gfs_atmos_goesupp="YES"
        # Initialize search array (referenced dynamically via nameref in scan_and_release)
        # shellcheck disable=SC2034
        for fhr in $(seq 0 3 384); do
            array_element_atmos_master[fhr]="NO"
            array_element_ocean_uglo_15km[fhr]="NO"
            array_element_atm_log[fhr]="NO"
        done
        # shellcheck disable=SC2034
        for fhr in $(seq 6 6 384); do
            array_element_ocean_6hr_avg[fhr]="NO"
            array_element_ice_6hr_avg[fhr]="NO"
        done
    fi
    if [[ "${RUN}" == "gdas" ]]; then
        scan_release_gdas_atmos_product="YES"
        scan_release_gdas_wave_post_gridded="YES"
        # shellcheck disable=SC2034
        for fhr in $(seq 0 9); do
            array_element_atmos_master[fhr]="NO"
            array_element_ocean_uglo_15km[fhr]="NO"
        done
    fi
fi

# Forecast hour lists per product cadence
mapfile -t fhrs_gfs_384 < <(
    seq 0 1 119
    seq 120 3 384
)
mapfile -t fhrs_gfs_6hr < <(seq 6 6 384)
mapfile -t fhrs_gdas_9hr < <(seq 0 9)

#### COMINobsproc=${COMINobsproc:-${DMPDIR}/gfs.${PDY}/${cyc}/atmos}
COMINgdasobs="${COMINgdasobs:-${DMPDIR:-}/gdas.${previous_cycle_PDY}/${previous_cycle_cyc}/atmos}"

proceed_trigger_scan="YES"
while [[ "${proceed_trigger_scan}" == "YES" ]]; do
    proceed_trigger_scan="NO"

    #### release_gfs_atmos_prep
    if [[ "${scan_release_gfs_atmos_prep}" == "YES" ]]; then
        echo "Proceeding with scan_release_gfs_atmos_prep"
        COMINobsproc=${DMPDIR:-}/gfs.${PDY}/${cyc}/atmos
        bufr_files=("${COMINobsproc}"/gfs.t*z.*.bufr_d)
        if [[ -s "${COMINgdasobs}/gdas.t${previous_cycle_cyc}z.updated.status.tm00.bufr_d" ]] && [[ -s "${COMINobsproc}/gfs.t${cyc}z.prepbufr" ]] && [[ ${#bufr_files[@]} -ge 60 ]]; then
            ecflow_client --event release_gfs_atmos_prep
            scan_release_gfs_atmos_prep="NO"
        else
            proceed_trigger_scan="YES"
        fi
    fi

    #### release_gfs_marine_prepoceanobs
    if [[ "${scan_release_gfs_marine_prepoceanobs}" == "YES" ]]; then
        skip_this_scan="YES"
        echo "Proceeding with scan_release_gfs_marine_prepoceanobs"
        # TODO remove/change this and look at obsproc for the bufr files
        COMIN_prep_ocean_obs=${DMPDIR_ocean:-}/gfs.${PDY}/${cyc}/ocean
        for ty_md in adt icec sst insitu; do
            # Check for the existence of files for each type of marine observation; if any type is missing, skip the rest and wait for the next scan
            if ! compgen -G "${COMIN_prep_ocean_obs}/${ty_md}/*${ty_md}*" > /dev/null; then
                skip_this_scan="NO"
                proceed_trigger_scan="YES"
            fi
        done
        if [[ "${skip_this_scan}" == "YES" ]]; then
            ecflow_client --event release_gfs_marine_prepoceanobs
            scan_release_gfs_marine_prepoceanobs="NO"
        fi
    fi

    #### release_gfs_atmos_product
    if [[ "${scan_release_gfs_atmos_product}" == "YES" ]]; then
        scan_and_release scan_release_gfs_atmos_product array_element_atmos_master \
            release_gfs_atmos_product \
            "${COMIN_ATMOS_MASTER}/gfs.t${cyc}z.master.f%s.grib2" \
            0 "${fhrs_gfs_384[@]}"
    fi

    #### release_gfs_wave_post_gridded
    if [[ "${scan_release_gfs_wave_post_gridded}" == "YES" ]]; then
        scan_and_release scan_release_gfs_wave_post_gridded array_element_ocean_uglo_15km \
            release_gfs_wave_post_gridded \
            "${COMIN_WAVE_HISTORY}/gfs.t${cyc}z.uglo_15km.f%s.bin" \
            0 "${fhrs_gfs_384[@]}"
    fi

    #### release_gfs_ocean_product
    if [[ "${scan_release_gfs_ocean_product}" == "YES" ]]; then
        scan_and_release scan_release_gfs_ocean_product array_element_ocean_6hr_avg \
            release_gfs_ocean_product \
            "${COMIN_OCEAN_HISTORY}/gfs.t${cyc}z.6hr_avg.f%s.nc" \
            957349888 "${fhrs_gfs_6hr[@]}"
    fi

    #### release_gfs_ice_product
    if [[ "${scan_release_gfs_ice_product}" == "YES" ]]; then
        scan_and_release scan_release_gfs_ice_product array_element_ice_6hr_avg \
            release_gfs_ice_product \
            "${COMIN_ICE_HISTORY}/gfs.t${cyc}z.6hr_avg.f%s.nc" \
            0 "${fhrs_gfs_6hr[@]}"
    fi

    #### release_gdas_atmos_prep
    if [[ "${scan_release_gdas_atmos_prep}" == "YES" ]]; then
        echo "Proceeding with scan_release_gdas_atmos_prep"
        COMINobsproc=${DMPDIR:-}/gdas.${PDY}/${cyc}/atmos
        if [[ -s ${COMINgdasobs}/gdas.t${previous_cycle_cyc}z.updated.status.tm00.bufr_d ]] && [[ -s ${COMINobsproc}/gdas.t${cyc}z.prepbufr ]] && [[ -s ${COMINobsproc}/gdas.t${cyc}z.updated.status.tm00.bufr_d ]]; then
            ecflow_client --event release_gdas_atmos_prep
            scan_release_gdas_atmos_prep="NO"
        else
            proceed_trigger_scan="YES"
        fi
    fi

    #### release_gdas_marine_prepoceanobs
    if [[ "${scan_release_gdas_marine_prepoceanobs}" == "YES" ]]; then
        skip_this_scan="YES"
        echo "Proceeding with scan_release_gdas_marine_prepoceanobs"
        # TODO remove/change this and look at obsproc for the bufr files
        COMIN_prep_ocean_obs=${DMPDIR_ocean:-}/gdas.${PDY}/${cyc}/ocean
        for ty_md in adt icec sst insitu; do
            if ! compgen -G "${COMIN_prep_ocean_obs}/${ty_md}/*${ty_md}*" > /dev/null; then
                skip_this_scan="NO"
                proceed_trigger_scan="YES"
            fi
        done
        if [[ "${skip_this_scan}" == "YES" ]]; then
            ecflow_client --event release_gdas_marine_prepoceanobs
            scan_release_gdas_marine_prepoceanobs="NO"
        fi
    fi

    #### release_gdas_atmos_product
    if [[ "${scan_release_gdas_atmos_product}" == "YES" ]]; then
        scan_and_release scan_release_gdas_atmos_product array_element_atmos_master \
            release_gdas_atmos_product \
            "${COMIN_ATMOS_MASTER}/gdas.t${cyc}z.master.f%s.grib2" \
            0 "${fhrs_gdas_9hr[@]}"
    fi

    #### release_gdas_wave_post_gridded
    if [[ "${scan_release_gdas_wave_post_gridded}" == "YES" ]]; then
        scan_and_release scan_release_gdas_wave_post_gridded array_element_ocean_uglo_15km \
            release_gdas_wave_post_gridded \
            "${COMIN_WAVE_HISTORY}/gdas.t${cyc}z.uglo_15km.f%s.bin" \
            0 "${fhrs_gdas_9hr[@]}"
    fi

    #### release_gfs_atmos_goesupp
    if [[ "${scan_release_gfs_atmos_goesupp}" == "YES" ]]; then
        scan_and_release scan_release_gfs_atmos_goesupp array_element_atm_log \
            release_gfs_atmos_goesupp \
            "${COMIN_ATMOS_HISTORY}/gfs.t${cyc}z.log.f%s.txt" \
            0 "${fhrs_gfs_384[@]}"
    fi

    sleep_time_interval=$((sleep_time_interval + 1))
    if [[ ${sleep_time_interval} -eq 600 ]]; then
        err_exit "Waiting over 5 hours for expected files; ABORT!"
    fi
    [[ ${proceed_trigger_scan} == "YES" ]] && sleep 30
done # proceed_trigger_scan

exit 0
