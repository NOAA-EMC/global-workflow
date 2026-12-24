# Transferring Data from WCOSS2 to HPSS

This guide explains how to archive a directory from a WCOSS2 `lfs` path and
transfer it to an existing directory in HPSS. Run the archive job in the
`dev_transfer` queue; do not run `htar` on a WCOSS2 login node.

After creating the HPSS archive, continue with
[Transferring Data from WCOSS2 to Ursa and to Google Cloud Storage](ursa_hpss_to_gcs.md)
to download it on Ursa and optionally upload it to a Google Cloud Storage bucket.

## Transfer script

Save the following as `to_hpss.sh`:

```bash
#!/bin/bash
#PBS -N to_hpss
#PBS -j oe
#PBS -A GFS-DEV
#PBS -q dev_transfer
#PBS -l select=1:ncpus=1:mem=3GB
#PBS -l place=vscatter:shared
#PBS -l walltime=06:00:00

set -euo pipefail

DEFAULT_HPSS_DIR="/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer"
HPSS_DIR=""
LOCAL_DIR=""
ARCHIVE_NAME=""

if [[ $# -lt 2 || $# -gt 3 ]]; then
    echo "Usage: $0 LOCAL_DIR ARCHIVE_NAME [HPSS_DIR]" >&2
    exit 1
fi

for arg in "$@"; do
    if [[ "${arg}" == /lfs/* ]]; then
        LOCAL_DIR="${arg}"
    elif [[ "${arg}" == /NCEPDEV/emc-global/* ]]; then
        HPSS_DIR="${arg}"
    else
        ARCHIVE_NAME="${arg}"
    fi
done

HPSS_DIR="${HPSS_DIR:-${DEFAULT_HPSS_DIR}}"
LOCAL_DIR="${LOCAL_DIR%/}"

if [[ -z "${LOCAL_DIR}" ]]; then
    echo "ERROR: no /lfs local directory was provided" >&2
    exit 1
fi

if [[ -z "${ARCHIVE_NAME}" ]]; then
    echo "ERROR: no archive name was provided" >&2
    exit 1
fi

if [[ ! -d "${LOCAL_DIR}" ]]; then
    echo "ERROR: local directory does not exist: ${LOCAL_DIR}" >&2
    exit 1
fi

if [[ "${ARCHIVE_NAME}" == */* ]]; then
    echo "ERROR: archive name must not contain a path: ${ARCHIVE_NAME}" >&2
    exit 1
fi

if [[ "${ARCHIVE_NAME}" != *.tar ]]; then
    ARCHIVE_NAME="${ARCHIVE_NAME}.tar"
fi

LOCAL_PARENT=$(dirname "${LOCAL_DIR}")
LOCAL_NAME=$(basename "${LOCAL_DIR}")

hsi "mkdir -p ${HPSS_DIR}"
cd "${LOCAL_PARENT}"

htar -cvhPf "${HPSS_DIR}/${ARCHIVE_NAME}" "${LOCAL_NAME}"
hsi "ls -l ${HPSS_DIR}/${ARCHIVE_NAME}"
```

## What the arguments mean

| Argument | Meaning | Example |
| --- | --- | --- |
| `LOCAL_DIR` | Exact local directory to archive | `/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026` |
| `ARCHIVE_NAME` | Archive name under `HPSS_DIR`; `.tar` is added if needed | `obs-2026` |
| `HPSS_DIR` | HPSS destination directory; optional. It is created if needed. | `/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer` |

The script recognizes arguments by their path:

- An argument beginning with `/lfs/` is the local directory.
- An argument beginning with `/NCEPDEV/emc-global/` is the HPSS directory.
- The remaining argument is the archive name.
- Arguments may be given in any order.

The script creates the HPSS directory if it does not exist. The default is:

```text
/NCEPDEV/emc-global/1year/<user>/dogwood_xfer
```

## Submit the transfer

Replace the account if needed, then submit the job:

```bash
chmod u+x to_hpss.sh

qsub -F "/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026 obs-2026" \
  to_hpss.sh
```

If a custom HPSS directory is needed:

```bash
qsub -F "obs-2026 /NCEPDEV/emc-global/1year/${USER}/custom /lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026" \
  to_hpss.sh
```

Monitor the job:

```bash
qstat -u ${USER}
```

Check the job output:

```bash
cat to_hpss.o<job-id>
```

A successful run contains `HTAR: HTAR SUCCESSFUL`. It also creates an HPSS index
file named `${ARCHIVE_NAME}.idx`. The `.tar` file is the archive used for the
next transfer step.

## Verify the archive

The script prints the archive listing at the end. It can also be checked from
another WCOSS2 login or batch session:

```bash
hsi "ls -l /NCEPDEV/emc-global/1year/${USER}/dogwood_xfer/obs-2026.tar"
```

For the example above, the archive is:

```text
/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026
  -> /NCEPDEV/emc-global/1year/<user>/dogwood_xfer/obs-2026.tar
```

The archive contains the relative directory `2026/`, not the parent directory
`.../obs/`.

## Next step

Continue with
[Transferring Data from WCOSS2 to Ursa and to a Google Cloud Storage Bucket](ursa_hpss_to_gcs.md).
For general GCS restrictions and verification requirements, see
[Transferring Data to and from Google Cloud Storage](gcs_transfer.md).
