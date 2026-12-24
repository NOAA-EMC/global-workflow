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

usage() {
    cat << EOF
Usage: $0 SRC_PARENT SRC_NAME [HPSS_DIR]
       $0 SRC_NAME SRC_PARENT [HPSS_DIR]

Arguments may be given in any order.
Default HPSS directory:
  ${DEFAULT_HPSS_DIR}

Examples:
  $0 '/lfs/h2/emc/da/noscrub/catherine.thomas' 'obs'
  $0 'obs' '/lfs/h2/emc/da/noscrub/catherine.thomas'
  $0 'obs' '/lfs/h2/emc/da/noscrub/catherine.thomas' '/NCEPDEV/emc-global/1year/${USER}/custom'
EOF
}

if [[ $# -lt 2 || $# -gt 3 ]]; then
    usage >&2
    exit 1
fi

HPSS_DIR="${DEFAULT_HPSS_DIR}"
SRC_PARENT=""
SRC_NAME=""

for arg in "$@"; do
    if [[ "${arg}" == *"NCEPDEV/emc-global"* ]]; then
        HPSS_DIR="${arg}"
    elif [[ "${arg}" == */lfs/* ]] || [[ "${arg}" == "/lfs"* ]]; then
        if [[ -n "${SRC_PARENT}" ]]; then
            echo "ERROR: more than one source parent was provided" >&2
            exit 1
        fi
        SRC_PARENT="${arg}"
    else
        if [[ -n "${SRC_NAME}" ]]; then
            echo "ERROR: more than one source name was provided" >&2
            exit 1
        fi
        SRC_NAME="${arg}"
    fi
done

if [[ -z "${SRC_PARENT}" ]]; then
    echo "ERROR: SRC_PARENT must contain 'lfs'" >&2
    exit 1
fi

if [[ -z "${SRC_NAME}" ]]; then
    echo "ERROR: SRC_NAME was not provided" >&2
    exit 1
fi

if [[ "${SRC_NAME}" == */* ]]; then
    echo "ERROR: SRC_NAME must be a name, not a path: ${SRC_NAME}" >&2
    exit 1
fi

if [[ ! -d "${SRC_PARENT}" ]]; then
    echo "ERROR: source directory does not exist: ${SRC_PARENT}" >&2
    exit 1
fi

if [[ ! -e "${SRC_PARENT}/${SRC_NAME}" ]]; then
    echo "ERROR: source item does not exist: ${SRC_PARENT}/${SRC_NAME}" >&2
    exit 1
fi

if ! command -v hsi > /dev/null 2>&1; then
    echo "ERROR: hsi is not available" >&2
    exit 1
fi

if ! hsi "ls -d ${HPSS_DIR}" > /dev/null 2>&1; then
    echo "ERROR: HPSS directory does not exist: ${HPSS_DIR}" >&2
    exit 1
fi

cd "${SRC_PARENT}"

htar -cvhPf "${HPSS_DIR}/${SRC_NAME}.tar" "${SRC_NAME}"
hsi "ls -l ${HPSS_DIR}/${SRC_NAME}.tar"
```

## What the arguments mean

| Argument | Meaning | Example |
| --- | --- | --- |
| `SRC_PARENT` | Directory that contains the source directory | `/lfs/h2/emc/da/noscrub/catherine.thomas` |
| `SRC_NAME` | Directory below `SRC_PARENT` to archive | `obs` |
| `HPSS_DIR` | Existing HPSS destination directory; optional | `/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer` |

The script recognizes arguments by their path:

- An argument containing `NCEPDEV/emc-global` is the HPSS directory.
- An argument containing `lfs` is the source parent.
- The remaining argument is the source directory name.
- Arguments may be given in any order.

The HPSS directory is not created. It must already exist. The default is:

```text
/NCEPDEV/emc-global/1year/<user>/dogwood_xfer
```

## Submit the transfer

Replace the account if needed, then submit the job:

```bash
chmod u+x to_hpss.sh

qsub to_hpss.sh \
  /lfs/h2/emc/da/noscrub/catherine.thomas \
  obs
```

If a custom HPSS directory is needed:

```bash
qsub to_hpss.sh \
  obs \
  /lfs/h2/emc/da/noscrub/catherine.thomas \
  /NCEPDEV/emc-global/1year/${USER}/custom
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
file named `${SRC_NAME}.tar.idx`. The `.tar` file is the archive used for the
next transfer step.

## Verify the archive

The script prints the archive listing at the end. It can also be checked from
another WCOSS2 login or batch session:

```bash
hsi "ls -l /NCEPDEV/emc-global/1year/${USER}/dogwood_xfer/obs.tar"
```

For the example above, the archive is:

```text
<SRC_PARENT>/obs
  -> /NCEPDEV/emc-global/1year/<user>/dogwood_xfer/obs.tar
```

The archive contains the relative directory `obs/`, not the parent directory
`<SRC_PARENT>/`.

## Next step

Continue with
[Transferring Data from WCOSS2 to Ursa and to a Google Cloud Storage Bucket](ursa_hpss_to_gcs.md).
For general GCS restrictions and verification requirements, see
[Transferring Data to and from Google Cloud Storage](gcs_transfer.md).
