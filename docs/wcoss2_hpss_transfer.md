# Transferring Data from WCOSS2 to HPSS

This guide explains how to archive a directory from a WCOSS2 `lfs` path and
transfer it to HPSS. Run the archive job in the `dev_transfer` queue; do not run
`htar` on a WCOSS2 login node.

After creating the HPSS archive, continue with
[Transferring Data from WCOSS2 to Ursa and to Google Cloud Storage](ursa_hpss_to_gcs.md)
to download it on Ursa and optionally upload it to a Google Cloud Storage bucket.

## Transfer script

Use [`dev/ush/wcoss_to_hpss.sh`](../dev/ush/wcoss_to_hpss.sh). On a WCOSS2 login
node it submits a PBS job. Inside the job it creates the HPSS directory, writes
the archive, and writes a detailed log under
`${HOME}/hpss_transfer_outputs`.

Examples:

```bash
# Submit one directory.
dev/ush/wcoss_to_hpss.sh \
  --local-dir /lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026 \
  --archive-name obs-2026

# Submit several directories.
dev/ush/wcoss_to_hpss.sh \
  --local-dir /lfs/path/a \
  --local-dir /lfs/path/b \
  --archive-name case-data

# Submit selected subdirectories below one directory.
dev/ush/wcoss_to_hpss.sh \
  --local-dir /lfs/h2/emc/gfstemp/emc.global/IC/hpssrestart \
  --local-dir-sub gdas.20261207 \
  --local-dir-sub gdas.20261208 \
  --local-dir-sub enkfgdas.20261207 \
  --local-dir-sub enkfgdas.20261208 \
  --archive-name hpssrestart
```

Use `--dry-run` to print the `qsub` command without submitting it. Use `--local`
only in an interactive PBS allocation or under PBS itself.

The script can also be submitted directly with `qsub -v`. The default walltime
is 6 hours; to shorten it, use `-l walltime=`, not `-v`:

```bash
qsub -v "LOCAL_DIR=/lfs/path/a,LOCAL_DIR_SUBS=sub1:sub2,ARCHIVE_NAME=my-archive" \
  dev/ush/wcoss_to_hpss.sh

qsub -l walltime=04:00:00 -v "LOCAL_DIR=/lfs/path/a,ARCHIVE_NAME=my-archive" \
  dev/ush/wcoss_to_hpss.sh
```

## Split archives larger than 3 TiB

The script estimates the local size of each selected directory with
`du -sL -B1` (`-L` follows symbolic links, as `htar -h` does).
It treats 3 TiB as `3 * 1024^4` bytes.

If the selected data is above 3 TiB, the script:

1. measures top-level entries below the selected directory;
2. packs entries into archive pieces below the 3 TiB limit;
3. recursively splits a top-level directory that is itself above 3 TiB;
4. assigns names `archive.part01.tar`, `archive.part02.tar`, and so on;
5. prints the exact piece names, estimated sizes and contents in the job log.

For example, `case-data.tar` that is 4 TiB may be planned as:

```text
Archive pieces planned: 2
  case-data.part01.tar: 2.7 TiB
    gfs.20261226
  case-data.part02.tar: 2.1 TiB
    gfs.20261227
```

The estimate is informational. A split piece can exceed 3 TiB if it contains
one individual file or one indivisible directory larger than the limit. The log
prints a `WARNING` in that case.

## What the arguments mean

| Argument | Meaning | Example |
| --- | --- | --- |
| `--local-dir DIR` | Exact local directory to archive. Repeat this option to include multiple directories. | `/lfs/h2/emc/da/noscrub/catherine.thomas/obs/2026` |
| `--local-dir-sub DIR` | Subdirectory below a single `--local-dir`. Repeat this option to select more subdirectories. | `obs` or `data/2026` |
| `--archive-name NAME` | Base archive name under `HPSS_DIR`; `.tar` is added if needed. | `obs-2026` |
| `--hpss-dir DIR` | HPSS destination directory. Optional; it is created if needed. | `/NCEPDEV/emc-global/1year/${USER}/dogwood_xfer` |
| `--account ACCOUNT` | PBS account. Default `GFS-DEV`. | `GFS-DEV` |
| `--queue QUEUE` | PBS queue. Default `dev_transfer`. | `dev_transfer` |
| `--walltime TIME` | PBS walltime. Default and maximum `06:00:00`. | `04:00:00` |
| `--dry-run` | Print the `qsub` command and split plan without submitting it. | |
| `--local` | Run in the current shell instead of submitting a PBS job. | |

The script creates the HPSS directory if it does not exist. The default is:

```text
/NCEPDEV/emc-global/1year/<user>/dogwood_xfer
```

## Monitor and check the transfer

Monitor the job:

```bash
qstat -u "${USER}"
```

The script creates this log directory before submission:

```bash
mkdir -p "${HOME}/hpss_transfer_outputs"
ls -lt "${HOME}/hpss_transfer_outputs/"
cat "${HOME}/hpss_transfer_outputs/to_hpss.<job-id>.log"
```

A successful run contains `TRANSFER SUCCESSFUL` for every archive piece. It also
creates an HPSS index file named `<archive>.idx`. A failed run contains
`TRANSFER FAILED` and the archive path.

Check an archive from another WCOSS2 session:

```bash
hsi "ls -l /NCEPDEV/emc-global/1year/${USER}/dogwood_xfer/obs-2026.tar"
```

For a directory below 3 TiB, the archive contains the relative directory name,
for example `2026/`. For split archives, transfer each `.tar` piece to Ursa and
use the piece names reported in the log.

## Next step

Continue with
[Transferring Data from WCOSS2 to Ursa and to a Google Cloud Storage Bucket](ursa_hpss_to_gcs.md).
