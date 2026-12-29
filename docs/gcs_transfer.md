# Transferring Data to and from Google Cloud Storage

This guide explains how to transfer Global Workflow data between an HPC
system and Google Cloud Storage (GCS). It applies to login and compute nodes
without assuming a particular source or destination machine.

The examples use environment variables:

```bash
export PROJECT="<gcp-project-id>"
export BUCKET="gs://<bucket-name>"
export LOCATION="<bucket-region>"
export STAGING="<scratch-directory-owned-by-user>"
mkdir -p "${STAGING}"
```

To move data from WCOSS2 through HPSS and Ursa into a bucket, see
[ursa_hpss_to_gcs.md](ursa_hpss_to_gcs.md).

Run GCS authentication and data transfers on approved login or compute nodes
according to local HPC policy. Do not place credentials or service-account key
files in source-code repositories.

On Nimbus, `dev/ush/gcs_copy.sh` submits a one-node `compute-c1b` copy job.
It accepts a GCS URL or local absolute path for either source or destination:

```bash
dev/ush/gcs_copy.sh \
  gs://wcoss-anton-space1/cathy_wcoss2/hpssrestar.enkfgdas20261208.tar \
  /lfs-c1b/work/global-workflow-data/tmp/
```

Use `-n` to print the Slurm command without submitting it. Use `-L` only inside
an existing allocation. Run `-h` for all options.

## 1. Authentication

Set the project and authenticate with the approved Google account:

```bash
gcloud config set project "${PROJECT}"
gcloud auth login --no-launch-browser
gcloud auth print-access-token >/dev/null
```

On systems where `gcloud` is not installed, load or install the Google Cloud
CLI in a user-owned directory. Reauthenticate if a transfer reports an expired
credential.

## 2. Create or verify the bucket

Create the bucket once, with public access disabled:

```bash
gcloud storage buckets create "${BUCKET}" \
  --project="${PROJECT}" \
  --location="${LOCATION}" \
  --uniform-bucket-level-access \
  --public-access-prevention
```

Verify the bucket settings and access:

```bash
gcloud storage buckets describe "${BUCKET}" \
  --format="yaml(name,location,storage_class,iam_configuration)"
gcloud storage ls "${BUCKET}"
```

Keep public access prevention enabled. If restricted data is authorized for
transfer, apply the required IAM restrictions at the bucket or project level
and verify access before copying any file.

## 3. Locate and identify restricted data

Some dump and analysis files are protected by an HPC restricted group, commonly
named `rstprod`. Group membership alone does not authorize copying such data
between systems or into GCS.

Before archiving or uploading, inventory candidate files with `stat`:

```bash
export SOURCE="<top-level-source-directory>"

find -P "${SOURCE}" -type f -printf '%p\t%g\t%M\n' |
  sort > "${STAGING}/source_files_with_groups.txt"

awk -F '\t' '$2 == "rstprod" {print $1}' \
  "${STAGING}/source_files_with_groups.txt" \
  > "${STAGING}/restricted_files.txt"

wc -l "${STAGING}/restricted_files.txt"
cat "${STAGING}/restricted_files.txt"
```

Check a single file directly:

```bash
stat -c '%n owner=%U group=%G mode=%A' "${SOURCE}/<filename>"
```

Do not use filename extensions to infer restrictions. Two files with similar
names or extensions can have different group ownership.

Also check symlinks because `find -P` does not follow them:

```bash
find -P "${SOURCE}" -type l -printf '%p -> %l\n' |
  sort > "${STAGING}/source_symlinks.txt"

wc -l "${STAGING}/source_symlinks.txt"
cat "${STAGING}/source_symlinks.txt"
```

If a directory entry is a symlink to data elsewhere, decide explicitly whether
the target should be archived as a regular file. Record the policy decision
and archive only the approved manifest.

## 4. Replace restricted files with approved data

If the project provides an approved unrestricted mirror, copy replacement files
by exact filename. Do not copy an entire mirror unless the entire directory is
approved.

```bash
export RESTRICTED_SOURCE="<restricted-dump-root>"
export REPLACEMENT_SOURCE="<approved-unrestricted-mirror>"
export REPLACEMENT_LIST="${STAGING}/approved_replacements.txt"
```

Example replacement-list format:

```text
<cycle>/<filename>
<cycle>/<filename>
```

Before staging each replacement, verify both the source and destination:

```bash
while read -r entry; do
  filename=${entry##*/}
  restricted_file="${RESTRICTED_SOURCE}/${entry}"
  replacement="${REPLACEMENT_SOURCE}/${entry}"

  test -f "${replacement}" ||
    { echo "Missing approved replacement: ${replacement}" >&2; exit 1; }

  source_group=$(stat -c '%G' "${replacement}")
  test "${source_group}" != "rstprod" ||
    { echo "Replacement is still restricted: ${replacement}" >&2; exit 1; }

  echo "${entry} ${source_group}"
done < "${REPLACEMENT_LIST}"
```

Keep a manifest containing:

- Original filename
- Original source path
- Original group
- Replacement path, or `no-approved-replacement`
- Destination path
- SHA-256 of the final staged file

For names without an approved replacement, omit the file only after checking
the workflow can operate without it or setting a documented alternate mode.
Do not substitute an invented or unverified file.

## 5. Build an archive from an explicit manifest

Transfer the minimum required files rather than whole shared directories.
Create the file manifest on a login node and build the archive on a compute
node.

Use regular-file paths and avoid shell globs that may include symlinks:

```bash
export ARCHIVE_ROOT="${STAGING}/archive-root"
export ARCHIVE="${STAGING}/case-data.tar.gz"
export MANIFEST="${STAGING}/archive_manifest.txt"

rm -rf "${ARCHIVE_ROOT}"
mkdir -p "${ARCHIVE_ROOT}"
```

Stage a file at its required relative path:

```bash
relative="<cycle>/atmos/<filename>"
mkdir -p "${ARCHIVE_ROOT}/$(dirname "${relative}")"

cp --no-dereference \
  "<approved-source>/<filename>" \
  "${ARCHIVE_ROOT}/${relative}"
```

Verify every staged file before archiving:

```bash
find -P "${ARCHIVE_ROOT}" -type f -printf '%P\n' |
  sort > "${MANIFEST}"

while read -r relative; do
  file="${ARCHIVE_ROOT}/${relative}"
  test -f "${file}" ||
    { echo "Missing staged file: ${file}" >&2; exit 1; }
  test "$(stat -c '%G' "${file}")" != "rstprod" ||
    { echo "Restricted file staged: ${file}" >&2; exit 1; }
done < "${MANIFEST}"

wc -l "${MANIFEST}"
```

Create the archive from the staged root:

```bash
tar -I 'pigz -p 16' -cf "${ARCHIVE}" \
  -C "${ARCHIVE_ROOT}" -T "${MANIFEST}"
```

Do not use `tar -h` when the staged area must contain no symlinks. If source
links are intentionally required, resolve them before staging and record that
all archive entries are regular files.

Verify the archive:

```bash
gzip -t "${ARCHIVE}"

tar -tzf "${ARCHIVE}" | sort > "${STAGING}/archive_contents.txt"
tar -tvzf "${ARCHIVE}" | awk '$1 ~ /^l/ {print}' \
  > "${STAGING}/archive_symlinks.txt"

test ! -s "${STAGING}/archive_symlinks.txt" ||
  { echo "Symlinks remain in archive"; exit 1; }

sha256sum "${ARCHIVE}" | tee "${STAGING}/archive.sha256"
```

## 6. Restriction verification

Before upload, perform a source-and-archive check:

```bash
export RESTRICTED_NAMES="${STAGING}/restricted_source_names.txt"

# restricted_source_names.txt contains filenames known to have group rstprod.
grep -Fxf "${RESTRICTED_NAMES}" "${MANIFEST}" &&
  { echo "Restricted names are present in archive manifest"; exit 1; } ||
  echo "Restricted filename check passed"

grep -Fxf "${RESTRICTED_NAMES}" "${STAGING}/archive_contents.txt" &&
  { echo "Restricted names are present in archive"; exit 1; } ||
  echo "Archive filename check passed"

find -P "${ARCHIVE_ROOT}" -type f -exec stat -c '%n %G' {} + |
  awk '$NF == "rstprod" {print}'
```

The final `awk` command must produce no output.

An archive should not be uploaded until:

- The manifest is complete.
- All staged files are regular files.
- No staged or archived file is in `rstprod`.
- All missing restricted names have an approved disposition.
- Gzip integrity passes.
- The archive SHA-256 is recorded.

If a restricted file is found after transfer, stop the upload, quarantine the
local copy and staged copy, and delete or restrict the GCS object according to
the system security procedure.

## 7. Upload

For a few gigabytes, a login node is normally sufficient. Run large transfers
in an approved Slurm job.

Upload one archive:

```bash
gcloud storage cp "${ARCHIVE}" \
  "${BUCKET}/approved-data/"
```

Upload several archives:

```bash
gcloud storage cp "${STAGING}"/*.tar.gz \
  "${BUCKET}/approved-data/"
```

For interrupted directory transfers, use resumable copy or `rsync`:

```bash
gcloud storage rsync --recursive \
  "${ARCHIVE_ROOT}" \
  "${BUCKET}/approved-data/"
```

List uploaded objects:

```bash
gcloud storage ls -l "${BUCKET}/approved-data/**"
```

## 8. Verify the GCS copy

Compare the local CRC32C and SHA-256 values with the GCS object:

```bash
gcloud storage hash "${ARCHIVE}"
gcloud storage hash "${BUCKET}/approved-data/$(basename "${ARCHIVE}")"

sha256sum -c "${STAGING}/archive.sha256"
```

CRC32C values must match. Downloading and comparing a SHA-256 file is an
optional additional record.

## 9. Download

Download an archive on an approved node:

```bash
gcloud storage cp \
  "${BUCKET}/approved-data/$(basename "${ARCHIVE}")" \
  "${STAGING}/"
```

Verify the local archive again:

```bash
gzip -t "${STAGING}/$(basename "${ARCHIVE}")"
sha256sum "${STAGING}/$(basename "${ARCHIVE}")"
```

## 10. Extract

Extract only into an existing, approved destination:

```bash
export DEST="<approved-destination>"
mkdir -p "${DEST}"

tar -xzf "${STAGING}/$(basename "${ARCHIVE}")" -C "${DEST}"

find -P "${DEST}" -type l -printf '%p -> %l\n'
test -f "${DEST}/<required-status-file>"
```

Check ownership and symlinks after extraction:

```bash
find -P "${DEST}" -type f -exec stat -c '%n %G %A' {} + |
  sort
```

No extracted file should be in `rstprod` unless that restricted handling was
explicitly approved.

## 11. Clean up

After the transfer and destination checks pass, remove only named temporary
archives and staging manifests:

```bash
rm -f "${ARCHIVE}" "${STAGING}/archive.sha256"
rm -f "${STAGING}/archive_contents.txt"
rm -f "${STAGING}/archive_symlinks.txt"
```

Do not delete the source data or shared project directories. Restricted objects
must be removed or quarantined through the security and data-management
procedure for the system.
