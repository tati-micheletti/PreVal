#!/bin/bash -l
# Housekeeping (added 2026-11-29, Tati: "Go ahead with your plan") after the EVE file-count quota warning for /data/birds (5,210,322 files against a soft quota of 5,000,000).
# For every finished simulation stage (array task = stage, see STAGES below; stage 1y is NOT packed) each folder named testedModels or splits is packed into ONE uncompressed
# tar file next to it (<folder>.tar; the .rds files are compressed already), the archive is verified against the loose files (same list of paths, same total size, no
# non-regular files in the folder), and only then the loose folder is removed. If any check fails the folder is left untouched and the task ends with an error.
# Nothing else is touched (analysis/, analysis_fittedTheta/, plans, manifests, caches stay as they are). To get the loose files back: tar -xf <folder>.tar -C <parent folder>.
# Usage:  sbatch --array=1-12 eve/pack_sim_models.sbatch        (one task per stage; run it from ~/projects/PreVal or anywhere, it uses absolute paths)
#SBATCH --job-name=preval-pack
#SBATCH --cpus-per-task=1
#SBATCH --mem-per-cpu=2G
#SBATCH --time=06:00:00
#SBATCH --output=/work/%u/preval/logs/pack_%A_%a.out
#SBATCH --error=/work/%u/preval/logs/pack_%A_%a.err

set -euo pipefail
mkdir -p "/work/${USER}/preval/logs"
STAGES=(stage0 stage0c stage0d stage0n stage0r stage0s stage0t stage0u stage0v stage1v stage1w stage1x)
ST="${STAGES[$((SLURM_ARRAY_TASK_ID - 1))]}"
ROOT="/data/birds/PreVal/simulation/${ST}"
[ -d "${ROOT}" ] || { echo "no such stage folder ${ROOT}"; exit 1; }
[ "${ST}" != "stage1y" ] || { echo "stage1y must not be packed by this script"; exit 1; }
TMP="/work/${USER}/preval/pack_tmp_${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID}"; mkdir -p "${TMP}"
echo "stage ${ST}: $(date)"; nPacked=0; nSkipped=0; nFiles=0
mapfile -t DIRS < <(find "${ROOT}" -type d \( -name testedModels -o -name splits \) | sort)
echo "${#DIRS[@]} folders to pack"
for d in "${DIRS[@]}"; do
  parent=$(dirname "${d}"); base=$(basename "${d}"); tarf="${parent}/${base}.tar"
  if [ -e "${tarf}" ]; then echo "SKIP (archive exists) ${d}"; nSkipped=$((nSkipped + 1)); continue; fi
  odd=$(find "${d}" -not -type f -not -type d | wc -l)
  [ "${odd}" -eq 0 ] || { echo "ERROR: ${odd} non-regular entries in ${d}; left untouched"; exit 1; }
  (cd "${parent}" && find "${base}" -type f | LC_ALL=C sort) > "${TMP}/disk.txt"
  n=$(wc -l < "${TMP}/disk.txt"); [ "${n}" -gt 0 ] || { echo "empty folder ${d}, left untouched"; continue; }
  (cd "${parent}" && tar -cf "${tarf}.partial" -T "${TMP}/disk.txt")
  tar -tf "${tarf}.partial" | grep -v '/$' | LC_ALL=C sort > "${TMP}/tar.txt"
  cmp -s "${TMP}/disk.txt" "${TMP}/tar.txt" || { echo "ERROR: file list of archive differs from disk for ${d}; folder left untouched"; exit 1; }
  sDisk=$(cd "${parent}" && xargs -d '\n' stat -c %s < "${TMP}/disk.txt" | awk '{s+=$1} END{print s+0}')
  sTar=$(tar -tvf "${tarf}.partial" | grep -v '/$' | awk '{s+=$3} END{print s+0}')
  [ "${sDisk}" = "${sTar}" ] || { echo "ERROR: total size differs (disk ${sDisk}, archive ${sTar}) for ${d}; folder left untouched"; exit 1; }
  mv "${tarf}.partial" "${tarf}"; echo "${n} files, ${sDisk} bytes, verified" > "${tarf}.count"
  rm -rf "${d}"
  echo "packed ${d}: ${n} files, ${sDisk} bytes"; nPacked=$((nPacked + 1)); nFiles=$((nFiles + n))
done
rm -rf "${TMP}"
echo "stage ${ST} done: ${nPacked} folders packed (${nFiles} loose files replaced), ${nSkipped} skipped; $(date)"
