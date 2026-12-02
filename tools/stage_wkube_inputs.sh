#!/usr/bin/env bash
# Stage both prepared canonical inputs (.parquet / .rds + .json sidecars) AND
# raw EPIC Grassland + FAOSTAT ZIP sources onto the mounted ibiom Accelerator drive
# (/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input).
set -euo pipefail

MOUNT_ROOT="${IBIOM_MOUNT:-$HOME/accelerator/mnt/ibiom}"
DEST_ROOT="$MOUNT_ROOT/Data/preprocessed_data/iBIOM_CropMapping_input"

if [ ! -d "$MOUNT_ROOT/iBIOM_Explorer" ]; then
  echo "ERROR: ibiom mount not active at $MOUNT_ROOT." >&2
  echo "Run: accli mount start ibiom" >&2
  exit 1
fi

mkdir -p \
  "$DEST_ROOT/EPIC/Grassland/YLDF" \
  "$DEST_ROOT/EPIC/Grassland/Externalities" \
  "$DEST_ROOT/EPIC/Grassland/Auxiliary" \
  "$DEST_ROOT/EPIC/YLDG" \
  "$DEST_ROOT/EPIC/OCPD" \
  "$DEST_ROOT/EPIC/Externalities" \
  "$DEST_ROOT/EPIC/Auxiliary" \
  "$DEST_ROOT/EPIC/IRGA" \
  "$DEST_ROOT/mappings" \
  "$DEST_ROOT/priors/new" \
  "$DEST_ROOT/irrigation_Bonn" \
  "$DEST_ROOT/targets/pasture/faostat_raw"

stage_copy() {
  local src="$1" dst="$2"
  # macOS APFS/Google Drive extended attributes fail on FUSE hf-mount unless -X is passed
  if [ "$(uname -s)" = "Darwin" ]; then
    cp -Xf "$src" "$dst"
  else
    cp -f "$src" "$dst"
  fi
}

require_file() {
  local src="$1" dst="$2"
  if [ ! -f "$src" ]; then
    echo "ERROR: missing required file $src" >&2
    exit 1
  fi
  echo ">>> Staging $(basename "$src") -> $dst"
  stage_copy "$src" "$dst"
}

copy_if_present() {
  local src="$1" dst="$2"
  if [ ! -f "$src" ]; then
    echo "NOTE: optional file not present: $src (skipping)" >&2
    return 0
  fi
  echo ">>> Staging optional $(basename "$src") -> $dst"
  stage_copy "$src" "$dst"
}

copy_dir_files() {
  local src_dir="$1" dst_dir="$2"
  [ -d "$src_dir" ] || return 0
  mkdir -p "$dst_dir"
  for f in "$src_dir"/*; do
    [ -f "$f" ] || continue
    stage_copy "$f" "$dst_dir/$(basename "$f")"
  done
}

# Required canonical Parquet & cropland RDS/CSV tables (+ JSON sidecars)
for f in \
  input/EPIC/EPIC_grass_params.parquet \
  input/EPIC/EPIC_grass_params.parquet.json \
  input/EPIC/EPIC_grass_simu_ref.parquet \
  input/EPIC/EPIC_grass_simu_ref.parquet.json \
  input/EPIC/DM_content.csv \
  input/EPIC/EPIC_yields.rds \
  input/EPIC/EPIC_vars.rds \
  input/EPIC/cropyieldsOLD_GLOBIOM.rds \
  input/EPIC/cropvarsOLD_GLOBIOM.rds
do
  require_file "$f" "$DEST_ROOT/EPIC/$(basename "$f")"
done

for f in \
  input/mappings/ibiom_master_spatial_mapping_1km.parquet \
  input/mappings/ibiom_master_spatial_mapping_1km.parquet.json \
  input/mappings/ibiom_master_xwalk_1km_globiom.parquet \
  input/mappings/ibiom_master_xwalk_1km_globiom.parquet.json \
  input/mappings/FAO_eurostat_EPIC_GLOBIOM_crop_mapping.R \
  input/mappings/CROP_mapping.csv
do
  require_file "$f" "$DEST_ROOT/mappings/$(basename "$f")"
done

for f in \
  input/mappings/one_km_to_lower_resolution_mapping_NUTS_2016_imputed.rds \
  input/mappings/SimU_CR_LU_map.rds
do
  copy_if_present "$f" "$DEST_ROOT/mappings/$(basename "$f")"
done

for f in \
  input/targets/pasture/faostat_national_accounts.parquet \
  input/targets/pasture/faostat_national_accounts.parquet.json \
  input/targets/pasture/eurostat_priors_nuts2_livestock.parquet \
  input/targets/pasture/eurostat_priors_nuts2_livestock.parquet.json \
  input/targets/pasture/eurostat_priors_nuts2_milk.parquet \
  input/targets/pasture/eurostat_priors_nuts2_milk.parquet.json \
  input/targets/pasture/eurostat_priors_nat_mfa.parquet \
  input/targets/pasture/eurostat_priors_nat_mfa.parquet.json
do
  require_file "$f" "$DEST_ROOT/targets/pasture/$(basename "$f")"
done

for f in \
  input/targets/faostat_avg_1998_2002.rds \
  input/targets/faostat_avg_2008_2012.rds \
  input/targets/faostat_avg_2016_2020.rds \
  input/targets/AQUASTAT_irri.csv
do
  require_file "$f" "$DEST_ROOT/targets/$(basename "$f")"
done
copy_if_present "input/targets/croptargets_GLOBIOM.rds" "$DEST_ROOT/targets/croptargets_GLOBIOM.rds"
require_file "output/country_grid.parquet" "$DEST_ROOT/country_grid.parquet"
copy_if_present "output/country_grid.parquet.json" "$DEST_ROOT/country_grid.parquet.json"

irri_staged=0
for tif in input/irrigation_Bonn/*.tif; do
  [ -f "$tif" ] || continue
  require_file "$tif" "$DEST_ROOT/irrigation_Bonn/$(basename "$tif")"
  irri_staged=$((irri_staged + 1))
done
if [ "$irri_staged" -eq 0 ]; then
  echo "ERROR: no irrigation rasters found matching input/irrigation_Bonn/*.tif" >&2
  exit 1
fi

# Raw EPIC Grassland & Cropland parameter files, priors & raw FAOSTAT archives
echo ">>> Staging raw EPIC Grassland & Cropland parameter files..."
copy_if_present "input/EPIC/Grassland/LUMClasses.xlsx" "$DEST_ROOT/EPIC/Grassland/LUMClasses.xlsx"
copy_dir_files "input/EPIC/Grassland/YLDF" "$DEST_ROOT/EPIC/Grassland/YLDF"
copy_dir_files "input/EPIC/Grassland/Externalities" "$DEST_ROOT/EPIC/Grassland/Externalities"
copy_dir_files "input/EPIC/Grassland/Auxiliary" "$DEST_ROOT/EPIC/Grassland/Auxiliary"
copy_dir_files "input/EPIC/YLDG" "$DEST_ROOT/EPIC/YLDG"
copy_dir_files "input/EPIC/OCPD" "$DEST_ROOT/EPIC/OCPD"
copy_dir_files "input/EPIC/Externalities" "$DEST_ROOT/EPIC/Externalities"
copy_dir_files "input/EPIC/Auxiliary" "$DEST_ROOT/EPIC/Auxiliary"
copy_dir_files "input/EPIC/IRGA" "$DEST_ROOT/EPIC/IRGA"
copy_dir_files "input/priors/new" "$DEST_ROOT/priors/new"
copy_dir_files "input/targets/pasture/faostat_raw" "$DEST_ROOT/targets/pasture/faostat_raw"

echo ">>> Staging complete under $DEST_ROOT"
ls -lh "$DEST_ROOT" "$DEST_ROOT/EPIC" "$DEST_ROOT/mappings" "$DEST_ROOT/targets" "$DEST_ROOT/targets/pasture"
