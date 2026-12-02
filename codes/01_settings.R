##### CODE 01: centralized configuration, path registry, and dictionary locations
##### User-specific settings belong in user_config.R (never hardcode machine paths here).

if (!exists("resolve_input_path", mode = "function") &&
    file.exists("codes/support/fun_contracts.R")) {
  source("codes/support/fun_contracts.R")
}

if (!exists("LUM_DIR") || is.null(LUM_DIR) || !nzchar(LUM_DIR)) {
  LUM_DIR <- Sys.getenv("LUM_DIR", "")
}
if (!exists("SHARED_INPUT_DIR") || is.null(SHARED_INPUT_DIR) || !nzchar(SHARED_INPUT_DIR)) {
  SHARED_INPUT_DIR <- Sys.getenv("SHARED_INPUT_DIR", "")
}
if (!nzchar(SHARED_INPUT_DIR)) {
  SHARED_INPUT_DIR <- if (dir.exists("/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")) {
    "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input"
  } else if (dir.exists(path.expand("~/accelerator/mnt/ibiom/Data/preprocessed_data/iBIOM_CropMapping_input"))) {
    path.expand("~/accelerator/mnt/ibiom/Data/preprocessed_data/iBIOM_CropMapping_input")
  } else {
    "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input"
  }
}
if (!exists("OUTPUT_DIR") || is.null(OUTPUT_DIR) || !nzchar(OUTPUT_DIR)) {
  OUTPUT_DIR <- Sys.getenv("OUTPUT_DIR", "output")
}
OUTPUT_DIR <- trimws(as.character(OUTPUT_DIR)[1L])
if (is.na(OUTPUT_DIR) || !nzchar(OUTPUT_DIR)) OUTPUT_DIR <- "output"
if (!exists("GAMS_PATH") || is.null(GAMS_PATH)) {
  GAMS_PATH <- Sys.getenv("GAMS_PATH", "")
}
if (!exists("CROPLAND_COUNTRIES")) CROPLAND_COUNTRIES <- NULL
if (!exists("EXPORT_CROPLAND_SPATIAL")) EXPORT_CROPLAND_SPATIAL <- TRUE
if (!exists("EXPORT_COUNTRY_GPKG")) {
  EXPORT_COUNTRY_GPKG <- tolower(Sys.getenv("EXPORT_COUNTRY_GPKG", "0")) %in% c("1", "true", "yes")
}
if (!exists("EXPORT_COUNTRY_1KM_MULTIBAND_COG")) {
  EXPORT_COUNTRY_1KM_MULTIBAND_COG <- tolower(Sys.getenv("EXPORT_COUNTRY_1KM_MULTIBAND_COG", "0")) %in% c("1", "true", "yes")
}
if (!exists("EXPORT_COUNTRY_100M_PARQUET")) {
  EXPORT_COUNTRY_100M_PARQUET <- tolower(Sys.getenv("EXPORT_COUNTRY_100M_PARQUET", "0")) %in% c("1", "true", "yes")
}
if (!exists("EXPORT_CROPLAND_100M_PER_CROP")) {
  EXPORT_CROPLAND_100M_PER_CROP <- tolower(Sys.getenv("EXPORT_CROPLAND_100M_PER_CROP", "0")) %in% c("1", "true", "yes")
}
if (!exists("PASTURE_COUNTRIES")) PASTURE_COUNTRIES <- NULL
if (exists("LIVESTOCK_ACCOUNTING_SOURCE") && !is.null(LIVESTOCK_ACCOUNTING_SOURCE) && nzchar(LIVESTOCK_ACCOUNTING_SOURCE)) {
  if (!identical(tolower(trimws(as.character(LIVESTOCK_ACCOUNTING_SOURCE)[1L])), "faostat")) {
    stop(sprintf("Unsupported LIVESTOCK_ACCOUNTING_SOURCE '%s'; allowed: 'faostat'.", LIVESTOCK_ACCOUNTING_SOURCE))
  }
}
if (!exists("GAMMA_LEVEL") || is.null(GAMMA_LEVEL) || !nzchar(GAMMA_LEVEL)) {
  GAMMA_LEVEL <- Sys.getenv("GAMMA_LEVEL", "nuts0")
}
GAMMA_LEVEL <- tolower(trimws(as.character(GAMMA_LEVEL)[1L]))
if (!GAMMA_LEVEL %in% c("nuts0", "nuts2")) {
  stop(sprintf("Unsupported GAMMA_LEVEL '%s'; allowed: 'nuts0', 'nuts2'.", GAMMA_LEVEL))
}
ncores_env <- suppressWarnings(as.integer(Sys.getenv("NCORES", "")))
if (!is.na(ncores_env) && ncores_env >= 1L) {
  if (requireNamespace("data.table", quietly = TRUE)) {
    data.table::setDTthreads(ncores_env)
  }
  if (requireNamespace("arrow", quietly = TRUE)) {
    arrow::set_cpu_count(ncores_env)
    arrow::set_io_thread_count(min(4L, ncores_env))
  }
}
if (!exists("OUTPUT_RESOLUTION") || is.null(OUTPUT_RESOLUTION) || !length(OUTPUT_RESOLUTION) ||
    (length(OUTPUT_RESOLUTION) == 1L && !nzchar(OUTPUT_RESOLUTION))) {
  OUTPUT_RESOLUTION <- Sys.getenv("OUTPUT_RESOLUTION", "1km")
}
OUTPUT_RESOLUTION <- trimws(unlist(strsplit(as.character(OUTPUT_RESOLUTION), ",")))
if (any(tolower(OUTPUT_RESOLUTION) %in% c("both", "all"))) {
  OUTPUT_RESOLUTION <- c("1km", "100m")
}
OUTPUT_RESOLUTION <- unique(tolower(OUTPUT_RESOLUTION[nzchar(OUTPUT_RESOLUTION)]))
if (length(OUTPUT_RESOLUTION) == 0L) OUTPUT_RESOLUTION <- "1km"
bad_res <- setdiff(OUTPUT_RESOLUTION, c("1km", "100m"))
if (length(bad_res) > 0L) {
  stop(sprintf("Unsupported OUTPUT_RESOLUTION token(s): %s; allowed: '1km', '100m', 'both'.",
               paste(bad_res, collapse = ", ")))
}
if (!exists("KEEP_INTERMEDIATES") || is.null(KEEP_INTERMEDIATES) || !length(KEEP_INTERMEDIATES)) {
  KEEP_INTERMEDIATES <- tolower(Sys.getenv("KEEP_INTERMEDIATES", "0")) %in% c("1", "true", "yes")
} else {
  KEEP_INTERMEDIATES <- isTRUE(KEEP_INTERMEDIATES) ||
    tolower(as.character(KEEP_INTERMEDIATES)[1L]) %in% c("1", "true", "yes")
}

## Canonical multi-root data directories (no hardcoded user home/C:/ paths)
prior_dir       <- resolve_input_path("priors/new", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
eea_dir         <- resolve_input_path("EEA_1km", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
lum_dir_resolved <- if (nzchar(LUM_DIR)) {
  LUM_DIR
} else if (dir.exists("/mnt/wdrv/iBIOM_Explorer/Land_use_and_management")) {
  "/mnt/wdrv/iBIOM_Explorer/Land_use_and_management"
} else if (dir.exists(path.expand("~/accelerator/mnt/ibiom/iBIOM_Explorer/Land_use_and_management"))) {
  path.expand("~/accelerator/mnt/ibiom/iBIOM_Explorer/Land_use_and_management")
} else {
  file.path(INPUT_DIR, "LUM_data")
}
mapping_dir     <- resolve_input_path("mappings", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
lum_energy_dir  <- resolve_input_path("LUM_fit_with_energy_levels_V5", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
simu_shp_path   <- resolve_input_path("SIMU_LAEA/5arcmin_simu_world_ETRS_1989_LAEA_wsimuID.shp", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
irri_raster_path <- resolve_input_path("irrigation_Bonn/Total_IR_A_2010.tif", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)

## Prepared shared & cropland inputs (generated by codes/support/prep_*.R if missing)
cg_cand <- resolve_input_path("country_grid.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
out_cg  <- file.path(get_output_dir(), "country_grid.rds")
country_grid_path <- if (file.exists(cg_cand)) {
  cg_cand
} else if (file.exists(out_cg)) {
  warning(sprintf("[01_settings] Canonical country_grid.rds not in INPUT_DIR/SHARED_INPUT_DIR; using output fallback: %s", out_cg))
  out_cg
} else {
  cg_cand
}
country.grid.path          <- country_grid_path # Compatibility alias for prep_country_grid.R
epic_map_path              <- resolve_input_path("EPIC/MAP/EUEPIC_SimUID_1k_updt.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
simu_map_path              <- resolve_input_path("mappings/SimU_CR_LU_map.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_yields_path           <- resolve_input_path("EPIC/EPIC_yields.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_vars_path             <- resolve_input_path("EPIC/EPIC_vars.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
globiom_yields_path        <- resolve_input_path("EPIC/cropyieldsOLD_GLOBIOM.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
globiom_vars_path          <- resolve_input_path("EPIC/cropvarsOLD_GLOBIOM.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
globiom_target_path        <- resolve_input_path("targets/croptargets_GLOBIOM.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
faostat_crop_targets_path  <- resolve_input_path("targets/faostat_avg_1998_2002.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
aquastat_irri_path         <- resolve_input_path("targets/AQUASTAT_irri.csv", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
eea_nuts_map_path           <- resolve_input_path("mappings/EEAref_LAMAnuts_mapping_oct17.csv", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
cell_simu_map_path          <- resolve_input_path("mappings/CELLCODE_SimU_mapping.csv", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
master_spatial_map_pq_path  <- resolve_input_path("mappings/ibiom_master_spatial_mapping_1km.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
master_spatial_map_rds_path <- resolve_input_path("mappings/ibiom_master_spatial_mapping_1km.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
master_xwalk_globiom_pq_path  <- resolve_input_path("mappings/ibiom_master_xwalk_1km_globiom.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
master_xwalk_globiom_rds_path <- resolve_input_path("mappings/ibiom_master_xwalk_1km_globiom.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
crop_mapping_csv_path      <- resolve_input_path("mappings/CROP_mapping.csv", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_crop_mapping_r_path   <- resolve_input_path("mappings/FAO_eurostat_EPIC_GLOBIOM_crop_mapping.R", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_dm_content_path       <- resolve_input_path("EPIC/DM_content.csv", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
if (!file.exists(epic_dm_content_path)) {
  dm_upper <- resolve_input_path("EPIC/DM_CONTENT.csv", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
  if (file.exists(dm_upper)) epic_dm_content_path <- dm_upper
}

## Authoritative checked-in dictionaries (codes/support/dictionaries/)
dict_dir                    <- "./codes/support/dictionaries"
country_lookup_csv          <- file.path(dict_dir, "country_nuts0_lookup.csv")
crop_lookup_csv             <- file.path(dict_dir, "crop_lookup.csv")
crop_crosswalk_epic_csv     <- file.path(dict_dir, "crop_crosswalk_epic.csv")
aquastat_crosswalk_csv      <- file.path(dict_dir, "aquastat_crop_crosswalk.csv")
lum_crop_classes_csv        <- file.path(dict_dir, "lum_crop_classes.csv")
storm_prior_bands_csv       <- file.path(dict_dir, "storm_prior_bands.csv")
nuts2_crosswalk_csv         <- file.path(dict_dir, "nuts2_2021_to_2016_crosswalk.csv")
nuts2_legacy_crosswalk_csv  <- file.path(dict_dir, "nuts2_legacy_to_2016_crosswalk.csv")
cropland_layer_catalogue_csv <- file.path(dict_dir, "cropland_layer_catalogue.csv")
lum_grass_classes_csv       <- file.path(dict_dir, "lum_grass_classes.csv")
pasture_constants_csv       <- file.path(dict_dir, "pasture_reference_constants.csv")
pasture_band_catalogue_csv  <- file.path(dict_dir, "pasture_band_catalogue.csv")

## Derive additional cropland variable roles directly from authoritative cropland_layer_catalogue.csv
if (file.exists(cropland_layer_catalogue_csv)) {
  .lcat_cfg <- load_lookup_csv(
    cropland_layer_catalogue_csv,
    req_cols = c("source_col", "scale_with_yield", "crosswalk_epic")
  )
  .as_flag <- function(v) isTRUE(v) | tolower(as.character(v)) %in% c("true", "t", "1")
  extra_vars     <- as.character(.lcat_cfg[!(.lcat_cfg$source_col %in% c("area_ha", "yield_t_ha")), ]$source_col)
  scale_vars     <- as.character(.lcat_cfg[.as_flag(.lcat_cfg$scale_with_yield) & .lcat_cfg$source_col != "yield_t_ha", ]$source_col)
  crosswalk_vars <- as.character(.lcat_cfg[.as_flag(.lcat_cfg$crosswalk_epic), ]$source_col)
  rm(.lcat_cfg, .as_flag)
} else {
  extra_vars     <- c("n_fert_kg_ha", "irri_water_mm", "soc_t_c_ha", "soc_flux_t_c_ha_yr")
  scale_vars     <- c("n_fert_kg_ha", "irri_water_mm", "soc_flux_t_c_ha_yr")
  crosswalk_vars <- c("soc_t_c_ha", "soc_flux_t_c_ha_yr")
}

## Pasture & ruminant livestock module paths (multi-root across INPUT_DIR and SHARED_INPUT_DIR)
epic_grass_raw_dir           <- resolve_input_path("EPIC/Grassland", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_grass_rds_path          <- resolve_input_path("EPIC/EPIC_grass_params.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_grass_pq_path           <- resolve_input_path("EPIC/EPIC_grass_params.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_grass_ref_rds_path      <- resolve_input_path("EPIC/EPIC_grass_simu_ref.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
epic_grass_ref_pq_path       <- resolve_input_path("EPIC/EPIC_grass_simu_ref.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
if (file.exists(master_spatial_map_pq_path)) {
  grid_1km_map_path <- master_spatial_map_pq_path
} else {
  grid_1km_map_path <- resolve_input_path("mappings/one_km_to_lower_resolution_mapping_NUTS_2016_imputed.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
  if (file.exists(grid_1km_map_path)) {
    warning(sprintf("[01_settings] Master 1 km Parquet not found; falling back to legacy RDS: %s", grid_1km_map_path))
  }
}
pasture_target_dir           <- resolve_input_path("targets/pasture", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
faostat_raw_dir              <- resolve_input_path("targets/pasture/faostat_raw", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
faostat_accounts_rds_path    <- resolve_input_path("targets/pasture/faostat_national_accounts.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
faostat_accounts_pq_path     <- resolve_input_path("targets/pasture/faostat_national_accounts.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
eurostat_priors_rds_path     <- resolve_input_path("targets/pasture/eurostat_priors_nuts2.rds", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
eurostat_priors_lsk_pq_path  <- resolve_input_path("targets/pasture/eurostat_priors_nuts2_livestock.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
eurostat_priors_milk_pq_path <- resolve_input_path("targets/pasture/eurostat_priors_nuts2_milk.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
eurostat_priors_mfa_pq_path  <- resolve_input_path("targets/pasture/eurostat_priors_nat_mfa.parquet", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
