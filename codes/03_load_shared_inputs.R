##### CODE 03: load shared inputs once before the cropland country x year loop
##### Uses the unified 1 km master spatial mapping (ibiom_master_spatial_mapping_1km.parquet)
##### with transparent fallback to legacy EEA_1km shapefiles / EUEPIC / 5arcmin shapefiles if absent.

check_file_hydrated(country_grid_path, check_magic = TRUE)

country_lookup <- load_lookup_csv(
  country_lookup_csv,
  req_cols = c("nuts0_id", "country_label", "faostat_name", "globiom_region", "in_eu28_lum"),
  key_cols = "nuts0_id"
)

country_grid <- standardize_spatial_keys(readRDS(country_grid_path)) %>%
  as.data.frame()
country_grid$year <- as.character(country_grid$year)
country_grid$nuts0_id <- as.character(country_grid$nuts0_id)

if (!all(c("faostat_name", "globiom_region") %in% names(country_grid))) {
  country_grid <- merge(
    country_grid,
    as.data.frame(country_lookup[, .(nuts0_id, faostat_name, globiom_region)]),
    by = "nuts0_id", all.x = TRUE
  )
}

country_grid <- country_grid %>%
  dplyr::filter(year %in% as.character(RUN_YEARS)) %>%
  dplyr::arrange(dplyr::desc(as.integer(year)), nuts0_id)

if (exists("CROPLAND_COUNTRIES") && !is.null(CROPLAND_COUNTRIES) && length(CROPLAND_COUNTRIES) > 0L) {
  unknown_c <- setdiff(CROPLAND_COUNTRIES, unique(country_grid$nuts0_id))
  if (length(unknown_c) > 0L) {
    stop("[03_load_shared] Unknown CROPLAND_COUNTRIES codes: ", paste(unknown_c, collapse = ", "))
  }
  country_grid <- country_grid %>% dplyr::filter(nuts0_id %in% CROPLAND_COUNTRIES)
}

if (nrow(country_grid) == 0L) {
  stop("[03_load_shared] Country grid is empty after filtering RUN_YEARS / CROPLAND_COUNTRIES.")
}

use_unified_spatial_map <- (exists("master_spatial_map_pq_path") && file.exists(master_spatial_map_pq_path)) ||
                           (exists("master_spatial_map_rds_path") && file.exists(master_spatial_map_rds_path))

master_grid_1km <- NULL
epic_mapping_all <- NULL
simu_shp_all <- NULL

if (isTRUE(use_unified_spatial_map)) {
  master_grid_1km <- load_master_spatial_mapping(
    path_pq      = master_spatial_map_pq_path,
    path_rds     = master_spatial_map_rds_path,
    nuts0_filter = unique(country_grid$nuts0_id),
    cols         = c(
      "grid_id", "cell_1km_id", "inspire_1km_id", "eea_1km_id", "pnt_id",
      "x_laea_m", "y_laea_m", "x", "y",
      "nuts0_id", "nuts1_id", "nuts2_id", "nuts3_id", "capri_nuts_id",
      "epic_simu_id", "epic_simu_id_imputed", "epic_simu_imputed",
      "globiom_5arcmin_id", "globiom_simu_id", "globiom_luid", "globiom_country",
      "globiom_colrow30", "globiom_altitude", "globiom_slope", "globiom_soil", "globiom_aez",
      "terra_globiom"
    )
  )
  data.table::setindex(master_grid_1km, nuts0_id)
  message(sprintf("  [03_load_shared] Loaded unified 1 km master mapping: %s cells across %d NUTS0 countries",
                  format(nrow(master_grid_1km), big.mark = ","),
                  data.table::uniqueN(master_grid_1km$nuts0_id)))
} else {
  check_file_hydrated(epic_map_path, check_magic = TRUE)
  check_file_hydrated(simu_shp_path, check_magic = FALSE)
  if (exists("manifest_fallbacks", inherits = TRUE)) {
    manifest_fallbacks[[length(manifest_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "03_load_shared", nuts0_id = "EU", year = paste(RUN_YEARS, collapse = ","),
      kind = "legacy_eea_shapefile_fallback",
      requested = master_spatial_map_pq_path,
      used = paste(epic_map_path, simu_shp_path, sep = "; "),
      affected_share = 1.0,
      reason = "Unified master spatial mapping absent; fell back to legacy EEA/EUEPIC/5arcmin shapefiles"
    )
  }

  epic_shp <- readRDS(epic_map_path)
  coords <- sf::st_coordinates(epic_shp)
  simu_vec <- if ("simu_id" %in% names(epic_shp)) epic_shp$simu_id else epic_shp$SimUID

  ## EPIC points can be off 1 km cell centres by up to 0.5 m -> snap cleanly to EPSG:3035 cell origin
  epic_mapping_all <- data.table::data.table(
    simu_id  = as.integer(simu_vec),
    x_laea_m = round((coords[, 1] - 500) / 1000) * 1000,
    y_laea_m = round((coords[, 2] - 500) / 1000) * 1000
  )
  epic_mapping_all <- unique(epic_mapping_all, by = c("x_laea_m", "y_laea_m"))

  simu_shp_all <- sf::read_sf(simu_shp_path)
  simu_col <- intersect(c("simu_id", "simuID", "SimUID"), names(simu_shp_all))[1L]
  if (is.na(simu_col)) stop("[03_load_shared] No SimU ID column found in ", simu_shp_path)
  simu_shp_all <- dplyr::select(simu_shp_all, simu_id = dplyr::all_of(simu_col))
}

## Pre-load EPIC & legacy GLOBIOM tables once across all countries (avoids 28x redundant RDS reads)
shared_epic_yields    <- if (file.exists(epic_yields_path)) normalize_epic_tbl(epic_yields_path) else NULL
shared_epic_vars      <- if (file.exists(epic_vars_path)) normalize_epic_tbl(epic_vars_path) else NULL
shared_globiom_yields <- if (file.exists(globiom_yields_path)) normalize_epic_tbl(globiom_yields_path) else NULL
shared_globiom_vars   <- if (file.exists(globiom_vars_path)) normalize_epic_tbl(globiom_vars_path) else NULL
if (!is.null(master_grid_1km)) {
  req_simus <- unique(as.character(data.table::fifelse(
    !is.na(master_grid_1km$epic_simu_id),
    master_grid_1km$epic_simu_id,
    master_grid_1km$epic_simu_id_imputed
  )))
  if (!is.null(shared_epic_yields)) shared_epic_yields <- shared_epic_yields[simu_id %in% req_simus]
  if (!is.null(shared_epic_vars))   shared_epic_vars   <- shared_epic_vars[simu_id %in% req_simus]
  req_glob_simus <- unique(as.character(master_grid_1km$globiom_simu_id[!is.na(master_grid_1km$globiom_simu_id)]))
  if (!is.null(shared_globiom_yields)) shared_globiom_yields <- shared_globiom_yields[simu_id %in% req_glob_simus]
  if (!is.null(shared_globiom_vars))   shared_globiom_vars   <- shared_globiom_vars[simu_id %in% req_glob_simus]
  rm(req_simus, req_glob_simus)
}

## Pre-load static dictionaries & AQUASTAT CSV once across all country x year iterations
crop_mapping <- data.table::fread(crop_mapping_csv_path)
names(crop_mapping)[1L] <- "CAPRI"
crop_lookup <- load_lookup_csv(
  crop_lookup_csv,
  req_cols = c("crop_code", "crop_label", "crop_group", "epic_alias", "is_residual"),
  key_cols = "crop_code"
)
aquastat_crosswalk <- load_lookup_csv(
  aquastat_crosswalk_csv,
  req_cols = c("aquastat_item", "crop_code", "mapping_tier")
)
lum_crop_classes <- load_lookup_csv(
  lum_crop_classes_csv,
  req_cols = c("lum_class", "mgmt_class", "globiom_tech", "is_irrigated"),
  key_cols = "mgmt_class"
)
storm_prior_bands <- load_lookup_csv(
  storm_prior_bands_csv,
  req_cols = c("band_index", "capri_band_code"),
  key_cols = "band_index"
)
crop_crosswalk_epic <- load_lookup_csv(
  crop_crosswalk_epic_csv,
  req_cols = c("crop_code", "epic_proxy_code", "rationale")
)
cropland_layer_catalogue <- load_lookup_csv(
  cropland_layer_catalogue_csv,
  req_cols = c("layer_key", "source_col", "variable_type", "value_semantics", "unit", "datatype", "nodata", "overview_resampling")
)
check_file_hydrated(aquastat_irri_path, check_magic = FALSE)
shared_aquastat_irri <- utils::read.csv(aquastat_irri_path, stringsAsFactors = FALSE)
shared_aquastat_irri$Area <- normalize_faostat_area_names(shared_aquastat_irri$Area)
