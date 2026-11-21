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
  message(sprintf("  [03_load_shared] Loaded unified 1 km master mapping: %s cells across %d NUTS0 countries",
                  format(nrow(master_grid_1km), big.mark = ","),
                  data.table::uniqueN(master_grid_1km$nuts0_id)))
} else {
  check_file_hydrated(epic_map_path, check_magic = TRUE)
  check_file_hydrated(simu_shp_path, check_magic = FALSE)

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
