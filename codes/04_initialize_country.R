##### CODE 04: initialize country x year inputs and authoritative dictionaries

curr_year  <- as.character(country_grid$year[JOB])
curr_nuts0 <- as.character(country_grid$nuts0_id[JOB])
c_row <- country_lookup[nuts0_id == curr_nuts0]
if (nrow(c_row) != 1L) stop("[04_initialize_country] Unmapped nuts0_id: ", curr_nuts0)
country_label   <- c_row$country_label[1L]
faostat_country <- c_row$faostat_name[1L]
globiom_region  <- c_row$globiom_region[1L]

## Identify current year prior raster (match strictly by year)
prior_candidates <- sort(list.files(prior_dir, full.names = TRUE))
prior_candidates <- prior_candidates[!grepl("\\.(ovr|qml|aux|xml|yaml|json)$", prior_candidates)]
prior_file <- prior_candidates[grepl(curr_year, basename(prior_candidates))]
if (length(prior_file) != 1L) {
  stop(sprintf("[04_initialize_country] Expected 1 prior raster for year %s in %s, found %d.",
               curr_year, prior_dir, length(prior_file)))
}

## Resolve 100 m LUM raster (prefers hosted iBIOM_Explorer COG via resolve_lum_raster)
lum_resolved <- resolve_lum_raster(curr_year, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = FALSE)
if (nzchar(lum_resolved) && file.exists(lum_resolved)) {
  lum_file <- lum_resolved
} else {
  lum_cands <- sort(list.files(lum_dir_resolved, full.names = TRUE))
  lum_cands <- lum_cands[grepl(curr_year, basename(lum_cands)) & !grepl("\\.(ovr|qml|aux|xml|yaml|json)$", lum_cands)]
  if (length(lum_cands) == 0L) stop("[04_initialize_country] Missing LUM raster for year ", curr_year)
  lum_file <- lum_cands[1L]
}
check_file_hydrated(lum_file, check_magic = TRUE)

if (grepl("^ibiom_LUM_europe_100m_", basename(lum_file))) {
  lum_energy_file <- lum_file
} else {
  e_cands <- sort(list.files(lum_energy_dir, full.names = TRUE))
  e_cands <- e_cands[grepl(curr_year, basename(e_cands)) & !grepl("\\.(ovr|qml|aux|xml|yaml|json)$", e_cands)]
  lum_energy_file <- if (length(e_cands) > 0L) e_cands[1L] else ""
}

## Slice country 1 km grid from unified master mapping (fallback to legacy shapefile if absent)
curr_grid     <- NULL
eea_grid_file <- NULL
if (exists("master_grid_1km", inherits = TRUE) && !is.null(master_grid_1km)) {
  curr_grid <- master_grid_1km[nuts0_id == curr_nuts0]
  curr_eea_nuts <- curr_grid[, .(grid_id, nuts_id = nuts3_id, nuts2_id)]
} else {
  eea_dirs <- sort(list.files(eea_dir, full.names = TRUE))
  eea_dir_match <- eea_dirs[grepl(faostat_country, basename(eea_dirs), fixed = TRUE)]
  if (length(eea_dir_match) == 0L && faostat_country != country_label) {
    eea_dir_match <- eea_dirs[grepl(country_label, basename(eea_dirs), fixed = TRUE)]
  }
  if (length(eea_dir_match) != 1L) {
    stop(sprintf("[04_initialize_country] Could not uniquely locate EEA folder for %s (%s) in %s",
                 curr_nuts0, faostat_country, eea_dir))
  }
  eea_shps <- list.files(eea_dir_match, pattern = "[.]shp$", full.names = TRUE)
  if (length(eea_shps) == 0L) stop("[04_initialize_country] No .shp file in ", eea_dir_match)
  eea_grid_file <- eea_shps[1L]

  eea_nuts <- standardize_spatial_keys(data.table::fread(eea_nuts_map_path))
  curr_eea_nuts <- eea_nuts[substr(nuts_id, 1L, nchar(curr_nuts0)) == curr_nuts0]
}

## Load authoritative dictionaries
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
