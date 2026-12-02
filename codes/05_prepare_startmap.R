##### CODE 05: prepare cropland start areas from 100 m LUM raster on unified 1 km EEA grid

curr_crop_pixels_100m <- NULL
skip_zero_cropland <- FALSE
want_100m_crop <- exists("OUTPUT_RESOLUTION", inherits = TRUE) && ("100m" %in% tolower(OUTPUT_RESOLUTION))

if (exists("curr_grid", inherits = TRUE) && !is.null(curr_grid) && nrow(curr_grid) > 0L) {
  grid_lookup <- curr_grid
  nuts_join_dt <- curr_grid[, .(grid_id, nuts_id = nuts3_id, nuts2_id)]
  temp_eea <- NULL
} else {
  temp_eea <- sf::st_read(eea_grid_file, quiet = TRUE)
  if (is.na(sf::st_crs(temp_eea)) || sf::st_crs(temp_eea) != sf::st_crs(3035)) {
    stop(sprintf("[05_prepare_startmap] Expected EPSG:3035 in %s", eea_grid_file), call. = FALSE)
  }
  id_col_sf <- intersect(c("grid_id", "CELLCODE", "EEA_1kmID"), names(temp_eea))[1L]
  if (is.na(id_col_sf)) stop("[05_prepare_startmap] No grid ID column in ", eea_grid_file)
  if (id_col_sf != "grid_id") names(temp_eea)[names(temp_eea) == id_col_sf] <- "grid_id"
  temp_eea <- dplyr::filter(temp_eea, grid_id %in% curr_eea_nuts$grid_id)

  eea_drop <- standardize_spatial_keys(sf::st_drop_geometry(temp_eea))
  grid_lookup <- unique(eea_drop[, .(grid_id = as.character(grid_id), x_laea_m = snap_1km_origin(x_laea_m), y_laea_m = snap_1km_origin(y_laea_m))], by = "grid_id")
  nuts_join_dt <- eea_nuts[, .(grid_id, nuts_id)]
}

lum_ext <- extract_country_lum_100m(
  lum_file         = lum_file,
  curr_grid_1km    = grid_lookup,
  keep_lum_classes = lum_crop_map,
  lum_energy_file  = lum_energy_file,
  return_100m      = want_100m_crop
)
temp_lum <- lum_ext$agg_1km
curr_crop_pixels_100m <- lum_ext$pixels_100m
rm(lum_ext)

if (nrow(temp_lum) == 0L) {
  skip_zero_cropland <- TRUE
  if (exists("curr_fallbacks", inherits = TRUE)) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "05_startmap", nuts0_id = curr_nuts0, year = curr_year,
      kind = "excluded_country_zero_cropland_lum",
      requested = paste(lum_crop_map, collapse = ","), used = "skipped",
      affected_share = 1.0,
      reason = "Zero 100 m managed cropland pixels in LUM"
    )
  }
  message(sprintf("  [05] SKIPPING %s (%s): 0 managed cropland pixels in LUM (%s).",
                  curr_nuts0, curr_year, paste(range(lum_crop_map), collapse = "-")))
} else {
  crop_area <- temp_lum[
    , .(
      x_laea_m = x_laea_m[1L],
      y_laea_m = y_laea_m[1L],
      area_km2 = sum(area_km2)
    ),
    by = .(grid_id)
  ]
  crop_area <- merge(crop_area, nuts_join_dt, by = "grid_id", all.x = TRUE)
}

if (!isTRUE(skip_zero_cropland)) {
  assert_contract(
    crop_area, sprintf("05/%s_%s/crop_area", curr_nuts0, curr_year),
    req_cols     = c("grid_id", "x_laea_m", "y_laea_m", "area_km2"),
    key_cols     = "grid_id",
    non_neg_cols = "area_km2"
  )

  unique_grid_ids <- unique(crop_area$grid_id)
}
