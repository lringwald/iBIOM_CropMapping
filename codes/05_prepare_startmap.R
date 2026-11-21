##### CODE 05: prepare cropland start areas from 100 m LUM raster on unified 1 km EEA grid

curr_crop_pixels_100m <- NULL
want_100m_crop <- exists("OUTPUT_RESOLUTION", inherits = TRUE) && ("100m" %in% tolower(OUTPUT_RESOLUTION))

if (exists("curr_grid", inherits = TRUE) && !is.null(curr_grid) && nrow(curr_grid) > 0L) {
  lum_ext <- extract_country_lum_100m(
    lum_file         = lum_file,
    curr_grid_1km    = curr_grid,
    keep_lum_classes = lum_crop_map,
    lum_energy_file  = lum_energy_file,
    return_100m      = want_100m_crop
  )
  temp_lum <- lum_ext$agg_1km
  curr_crop_pixels_100m <- lum_ext$pixels_100m
  rm(lum_ext)

  crop_area <- temp_lum[
    , .(
      x_laea_m = x_laea_m[1L],
      y_laea_m = y_laea_m[1L],
      area_km2 = sum(area_km2)
    ),
    by = .(grid_id)
  ]
  crop_area <- merge(crop_area, curr_grid[, .(grid_id, nuts_id = nuts3_id, nuts2_id)], by = "grid_id", all.x = TRUE)
  temp_eea <- make_1km_polygons_sf(crop_area[, .(grid_id, x_laea_m, y_laea_m)])
} else {
  temp_eea <- sf::st_read(eea_grid_file, quiet = TRUE)
  id_col_sf <- intersect(c("grid_id", "CELLCODE", "EEA_1kmID"), names(temp_eea))[1L]
  if (is.na(id_col_sf)) stop("[05_prepare_startmap] No grid ID column in ", eea_grid_file)
  if (id_col_sf != "grid_id") names(temp_eea)[names(temp_eea) == id_col_sf] <- "grid_id"
  temp_eea <- dplyr::filter(temp_eea, grid_id %in% curr_eea_nuts$grid_id)

  eea_drop <- standardize_spatial_keys(sf::st_drop_geometry(temp_eea))
  eea_lookup <- unique(eea_drop[, .(grid_id = as.character(grid_id), x_laea_m = snap_1km_origin(x_laea_m), y_laea_m = snap_1km_origin(y_laea_m))], by = "grid_id")

  lum_ext <- extract_country_lum_100m(
    lum_file         = lum_file,
    curr_grid_1km    = eea_lookup,
    keep_lum_classes = lum_crop_map,
    lum_energy_file  = lum_energy_file,
    return_100m      = want_100m_crop
  )
  temp_lum <- lum_ext$agg_1km
  curr_crop_pixels_100m <- lum_ext$pixels_100m
  rm(lum_ext)

  crop_area <- temp_lum[
    , .(
      x_laea_m = x_laea_m[1L],
      y_laea_m = y_laea_m[1L],
      area_km2 = sum(area_km2)
    ),
    by = .(grid_id)
  ]
  crop_area <- merge(crop_area, eea_nuts[, .(grid_id, nuts_id)], by = "grid_id", all.x = TRUE)
}

assert_contract(
  crop_area, sprintf("05/%s_%s/crop_area", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "x_laea_m", "y_laea_m", "area_km2"),
  key_cols     = "grid_id",
  non_neg_cols = "area_km2"
)

unique_grid_ids <- unique(crop_area$grid_id)
