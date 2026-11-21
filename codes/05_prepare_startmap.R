##### CODE 05: prepare cropland start areas from 100 m LUM raster on 1 km EEA grid

temp_eea <- standardize_spatial_keys_sf <- sf::st_read(eea_grid_file, quiet = TRUE)
id_col_sf <- intersect(c("grid_id", "CELLCODE", "EEA_1kmID"), names(temp_eea))[1L]
if (is.na(id_col_sf)) stop("[05_prepare_startmap] No grid ID column in ", eea_grid_file)
if (id_col_sf != "grid_id") names(temp_eea)[names(temp_eea) == id_col_sf] <- "grid_id"
temp_eea <- dplyr::filter(temp_eea, grid_id %in% curr_eea_nuts$grid_id)

lum_rast <- terra::rast(lum_file)
lum_rast <- terra::crop(lum_rast, terra::ext(temp_eea))

## Overlay energy-level classification only when lum_energy_file points to a separate raster
if (length(lum_energy_file) > 0L && nzchar(lum_energy_file[1L]) &&
    !identical(lum_file[1L], lum_energy_file[1L]) && file.exists(lum_energy_file[1L])) {
  lum_energy_rast <- terra::rast(lum_energy_file)
  lum_energy_rast <- terra::crop(lum_energy_rast, terra::ext(temp_eea))
  terra::values(lum_rast) <- terra::values(lum_energy_rast)
  rm(lum_energy_rast)
}

lum_vals <- terra::values(lum_rast, mat = FALSE)
lum_xy   <- terra::xyFromCell(lum_rast, seq_len(terra::ncell(lum_rast)))

lum_dt <- data.table::data.table(
  x_laea_m  = floor(lum_xy[, 1] / 1000) * 1000,
  y_laea_m  = floor(lum_xy[, 2] / 1000) * 1000,
  lum_class = as.integer(lum_vals)
)
rm(lum_vals, lum_xy, lum_rast)

eea_drop <- standardize_spatial_keys(sf::st_drop_geometry(temp_eea))
eea_lookup <- eea_drop[, .(grid_id, x_laea_m, y_laea_m)]

lum_dt <- lum_dt[eea_lookup, on = .(x_laea_m, y_laea_m), nomatch = 0L]
lum_dt <- lum_dt[!is.na(lum_class)]

temp_lum <- lum_dt[
  lum_class %in% lum_crop_map,
  .(area_km2 = .N * 0.01),
  by = .(grid_id, x_laea_m, y_laea_m, lum_class)
]

crop_area <- temp_lum[
  , .(
    x_laea_m = x_laea_m[1L],
    y_laea_m = y_laea_m[1L],
    area_km2 = sum(area_km2)
  ),
  by = .(grid_id)
]
crop_area <- merge(crop_area, eea_nuts[, .(grid_id, nuts_id)], by = "grid_id", all.x = TRUE)
assert_contract(
  crop_area, sprintf("05/%s_%s/crop_area", curr_nuts0, curr_year),
  req_cols = c("grid_id", "x_laea_m", "y_laea_m", "area_km2"),
  key_cols = "grid_id",
  non_neg_cols = "area_km2"
)

unique_grid_ids <- unique(crop_area$grid_id)
