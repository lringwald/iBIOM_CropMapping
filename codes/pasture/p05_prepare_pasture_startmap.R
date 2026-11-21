##### PASTURE p05: prepare pasture/grassland start areas from 100 m LUM raster on 1 km EEA grid

library(terra)
library(data.table)

lum_rast <- terra::rast(lum_file)
country_ext <- terra::ext(
  min(curr_grid$x_laea_m) - 1000,
  max(curr_grid$x_laea_m) + 2000,
  min(curr_grid$y_laea_m) - 1000,
  max(curr_grid$y_laea_m) + 2000
)
lum_crop <- terra::crop(lum_rast, country_ext)

lum_vals <- terra::values(lum_crop, mat = FALSE)
lum_xy   <- terra::xyFromCell(lum_crop, seq_len(terra::ncell(lum_crop)))

aux_idx <- which(!is.na(lum_vals) & lum_vals %in% c(26L, 4012L, 4013L, 40000L))
unmanaged_grass_ha     <- 0
heterogeneous_grass_ha <- 0
leftover_grass_ha      <- 0
if (length(aux_idx) > 0L) {
  aux_dt <- data.table(
    x_laea_m  = floor(lum_xy[aux_idx, 1] / 1000) * 1000,
    y_laea_m  = floor(lum_xy[aux_idx, 2] / 1000) * 1000,
    lum_class = as.integer(lum_vals[aux_idx])
  )[curr_grid[, .(x_laea_m, y_laea_m)], on = .(x_laea_m, y_laea_m), nomatch = 0L]
  unmanaged_grass_ha     <- as.numeric(aux_dt[lum_class == 26L, .N])
  heterogeneous_grass_ha <- as.numeric(aux_dt[lum_class %in% c(4012L, 4013L), .N])
  leftover_grass_ha      <- as.numeric(aux_dt[lum_class == 40000L, .N])
  rm(aux_dt)
}
rm(aux_idx)

if (exists("curr_lum_source", inherits = TRUE)) {
  curr_lum_source$unmanaged_grass_ha     <- unmanaged_grass_ha
  curr_lum_source$heterogeneous_grass_ha <- heterogeneous_grass_ha
  curr_lum_source$leftover_grass_ha      <- leftover_grass_ha
}

keep_idx <- which(!is.na(lum_vals) & lum_vals %in% lum_grass_map)
if (length(keep_idx) == 0L) {
  stop(sprintf("[p05] Zero 100 m grassland pixels found for %s %s in LUM classes (%s).",
               curr_nuts0, curr_year, paste(lum_grass_map, collapse = ",")))
}

lum_dt <- data.table(
  x_laea_m  = floor(lum_xy[keep_idx, 1] / 1000) * 1000,
  y_laea_m  = floor(lum_xy[keep_idx, 2] / 1000) * 1000,
  lum_class = as.integer(lum_vals[keep_idx])
)
rm(lum_rast, lum_crop, lum_vals, lum_xy, keep_idx)

lum_dt <- lum_dt[
  curr_grid[, .(grid_id, x_laea_m, y_laea_m, simu_id, nuts2_id)],
  on = .(x_laea_m, y_laea_m),
  nomatch = 0L
]

temp_pasture <- lum_dt[, .(
  area_ha  = as.numeric(.N),
  area_km2 = .N * 0.01
), by = .(grid_id, x_laea_m, y_laea_m, simu_id, nuts2_id, lum_class)]
rm(lum_dt)

assert_contract(
  temp_pasture, sprintf("p05/%s_%s/temp_pasture", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "x_laea_m", "y_laea_m", "simu_id", "nuts2_id", "lum_class", "area_ha", "area_km2"),
  key_cols     = c("grid_id", "lum_class"),
  non_neg_cols = c("area_ha", "area_km2")
)
if (any(temp_pasture[, .(tot = sum(area_ha)), by = grid_id]$tot > 100 + 1e-6)) {
  stop(sprintf("[p05] Cell pasture area exceeds 100 ha physical capacity in %s.", curr_nuts0))
}

start_area_ha  <- sum(temp_pasture$area_ha)
start_area_km2 <- sum(temp_pasture$area_km2)
curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
  "p05_startmap", curr_nuts0, curr_year, "pasture_area_ha", "ha",
  start_area_ha, start_area_ha,
  sprintf("LUM classes %s (%d cells); excluded aux ha: G12_26=%.0f, C1C2_4012_4013=%.0f, leftover_40000=%.0f; file=%s",
          paste(range(lum_grass_map), collapse = "-"), uniqueN(temp_pasture$grid_id),
          unmanaged_grass_ha, heterogeneous_grass_ha, leftover_grass_ha, basename(lum_file))
)
message(sprintf("  [p05] Start map: %.1f ha (%.2f km^2) across %d cells x LUM rows.",
                start_area_ha, start_area_km2, nrow(temp_pasture)))
