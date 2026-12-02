##### PASTURE p05: prepare pasture/grassland start areas from 100 m LUM raster on unified 1 km EEA grid

library(terra)
library(data.table)

curr_pasture_pixels_100m <- NULL
skip_zero_pasture <- FALSE
want_100m_past <- exists("OUTPUT_RESOLUTION", inherits = TRUE) && ("100m" %in% tolower(OUTPUT_RESOLUTION))

lum_ext <- extract_country_lum_100m(
  lum_file         = lum_file,
  curr_grid_1km    = curr_grid,
  keep_lum_classes = lum_grass_map,
  aux_lum_classes  = c(26L, 4012L, 4013L, 40000L),
  return_100m      = want_100m_past
)

unmanaged_grass_ha     <- as.numeric(lum_ext$aux_counts[["26"]])
heterogeneous_grass_ha <- as.numeric(lum_ext$aux_counts[["4012"]]) + as.numeric(lum_ext$aux_counts[["4013"]])
leftover_grass_ha      <- as.numeric(lum_ext$aux_counts[["40000"]])

if (exists("curr_lum_source", inherits = TRUE)) {
  curr_lum_source$unmanaged_grass_ha     <- unmanaged_grass_ha
  curr_lum_source$heterogeneous_grass_ha <- heterogeneous_grass_ha
  curr_lum_source$leftover_grass_ha      <- leftover_grass_ha
}

if (nrow(lum_ext$agg_1km) == 0L) {
  skip_zero_pasture <- TRUE
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "p05_startmap", nuts0_id = curr_nuts0, year = curr_year,
    kind = "excluded_country_zero_pasture_lum",
    requested = paste(lum_grass_map, collapse = ","), used = "skipped",
    affected_share = 1.0,
    reason = sprintf(
      "Zero 100 m managed grassland pixels in LUM classes (%s) in %s (aux ha: G12_26=%.0f, C1C2_4012_4013=%.0f, leftover_40000=%.0f)",
      paste(range(lum_grass_map), collapse = "-"), basename(lum_file),
      unmanaged_grass_ha, heterogeneous_grass_ha, leftover_grass_ha
    )
  )
  message(sprintf(
    "  [p05] SKIPPING %s (%s): 0 managed pasture pixels in LUM (%s) — logged in manifest fallbacks.",
    curr_nuts0, curr_year, paste(range(lum_grass_map), collapse = "-")
  ))
  rm(lum_ext)
} else {
  temp_pasture <- merge(
    lum_ext$agg_1km,
    curr_grid[, .(grid_id, simu_id, nuts2_id)],
    by = "grid_id",
    all.x = TRUE
  )
  curr_pasture_pixels_100m <- lum_ext$pixels_100m
  rm(lum_ext)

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
}
