##### CODE 10: irrigation matching — binned irrigated-area likelihood (Bonn layer)

curr_irri_path <- if (exists("resolve_irri_raster", mode = "function")) {
  resolve_irri_raster(curr_year, input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
} else {
  irri_raster_path
}
if (isTRUE(attr(curr_irri_path, "year_fallback")) && exists("curr_fallbacks", inherits = TRUE)) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "10_irri_matching", nuts0_id = curr_nuts0, year = curr_year,
    kind = "irrigation_raster_year_fallback",
    requested = sprintf("Total_IR_A_%s.tif", as.character(attr(curr_irri_path, "requested_year"))),
    used = basename(curr_irri_path),
    affected_share = NA_real_,
    reason = "Exact year Bonn irrigation raster unavailable; using fallback year"
  )
}
irri_src <- if (exists(".stage_local_lum_cache", mode = "function")) .stage_local_lum_cache(curr_irri_path) else curr_irri_path
irri_rast <- read_geo_raster(irri_src, expected_crs = "EPSG:3035", expected_res = NULL, label = "Bonn_irrigation")

## Extract raster values using cell centroids for aligned 1x1 km grids
if (all(c("grid_id", "x_laea_m", "y_laea_m") %in% names(crop_area)) && nrow(crop_area) > 0L) {
  pts_dt <- unique(data.table::as.data.table(crop_area)[, .(grid_id, x_c = x_laea_m + 500, y_c = y_laea_m + 500)], by = "grid_id")
  ext_ir <- terra::ext(min(crop_area$x_laea_m) - 2000, max(crop_area$x_laea_m) + 3000,
                       min(crop_area$y_laea_m) - 2000, max(crop_area$y_laea_m) + 3000)
  irri_crop <- terra::crop(irri_rast, ext_ir)
  temp_irri <- terra::extract(irri_crop, as.matrix(pts_dt[, .(x_c, y_c)]))
  temp_irri$grid_id <- pts_dt$grid_id
  rm(irri_crop, pts_dt)
} else {
  pts <- sf::st_centroid(temp_eea)
  irri_crop <- terra::crop(irri_rast, terra::ext(temp_eea))
  temp_irri <- terra::extract(irri_crop, terra::vect(pts))
  temp_irri$grid_id <- temp_eea$grid_id
  rm(irri_crop, pts)
}
rm(irri_rast)
temp_irri$ID <- NULL
temp_irri <- data.table::as.data.table(temp_irri)
val_col <- setdiff(names(temp_irri), "grid_id")[1L]
data.table::setnames(temp_irri, val_col, "irri_cell_ha")
temp_irri <- temp_irri[grid_id %in% unique_grid_ids]

## Binned likelihood classes from irrigated area per 1 km2 cell (0-100 ha)
temp_irri <- temp_irri[!is.na(irri_cell_ha) & irri_cell_ha > 0]
temp_irri[, ir_class := paste0("Class_", pmin(ceiling(pmin(irri_cell_ha, 100) / 10), 10L))]

classes <- paste0("Class_", 10:1)
if (nrow(temp_irri) > 0L) {
  temp_irri <- data.table::dcast(
    data.table::copy(temp_irri)[, irri_share := irri_cell_ha / 100],
    grid_id ~ ir_class,
    value.var = "irri_share",
    fill = 0
  )
} else {
  temp_irri <- data.table::data.table(grid_id = character())
}
for (cl in setdiff(classes, names(temp_irri))) temp_irri[, (cl) := numeric()]

temp_irri[, Class_rest := pmax(0, 1 - rowSums(.SD, na.rm = TRUE)), .SDcols = classes]

aa_ir <- data.table::as.data.table(area_alloc)[crop_code != "OthAgr"]
irri_res <- merge(aa_ir, temp_irri, by = "grid_id", all = FALSE)
classes <- c(classes, "Class_rest")

if (nrow(irri_res) > 0L) {
  ti_dt <- if (!is.null(targets_irri) && nrow(targets_irri) > 0L) {
    data.table::as.data.table(targets_irri)[
      , .(target_irri_km2 = sum(as.numeric(target_irri_km2), na.rm = TRUE)),
      by = .(crop_code = as.character(crop_code))
    ]
  } else {
    data.table::data.table(crop_code = character(), target_irri_km2 = numeric())
  }
  targ_vec <- stats::setNames(ti_dt$target_irri_km2, ti_dt$crop_code)
  irri_res[, irrigated := {
    k <- as.character(.BY$crop_code)
    tgt <- if (k %in% names(targ_vec)) targ_vec[[k]] else 0
    if (length(tgt) == 0L || !is.finite(tgt)) tgt <- 0
    remaining <- tgt
    alloc_vec <- numeric(.N)
    if (remaining > 0) {
      for (cl in classes) {
        if (!cl %in% names(.SD)) next
        w <- area_km2 * .SD[[cl]]
        w[is.na(w)] <- 0
        avail <- sum(w)
        if (avail <= 0) next
        if (remaining >= avail) {
          alloc_vec <- alloc_vec + w
          remaining <- remaining - avail
        } else {
          alloc_vec <- alloc_vec + w * (remaining / avail)
          remaining <- 0
          break
        }
      }
    }
    alloc_vec
  }, by = crop_code]

  result_irri <- dplyr::as_tibble(
    irri_res[, .(irri_area_km2 = sum(irrigated)), by = .(crop_code, grid_id)]
  )

  class_cols <- grep("^Class_", names(irri_res), value = TRUE)
  irri_res[, cell_max_irri := area_km2 * rowSums(.SD, na.rm = TRUE), .SDcols = class_cols]
  max_irri <- dplyr::as_tibble(
    irri_res[, .(max_irri_km2 = sum(cell_max_irri, na.rm = TRUE)), by = crop_code]
  )
} else {
  pos_irri_tgt <- if (!is.null(targets_irri) && nrow(targets_irri) > 0L) sum(as.numeric(targets_irri$target_irri_km2), na.rm = TRUE) else 0
  if (pos_irri_tgt > 0) {
    warning(sprintf("[10_irri_matching] Zero spatial overlap with Bonn irrigation raster despite positive AQUASTAT targets (%.2f km2).",
                    pos_irri_tgt))
    if (exists("curr_fallbacks", inherits = TRUE)) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "10_irri_matching", nuts0_id = curr_nuts0, year = curr_year,
        kind = "irrigation_zero_overlap",
        requested = sprintf("%.2f km2 irrigated area", pos_irri_tgt),
        used = "0 km2 (zero overlap)",
        affected_share = 1.0,
        reason = "No allocated cropland cells overlapped positive Bonn irrigation pixels"
      )
    }
  }
  result_irri <- dplyr::tibble(crop_code = character(), grid_id = character(), irri_area_km2 = numeric())
  max_irri <- dplyr::tibble(crop_code = setdiff(unique(area_alloc$crop_code), "OthAgr"), max_irri_km2 = 0)
}

overview_irri <- max_irri %>%
  dplyr::left_join(targets_irri %>% dplyr::select(crop_code, target_irri_km2), by = "crop_code") %>%
  dplyr::left_join(
    result_irri %>%
      dplyr::group_by(crop_code) %>%
      dplyr::summarise(actual_irri_km2 = sum(irri_area_km2, na.rm = TRUE), .groups = "drop"),
    by = "crop_code"
  )
suppressWarnings(rm(irri_res, temp_irri, aa_ir))
