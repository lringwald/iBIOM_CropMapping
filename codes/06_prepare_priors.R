##### CODE 06: prepare cropland spatial priors from Storm CAPRI suitability raster

prior_src <- if (exists(".stage_local_lum_cache", mode = "function")) .stage_local_lum_cache(prior_file) else prior_file
prior_rast <- read_geo_raster(prior_src, expected_crs = "EPSG:3035", expected_res = NULL, label = "Storm_CAPRI_priors")
if (all(c("grid_id", "x_laea_m", "y_laea_m") %in% names(crop_area))) {
  pts_dt <- unique(data.table::as.data.table(crop_area)[, .(grid_id, x_c = x_laea_m + 500, y_c = y_laea_m + 500)], by = "grid_id")
  ext_bb <- terra::ext(min(pts_dt$x_c) - 2000, max(pts_dt$x_c) + 2000,
                       min(pts_dt$y_c) - 2000, max(pts_dt$y_c) + 2000)
  prior_crop <- terra::crop(prior_rast, ext_bb)
  extraction <- terra::extract(prior_crop, as.matrix(pts_dt[, .(x_c, y_c)]))
  extraction$grid_id <- pts_dt$grid_id
  rm(prior_crop)
} else {
  pts <- sf::st_centroid(temp_eea)
  prior_crop <- terra::crop(prior_rast, terra::ext(temp_eea))
  extraction <- terra::extract(prior_crop, terra::vect(pts))
  extraction$grid_id <- temp_eea$grid_id
  rm(prior_crop)
}
rm(prior_rast)
extraction$ID <- NULL
extraction <- data.table::as.data.table(extraction)[grid_id %in% unique_grid_ids]

storm_bands <- if (exists("storm_prior_bands", inherits = TRUE) && !is.null(storm_prior_bands)) {
  storm_prior_bands
} else {
  load_lookup_csv(
    storm_prior_bands_csv,
    req_cols = c("band_index", "capri_band_code"),
    key_cols = "band_index"
  )
}
band_names <- storm_bands[order(band_index)]$capri_band_code
n_ext_bands <- ncol(extraction) - 1L
if (n_ext_bands != length(band_names)) {
  stop(sprintf("[06_prepare_priors] Band count mismatch in %s: raster has %d band(s), dictionary has %d.",
               basename(prior_file), n_ext_bands, length(band_names)))
}
data.table::setnames(
  extraction,
  old = names(extraction)[seq_along(band_names)],
  new = band_names
)

ext_long <- data.table::melt(
  extraction,
  id.vars = "grid_id",
  variable.name = "capri_band_code",
  value.name = "value",
  variable.factor = FALSE
)
ext_long[, value := as.numeric(value) / 1000]

weighting <- ext_long[capri_band_code == "weight", .(grid_id, weight = value)]

band_to_crop <- unique(crop_mapping[!is.na(CAPRI) & !is.na(GLOBIOM), .(capri_band_code = CAPRI, crop_code = GLOBIOM)])
ext_long <- merge(ext_long, band_to_crop, by = "capri_band_code", all.x = TRUE, allow.cartesian = TRUE)
ext_long[, capri_band_code := NULL]
ext_long <- ext_long[!is.na(crop_code) & !is.na(value), .(value = sum(value)), by = .(grid_id, crop_code)]

save_priors <- data.table::dcast(
  ext_long,
  grid_id ~ crop_code,
  value.var = "value",
  fun.aggregate = sum,
  fill = 0
)

crop_cols_p <- setdiff(names(save_priors), "grid_id")
save_priors[, OthAgr := pmax(0, 1 - rowSums(.SD, na.rm = TRUE)), .SDcols = crop_cols_p]

num_cols <- setdiff(names(save_priors), "grid_id")
save_priors[, row_sum := rowSums(.SD), .SDcols = num_cols]
n_zero_pr <- sum(save_priors$row_sum <= 0, na.rm = TRUE)
if (n_zero_pr > 0L && exists("curr_fallbacks", inherits = TRUE)) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "06_prepare_priors", nuts0_id = curr_nuts0, year = curr_year,
    kind = "storm_prior_zero_row_fallback",
    requested = "positive Storm CAPRI prior across modeled crops",
    used = sprintf("%d cells assigned OthAgr=1.0", n_zero_pr),
    affected_share = n_zero_pr / max(1L, nrow(save_priors)),
    reason = "1 km cropland cells had zero/NA sum across Storm prior raster bands"
  )
}
save_priors[row_sum <= 0, OthAgr := 1]
save_priors[row_sum <= 0, row_sum := 1]
save_priors[, (num_cols) := lapply(.SD, function(x) x / row_sum), .SDcols = num_cols]
save_priors[, row_sum := NULL]

## Expected unadjusted area totals per crop for 08_prepare_targets.R zero-prior fallback check
targets_old <- merge(save_priors, weighting, by = "grid_id", all.x = TRUE)
num_tmp <- setdiff(names(targets_old), c("grid_id", "weight"))
targets_old[, (num_tmp) := lapply(.SD, function(x) x * weight), .SDcols = num_tmp]
col_sums_temp <- targets_old[, lapply(.SD, sum, na.rm = TRUE), .SDcols = num_tmp]
