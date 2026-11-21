##### CODE 06: prepare cropland spatial priors from Storm CAPRI suitability raster

prior_rast <- terra::rast(prior_file)
if (all(c("grid_id", "x_laea_m", "y_laea_m") %in% names(crop_area))) {
  pts_dt <- unique(data.table::as.data.table(crop_area)[, .(grid_id, x_c = x_laea_m + 500, y_c = y_laea_m + 500)], by = "grid_id")
  extraction <- terra::extract(prior_rast, as.matrix(pts_dt[, .(x_c, y_c)]))
  extraction$grid_id <- pts_dt$grid_id
} else {
  pts <- sf::st_centroid(temp_eea)
  extraction <- terra::extract(prior_rast, terra::vect(pts))
  extraction$grid_id <- temp_eea$grid_id
}
extraction$ID <- NULL
extraction <- data.table::as.data.table(extraction)[grid_id %in% unique_grid_ids]

storm_bands <- load_lookup_csv(
  storm_prior_bands_csv,
  req_cols = c("band_index", "capri_band_code"),
  key_cols = "band_index"
)
band_names <- storm_bands[order(band_index)]$capri_band_code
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
save_priors[row_sum <= 0, OthAgr := 1]
save_priors[row_sum <= 0, row_sum := 1]
save_priors[, (num_cols) := lapply(.SD, function(x) x / row_sum), .SDcols = num_cols]
save_priors[, row_sum := NULL]

## Expected unadjusted area totals per crop for 08_prepare_targets.R zero-prior fallback check
targets_old <- merge(save_priors, weighting, by = "grid_id", all.x = TRUE)
num_tmp <- setdiff(names(targets_old), c("grid_id", "weight"))
targets_old[, (num_tmp) := lapply(.SD, function(x) x * weight), .SDcols = num_tmp]
col_sums_temp <- targets_old[, lapply(.SD, sum, na.rm = TRUE), .SDcols = num_tmp]
