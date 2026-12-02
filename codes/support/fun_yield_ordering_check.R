##### SUPPORT: Yield ordering check function
##### Verifies that for each grid_id x crop_code, yields decrease monotonically from M5.rf down to M1.rf

test_yield_ordering <- function(alloc_df) {
  dt <- standardize_crop_columns(standardize_spatial_keys(alloc_df))
  req <- c("grid_id", "crop_code", "mgmt_class", "yield_t_ha")
  assert_contract(dt, "test_yield_ordering", req_cols = req, allow_empty = TRUE)

  test_data <- unique(dt[crop_code != "OthAgr" & !is.na(yield_t_ha),
                         .(grid_id, crop_code, mgmt_class, yield_t_ha)])
  lum_cols <- c("M6.rf", "M5.rf", "M4.rf", "M3.rf", "M2.rf", "M1.rf")
  test_data <- test_data[mgmt_class %in% lum_cols]

  if (nrow(test_data) == 0L) {
    message("  ✔ Yield ordering test PASSED (0 rainfed rows to check).")
    return(invisible(data.frame()))
  }

  wide_dt <- data.table::dcast(
    test_data,
    grid_id + crop_code ~ mgmt_class,
    value.var = "yield_t_ha",
    fun.aggregate = mean
  )
  for (col in lum_cols) {
    if (!col %in% names(wide_dt)) wide_dt[, (col) := NA_real_]
  }
  data.table::setcolorder(wide_dt, c("grid_id", "crop_code", lum_cols))

  yield_matrix <- as.matrix(wide_dt[, ..lum_cols])
  running_min  <- rep(Inf, nrow(yield_matrix))
  is_valid     <- rep(TRUE, nrow(yield_matrix))
  for (j in seq_len(ncol(yield_matrix))) {
    col_v <- yield_matrix[, j]
    has_v <- is.finite(col_v)
    is_valid[has_v & (col_v > running_min + 1e-9)] <- FALSE
    running_min[has_v] <- pmin(running_min[has_v], col_v[has_v])
  }

  violations <- as.data.frame(wide_dt[!is_valid])
  if (nrow(violations) == 0L) {
    message("  ✔ Yield ordering test PASSED: yield(M5) >= ... >= yield(M1) holds for all pixels.")
  } else {
    warning(sprintf("  ✘ Yield ordering test: %d violation(s) detected.", nrow(violations)))
    print(head(violations, 10))
  }
  invisible(violations)
}
