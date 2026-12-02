##### SUPPORT: Area balance check function
##### Verifies that the final cropland allocation (all crops x management + OthAgr)
##### matches the LUM start cropland area in total and per 1 km cell without negative/NA rows.

check_area_balance <- function(alloc_df, start_area, tol = 1e-6) {
  a_dt <- standardize_spatial_keys(alloc_df)
  s_dt <- standardize_spatial_keys(start_area)

  a_col <- intersect(c("area_km2", "sum_value", "value"), names(a_dt))[1L]
  s_col <- intersect(c("area_km2", "total_area", "value"), names(s_dt))[1L]
  if (is.na(a_col) || is.na(s_col)) {
    stop("[check_area_balance] Could not resolve area column in alloc_df or start_area.")
  }

  if (anyNA(s_dt[[s_col]])) {
    stop(sprintf("[check_area_balance] start_area column '%s' contains %d NA value(s).", s_col, sum(is.na(s_dt[[s_col]]))))
  }
  if (anyNA(a_dt[[a_col]])) {
    stop(sprintf("[check_area_balance] alloc_df column '%s' contains %d NA value(s).", a_col, sum(is.na(a_dt[[a_col]]))))
  }

  start <- s_dt[, .(start = sum(as.numeric(get(s_col)))), by = grid_id]
  alloc <- a_dt[, .(alloc = sum(as.numeric(get(a_col)))), by = grid_id]

  cmp <- merge(start, alloc, by = "grid_id", all = TRUE)
  cmp[is.na(start), start := 0]
  cmp[is.na(alloc), alloc := 0]
  cmp[, diff := alloc - start]

  tot_start <- sum(cmp$start)
  tot_alloc <- sum(cmp$alloc)
  tot_diff  <- tot_alloc - tot_start
  n_cells   <- sum(abs(cmp$diff) > tol)
  n_neg     <- sum(as.numeric(a_dt[[a_col]]) < -tol, na.rm = TRUE)
  n_na      <- sum(is.na(a_dt[[a_col]]))

  message(sprintf(
    "  Area balance: start %.4f km2, allocated %.4f km2, diff %.2e km2 (max cell diff %.2e km2)",
    tot_start, tot_alloc, tot_diff, max(abs(cmp$diff))
  ))

  problems <- c(
    if (abs(tot_diff) > tol) sprintf("total differs by %.4g km2", tot_diff),
    if (n_cells > 0L)        sprintf("%d of %d cells differ by more than %g km2", n_cells, nrow(cmp), tol),
    if (n_neg > 0L)          sprintf("%d negative area rows", n_neg),
    if (n_na > 0L)           sprintf("%d NA area rows", n_na)
  )

  if (length(problems) > 0L) {
    print(as.data.frame(head(cmp[order(-abs(diff))], 10)))
    stop("Area balance check FAILED: ", paste(problems, collapse = "; "))
  }

  message("  ✔ Area balance check PASSED.")
  invisible(cmp)
}
