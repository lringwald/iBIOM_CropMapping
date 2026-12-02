##### CODE 09: cropland area target matching via cascadecore::downscale()

ensure_cascade_engine()

## 1. Aggregate starting cropland area by cell (map to solver boundary ns)
dt_start <- data.table::as.data.table(crop_area)[
  , .(value = sum(as.numeric(area_km2), na.rm = TRUE)),
  by = .(ns = as.character(grid_id))
]
tot_area   <- sum(dt_start$value)
tot_target <- sum(targets_area$target_area_km2, na.rm = TRUE)

## 2. Safeguard infeasible global target sum (OthAgr < 0)
tot_target_orig <- tot_target
if (tot_area < tot_target && tot_target > 0) {
  warning("Problem with total area OthAgr smaller than 0! Scaling crop area targets proportionally to total cropland area.")
  if (exists("curr_fallbacks", inherits = TRUE)) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "09_area_matching", nuts0_id = curr_nuts0, year = curr_year,
      kind = "target_area_rescaled_to_lum_cap",
      requested = sprintf("%.2f km2", tot_target_orig),
      used = sprintf("%.2f km2", tot_area),
      affected_share = (tot_target_orig - tot_area) / tot_target_orig,
      reason = "Sum of crop targets exceeded total LUM cropland area"
    )
  }
  targets_area$target_area_km2 <- targets_area$target_area_km2 * (tot_area / tot_target)
  tot_target <- sum(targets_area$target_area_km2, na.rm = TRUE)
}
if (tot_target > tot_area && tot_target > 0) {
  targets_area$target_area_km2 <- targets_area$target_area_km2 * (tot_area / tot_target) * (1 - 1e-12)
  tot_target <- sum(targets_area$target_area_km2, na.rm = TRUE)
}

ds_targets <- data.frame(
  year            = rep(as.character(curr_year), nrow(targets_area)),
  crop_code       = as.character(targets_area$crop_code),
  target_area_km2 = as.numeric(targets_area$target_area_km2),
  stringsAsFactors = FALSE
)

active_targets <- ds_targets[ds_targets$target_area_km2 > 0, , drop = FALSE]
zero_crops     <- setdiff(ds_targets$crop_code, active_targets$crop_code)

active_start_areas <- dt_start[value > 0, .(ns, from_class = "OthAgr", value)]
zero_area_ns       <- dt_start[value <= 0, ns]

prior_kl_div <- NA_real_

## 3. Run cascadecore::downscale() over active targets and positive-area cells
if (nrow(active_targets) > 0L && nrow(active_start_areas) > 0L) {
  active_crops  <- as.character(active_targets$crop_code)
  prior_classes <- c(active_crops, "OthAgr")

  priors_wide <- data.table::copy(data.table::as.data.table(save_priors))
  data.table::setnames(priors_wide, "grid_id", "ns")
  priors_wide[, ns := as.character(ns)]
  keep_prior_cols <- intersect(names(priors_wide), prior_classes)

  if (length(keep_prior_cols) > 0L) {
    priors_long <- data.table::melt(
      priors_wide[ns %in% active_start_areas$ns, c("ns", keep_prior_cols), with = FALSE],
      id.vars = "ns",
      variable.name = "to_class",
      value.name = "value",
      variable.factor = FALSE
    )
    priors_long[, value := as.numeric(value)]
    priors_long[is.na(value) | value < 0, value := 0]
    priors_long <- priors_long[, .(value = sum(value)), by = .(ns, to_class)]
  } else {
    priors_long <- data.table::data.table(ns = character(), to_class = character(), value = numeric())
  }

  grid_priors <- data.table::CJ(ns = active_start_areas$ns, to_class = prior_classes, sorted = FALSE)
  grid_priors <- priors_long[grid_priors, on = .(ns, to_class)]
  grid_priors[is.na(value) | value < 0, value := 0]
  grid_priors[, row_sum := sum(value), by = ns]
  grid_priors[row_sum <= 0 & to_class == "OthAgr", value := 1]

  for (crop_nm in active_crops) {
    if (sum(grid_priors[to_class == crop_nm, value]) <= 0) {
      warning(sprintf(
        "[09_area_matching] Active crop '%s' has zero prior everywhere; assigning uniform prior 1e-6.",
        crop_nm
      ))
      if (exists("curr_fallbacks", inherits = TRUE)) {
        curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
          stage = "09_area_matching", nuts0_id = curr_nuts0, year = curr_year,
          kind = "zero_prior_uniform_fallback",
          requested = crop_nm, used = "uniform 1e-6 prior",
          affected_share = 1.0,
          reason = "Active crop had zero spatial prior across country"
        )
      }
      grid_priors[to_class == crop_nm, value := 1e-6]
    }
  }

  grid_priors[, row_sum := sum(value), by = ns]
  grid_priors[row_sum > 0, value := value / row_sum]
  grid_priors[row_sum <= 0, value := ifelse(to_class == "OthAgr", 1, 0)]
  grid_priors[, row_sum := NULL]

  cc_targets <- data.table::data.table(
    times      = as.character(curr_year),
    from_class = "OthAgr",
    to_class   = active_crops,
    value      = as.numeric(active_targets$target_area_km2)
  )

  ## Pass only crop priors to cascadecore; OthAgr residual emerges automatically
  ds_priors <- grid_priors[to_class %in% active_crops, .(ns, from_class = "OthAgr", to_class, value)]

  ds_fit <- cascadecore::downscale(
    targets     = cc_targets,
    start_areas = active_start_areas,
    xmat        = NULL,
    betas       = NULL,
    priors      = ds_priors,
    options     = cascadecore::downscale_control(max_diff = 1e-12, max_eval = 1000L)
  )

  out_dt <- data.table::as.data.table(ds_fit$out_res)[
    , .(
      grid_id   = as.character(ns),
      crop_code = as.character(to_class),
      area_km2  = as.numeric(value)
    )
  ]
} else {
  grid_priors <- NULL
  ds_fit <- list(out_res = data.table::data.table(), out_diagnostic = data.table::data.table(), out_solver = list())
  out_dt <- active_start_areas[, .(grid_id = ns, crop_code = "OthAgr", area_km2 = value)]
}

## 4. Validate numerical integrity and restore zero-area / zero-target entries
if (nrow(out_dt) > 0L) {
  if (anyNA(out_dt$area_km2)) stop("[09_area_matching] Downscaling output contains NA values.")
  min_val <- min(out_dt$area_km2)
  if (min_val < -1e-6) stop(sprintf("[09_area_matching] Downscaling output contains negative value %.6g.", min_val))
  out_dt[area_km2 < 0, area_km2 := 0]
}

if (length(zero_area_ns) > 0L) {
  zero_area_rows <- data.table::data.table(grid_id = zero_area_ns, crop_code = "OthAgr", area_km2 = 0)
  out_dt <- data.table::rbindlist(list(out_dt, zero_area_rows), use.names = TRUE)
}

if (length(zero_crops) > 0L && nrow(dt_start) > 0L) {
  zero_crop_rows <- data.table::CJ(grid_id = dt_start$ns, crop_code = zero_crops, sorted = FALSE)
  zero_crop_rows[, area_km2 := 0]
  out_dt <- data.table::rbindlist(list(out_dt, zero_crop_rows), use.names = TRUE)
}

## 5. Canonical downstream contracts (area_alloc, area_alloc_result, other_agri_res)
area_alloc <- out_dt[, .(area_km2 = sum(area_km2)), by = .(grid_id, crop_code)]
area_alloc_result <- data.table::dcast(
  area_alloc,
  grid_id ~ crop_code,
  value.var = "area_km2",
  fun.aggregate = sum,
  fill = 0
)
if (!"OthAgr" %in% names(area_alloc_result)) area_alloc_result[, OthAgr := 0]

other_agri_res <- area_alloc_result[, .(grid_id, oth_agr_km2 = as.numeric(OthAgr))]

## Prior adherence diagnostic (weighted KL divergence D_r across active cells & priors)
if (!is.null(grid_priors) && nrow(active_start_areas) > 0L) {
  p_wide <- data.table::dcast(grid_priors, ns ~ to_class, value.var = "value", fill = 0)
  a_wide <- merge(
    p_wide[, .(ns)],
    area_alloc_result[, c("grid_id", setdiff(names(p_wide), "ns")), with = FALSE],
    by.x = "ns", by.y = "grid_id", all.x = TRUE
  )
  cls_kl <- setdiff(names(p_wide), "ns")
  a_mat  <- as.matrix(a_wide[, ..cls_kl])
  a_mat[is.na(a_mat)] <- 0
  p_mat  <- as.matrix(p_wide[, ..cls_kl])
  w_dt   <- active_start_areas[p_wide[, .(ns)], on = "ns"]
  prior_kl_div <- compute_kl_divergence(a_mat, p_mat, w_dt$value)
}

## 6. Post-solve conservation verification
cell_check <- merge(
  dt_start[, .(grid_id = ns, start_area = value)],
  area_alloc[, .(alloc_area = sum(area_km2)), by = grid_id],
  by = "grid_id",
  all = TRUE
)
cell_check[is.na(start_area), start_area := 0]
cell_check[is.na(alloc_area), alloc_area := 0]
max_cell_err <- if (nrow(cell_check) > 0L) max(abs(cell_check$alloc_area - cell_check$start_area)) else 0
if (max_cell_err > 1e-6) {
  stop(sprintf("[09_area_matching] Per-cell area conservation failed (max diff = %.3e km2).", max_cell_err))
}

max_target_rel_err <- 0
if (nrow(active_targets) > 0L) {
  alloc_sums <- area_alloc[, .(alloc = sum(area_km2)), by = crop_code]
  targ_dt    <- data.table::data.table(crop_code = active_targets$crop_code, target = active_targets$target_area_km2)
  targ_chk   <- merge(targ_dt, alloc_sums, by = "crop_code", all.x = TRUE)
  targ_chk[is.na(alloc), alloc := 0]
  targ_chk[, abs_err := abs(alloc - target)]
  targ_chk[, tol := pmax(1e-6, 1e-4 * target)]
  targ_chk[, rel_err := abs_err / pmax(target, 1e-12)]
  max_target_rel_err <- max(targ_chk$rel_err)
  bad_t <- targ_chk[abs_err > tol]
  if (nrow(bad_t) > 0L) {
    stop(sprintf(
      "[09_area_matching] Crop target conservation failed for %d crop(s), worst=%s (abs=%.3e, rel=%.3e).",
      nrow(bad_t), bad_t$crop_code[1L], bad_t$abs_err[1L], bad_t$rel_err[1L]
    ))
  }
}

message(sprintf(
  "  [09_area_matching] engine=cascadecore::downscale | cells=%d | active_crops=%d | max_target_rel_err=%.3e | max_cell_err=%.3e km2 | D_KL=%.4f",
  nrow(dt_start), nrow(active_targets), max_target_rel_err, max_cell_err,
  if (is.na(prior_kl_div)) NA_real_ else prior_kl_div
))
