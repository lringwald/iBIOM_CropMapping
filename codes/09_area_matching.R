##### CODE 09: area target matching via cascadecore::downscale()

#### Author: Michael Wögerer (refactored to cascadecore)

if (!exists("ensure_cascade_engine", mode = "function")) {
  source("./codes/support/fun_pasture_contracts.R")
}
ensure_cascade_engine()

## 1. Aggregate starting cropland area by cell
dt_start <- data.table::as.data.table(crop.area)[
  , .(value = sum(as.numeric(total_area), na.rm = TRUE)),
  by = .(ns = as.character(CELLCODE))
]
tot.area <- sum(dt_start$value)
tot.target <- sum(targets.area$value, na.rm = TRUE)

## 2. Safeguard infeasible global target sum (OthAgr < 0)
if (tot.area < tot.target && tot.target > 0) {
  warning("Problem with total area OtherAgri smaller than 0! Scaling crop area targets proportionally to total cropland area.")
  targets.area$value <- targets.area$value * (tot.area / tot.target)
  tot.target <- sum(targets.area$value, na.rm = TRUE)
}
if (tot.target > tot.area && tot.target > 0) {
  targets.area$value <- targets.area$value * (tot.area / tot.target) * (1 - 1e-12)
  tot.target <- sum(targets.area$value, na.rm = TRUE)
}

## Legacy compatibility objects kept for codes/11_production_matching.R
ds.start.areas <- as.data.frame(dt_start[, .(ns, value)], stringsAsFactors = FALSE)
ds.targets <- data.frame(
  times = as.character(curr.year),
  lu.to = as.character(targets.area$GLOBIOM),
  value = as.numeric(targets.area$value),
  stringsAsFactors = FALSE
)

active_targets <- ds.targets[ds.targets$value > 0, , drop = FALSE]
zero_crops <- setdiff(ds.targets$lu.to, active_targets$lu.to)

active_start_areas <- dt_start[value > 0, .(ns, from_class = "OthAgr", value)]
zero_area_ns <- dt_start[value <= 0, ns]

## 3. Run cascadecore::downscale() over active targets and positive-area cells
if (nrow(active_targets) > 0L && nrow(active_start_areas) > 0L) {
  active_crops <- as.character(active_targets$lu.to)
  prior_classes <- c(active_crops, "OthAgr")

  ## Melt wide save.priors to long format covering (active crops, OthAgr)
  priors_wide <- data.table::as.data.table(save.priors)
  if ("CELLCODE" %in% names(priors_wide) && !"ns" %in% names(priors_wide)) {
    priors_wide <- data.table::copy(priors_wide)
    data.table::setnames(priors_wide, "CELLCODE", "ns")
  }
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
    priors_long <- data.table::data.table(
      ns = character(), to_class = character(), value = numeric()
    )
  }

  ## Complete full (ns x prior_classes) grid so missing cells default cleanly
  grid_priors <- data.table::CJ(
    ns = active_start_areas$ns,
    to_class = prior_classes,
    sorted = FALSE
  )
  grid_priors <- priors_long[grid_priors, on = .(ns, to_class)]
  grid_priors[is.na(value) | value < 0, value := 0]
  ## Cells with no entries in save.priors get OthAgr = 1, crop priors = 0
  grid_priors[, row_sum := sum(value), by = ns]
  grid_priors[row_sum <= 0 & to_class == "OthAgr", value := 1]

  ## Ensure every active crop target has positive prior support
  for (crop_nm in active_crops) {
    if (sum(grid_priors[to_class == crop_nm, value]) <= 0) {
      warning(sprintf(
        "[09_area_matching] Active crop '%s' has zero prior everywhere; assigning uniform prior 1e-6.",
        crop_nm
      ))
      grid_priors[to_class == crop_nm, value := 1e-6]
    }
  }

  ## Safe row normalization (never 0/0 = NaN)
  grid_priors[, row_sum := sum(value), by = ns]
  grid_priors[row_sum > 0, value := value / row_sum]
  grid_priors[row_sum <= 0, value := ifelse(to_class == "OthAgr", 1, 0)]
  grid_priors[, row_sum := NULL]

  cc_targets <- data.table::data.table(
    times = as.character(curr.year),
    from_class = "OthAgr",
    to_class = active_crops,
    value = as.numeric(active_targets$value)
  )

  ## Pass only crop priors to cascadecore; OthAgr residual emerges automatically
  ds.priors <- grid_priors[to_class %in% active_crops, .(ns, from_class = "OthAgr", to_class, value)]

  test <- cascadecore::downscale(
    targets = cc_targets,
    start_areas = active_start_areas,
    xmat = NULL,
    betas = NULL,
    priors = ds.priors,
    options = cascadecore::downscale_control(
      max_diff = 1e-12,
      max_eval = 1000L
    )
  )

  out_dt <- data.table::as.data.table(test$out_res)[
    , .(
      ns = as.character(ns),
      lu.to = as.character(to_class),
      value = as.numeric(value)
    )
  ]
} else {
  ds.priors <- data.table::data.table(
    ns = character(), from_class = character(), to_class = character(), value = numeric()
  )
  test <- list(
    out_res = data.table::data.table(),
    out_diagnostic = data.table::data.table(),
    out_solver = list()
  )
  out_dt <- active_start_areas[, .(ns, lu.to = "OthAgr", value)]
}

## 4. Validate numerical integrity and restore zero-area / zero-target entries
if (nrow(out_dt) > 0L) {
  if (anyNA(out_dt$value)) {
    stop("[09_area_matching] Downscaling output contains NA values.")
  }
  min_val <- min(out_dt$value)
  if (min_val < -1e-6) {
    stop(sprintf("[09_area_matching] Downscaling output contains negative value %.6g.", min_val))
  }
  out_dt[value < 0, value := 0]
}

if (length(zero_area_ns) > 0L) {
  zero_area_rows <- data.table::data.table(ns = zero_area_ns, lu.to = "OthAgr", value = 0)
  out_dt <- data.table::rbindlist(list(out_dt, zero_area_rows), use.names = TRUE)
}

if (length(zero_crops) > 0L && nrow(dt_start) > 0L) {
  zero_crop_rows <- data.table::CJ(ns = dt_start$ns, lu.to = zero_crops, sorted = FALSE)
  zero_crop_rows[, value := 0]
  out_dt <- data.table::rbindlist(list(out_dt, zero_crop_rows), use.names = TRUE)
}

## 5. Aggregate downstream contracts (result, result.table, other.agri.res, final.alloc, col_sums_DS)
result <- out_dt[, .(sum_value = sum(value)), by = .(ns, lu.to)]
result.table <- data.table::dcast(
  result,
  ns ~ lu.to,
  value.var = "sum_value",
  fun.aggregate = sum,
  fill = 0
)
if (!"OthAgr" %in% names(result.table)) {
  result.table[, OthAgr := 0]
}

other.agri.res <- as.data.frame(result.table[, .(ns, OthAgr)], stringsAsFactors = FALSE)

final.alloc <- data.frame(
  CELLCODE = as.character(other.agri.res$ns),
  LUM.class = "OthAgr",
  lu.to = "OthAgr",
  value = as.numeric(other.agri.res$OthAgr),
  stringsAsFactors = FALSE
)

num_cols_ds <- names(result.table)[vapply(result.table, is.numeric, logical(1))]
col_sums_DS <- result.table[, lapply(.SD, sum), .SDcols = num_cols_ds]

## 6. Post-solve conservation verification
cell_check <- merge(
  dt_start[, .(ns, start_area = value)],
  result[, .(alloc_area = sum(sum_value)), by = ns],
  by = "ns",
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
  alloc_sums <- result[, .(alloc = sum(sum_value)), by = lu.to]
  targ_dt <- data.table::data.table(lu.to = active_targets$lu.to, target = active_targets$value)
  targ_chk <- merge(targ_dt, alloc_sums, by = "lu.to", all.x = TRUE)
  targ_chk[is.na(alloc), alloc := 0]
  targ_chk[, abs_err := abs(alloc - target)]
  targ_chk[, tol := pmax(1e-6, 1e-4 * target)]
  targ_chk[, rel_err := abs_err / pmax(target, 1e-12)]
  max_target_rel_err <- max(targ_chk$rel_err)
  bad_t <- targ_chk[abs_err > tol]
  if (nrow(bad_t) > 0L) {
    stop(sprintf(
      "[09_area_matching] Crop target conservation failed for %d crop(s), worst=%s (abs=%.3e, rel=%.3e).",
      nrow(bad_t), bad_t$lu.to[1L], bad_t$abs_err[1L], bad_t$rel_err[1L]
    ))
  }
}

message(sprintf(
  "  [09_area_matching] engine=cascadecore::downscale | cells=%d | active_crops=%d | max_target_rel_err=%.3e | max_cell_err=%.3e km2",
  nrow(dt_start), nrow(active_targets), max_target_rel_err, max_cell_err
))
