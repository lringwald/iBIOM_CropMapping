##### CODE 11: production matching via uniform yield scaling & area/ordering checks

## 1. Build crop x management (LUM) area table from 100 m rainfed share + M5.ir irrigated share
lum_rf_map <- data.table::as.data.table(lum_crop_classes)[
  !is.na(lum_class),
  .(lum_class = as.integer(lum_class), mgmt_class = as.character(mgmt_class))
]

tl_dt <- data.table::copy(data.table::as.data.table(temp_lum))
tl_dt[, `:=`(grid_id = as.character(grid_id), lum_class = as.integer(lum_class))]
tl_dt[, share := area_km2 / sum(area_km2), by = grid_id]

aa_dt <- data.table::as.data.table(area_alloc)[
  crop_code != "OthAgr",
  .(grid_id = as.character(grid_id), crop_code = as.character(crop_code), area_km2 = as.numeric(area_km2))
]

if (nrow(aa_dt) > 0L) {
  crop_areas_lum <- merge(tl_dt[, .(grid_id, lum_class, share)], aa_dt, by = "grid_id", all = TRUE, allow.cartesian = TRUE)
  crop_areas_lum <- crop_areas_lum[!is.na(crop_code)]
  crop_areas_lum[, area_km2 := share * area_km2]
  crop_areas_lum <- merge(crop_areas_lum, lum_rf_map, by = "lum_class", all.x = TRUE)
  if (anyNA(crop_areas_lum$mgmt_class)) {
    bad_lc <- unique(crop_areas_lum$lum_class[is.na(crop_areas_lum$mgmt_class)])
    stop(sprintf("[11_production_matching] Unmapped LUM cropland class(es): %s", paste(bad_lc, collapse = ", ")))
  }
  crop_areas_lum <- crop_areas_lum[, .(grid_id, mgmt_class, crop_code, area_km2)]

  if (exists("result_irri", inherits = TRUE) && !is.null(result_irri) && nrow(result_irri) > 0L) {
    ir_dt <- data.table::as.data.table(result_irri)[
      , .(grid_id = as.character(grid_id), crop_code = as.character(crop_code), irri_area_km2 = as.numeric(irri_area_km2))
    ]
    crop_areas_lum <- merge(crop_areas_lum, ir_dt, by = c("grid_id", "crop_code"), all.x = TRUE)
  } else {
    crop_areas_lum[, irri_area_km2 := 0]
  }
  crop_areas_lum[is.na(irri_area_km2), irri_area_km2 := 0]
  crop_areas_lum[, total_crop_area := sum(area_km2), by = .(grid_id, crop_code)]
  crop_areas_lum[, irri_area_km2 := pmin(irri_area_km2, total_crop_area)]
  crop_areas_lum[, irri_frac := data.table::fifelse(total_crop_area > 0, irri_area_km2 / total_crop_area, 0)]
  crop_areas_lum[, area_km2 := area_km2 * (1 - irri_frac)]

  crop_areas_ir <- unique(
    crop_areas_lum[irri_area_km2 > 0, .(grid_id, crop_code, area_km2 = irri_area_km2)],
    by = c("grid_id", "crop_code")
  )
  if (nrow(crop_areas_ir) > 0L) crop_areas_ir[, mgmt_class := "M5.ir"]

  crop_areas_lum <- data.table::rbindlist(list(
    crop_areas_lum[, .(grid_id, mgmt_class, crop_code, area_km2)],
    if (nrow(crop_areas_ir) > 0L) crop_areas_ir[, .(grid_id, mgmt_class, crop_code, area_km2)] else NULL
  ), use.names = TRUE)
} else {
  crop_areas_ir  <- data.table::data.table()
  crop_areas_lum <- data.table::data.table(
    grid_id = character(), mgmt_class = character(), crop_code = character(), area_km2 = numeric()
  )
}

## 2. Join yields & additional per-ha variables and compute crop yield shifter
fy_dt <- data.table::as.data.table(final_yields)
crop_areas_with_yld <- merge(crop_areas_lum, fy_dt, by = c("grid_id", "mgmt_class", "crop_code"), all.x = TRUE)

if (nrow(crop_areas_with_yld) > 0L) {
  miss_y <- is.na(crop_areas_with_yld$yield_t_ha) & !is.na(crop_areas_with_yld$area_km2)
  if (any(miss_y) && nrow(fy_dt) > 0L) {
    imp_cols <- intersect(c("yield_t_ha", extra_vars), names(fy_dt))
    mean_cm <- fy_dt[
      !is.na(yield_t_ha),
      lapply(.SD, mean, na.rm = TRUE),
      by = .(crop_code, mgmt_class),
      .SDcols = imp_cols
    ]
    mean_c <- fy_dt[
      !is.na(yield_t_ha),
      lapply(.SD, mean, na.rm = TRUE),
      by = crop_code,
      .SDcols = imp_cols
    ]
    for (v in imp_cols) {
      data.table::set(mean_cm, which(is.nan(mean_cm[[v]])), v, NA_real_)
      data.table::set(mean_c,  which(is.nan(mean_c[[v]])),  v, NA_real_)
    }
    data.table::setnames(mean_cm, imp_cols, paste0(".cm_", imp_cols))
    data.table::setnames(mean_c,  imp_cols, paste0(".c_",  imp_cols))

    crop_areas_with_yld <- merge(crop_areas_with_yld, mean_cm, by = c("crop_code", "mgmt_class"), all.x = TRUE)
    crop_areas_with_yld <- merge(crop_areas_with_yld, mean_c,  by = "crop_code", all.x = TRUE)
    for (v in imp_cols) {
      crop_areas_with_yld[miss_y, (v) := data.table::fcoalesce(get(v), get(paste0(".cm_", v)), get(paste0(".c_", v)))]
      crop_areas_with_yld[, c(paste0(".cm_", v), paste0(".c_", v)) := NULL]
    }

    ## Re-enforce non-decreasing M1.rf..M5.ir yield ordering on affected (grid_id, crop_code) pairs
    imp_pairs <- unique(crop_areas_with_yld[miss_y, .(grid_id, crop_code)])
    mgmt_order <- c("M1.rf", "M2.rf", "M3.rf", "M4.rf", "M5.rf", "M5.ir")
    crop_areas_with_yld[, .mgmt_rank := match(mgmt_class, mgmt_order)]
    data.table::setorder(crop_areas_with_yld, grid_id, crop_code, .mgmt_rank)
    crop_areas_with_yld[
      imp_pairs,
      on = .(grid_id, crop_code),
      yield_t_ha := {
        ok <- is.finite(yield_t_ha) & !is.na(.mgmt_rank)
        if (any(ok)) {
          y <- yield_t_ha
          y[ok] <- cummax(y[ok])
          y
        } else {
          yield_t_ha
        }
      },
      by = .EACHI
    ]
    crop_areas_with_yld[, .mgmt_rank := NULL]

    imp_km2 <- sum(crop_areas_with_yld$area_km2[miss_y], na.rm = TRUE)
    tot_km2 <- sum(crop_areas_with_yld$area_km2, na.rm = TRUE)
    message(sprintf("  [11_production_matching] Imputed missing EPIC/GLOBIOM yield on %d rows (%.4f km2) from country x crop x mgmt means.",
                    sum(miss_y), imp_km2))
    if (exists("curr_fallbacks", inherits = TRUE)) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage          = "11_production_matching",
        nuts0_id       = curr_nuts0,
        year           = curr_year,
        kind           = "cropland_missing_cell_yield_imputed",
        requested      = "100% cell x crop x mgmt yield coverage in final_yields",
        used           = sprintf("%d rows (%.4f km2) imputed via country x crop x mgmt mean", sum(miss_y), imp_km2),
        affected_share = if (tot_km2 > 0) imp_km2 / tot_km2 else 0,
        reason         = "Allocated cropland cell x mgmt absent from final_yields; imputed to preserve strict area closure"
      )
    }
  }
}

current_prod_by_crop <- crop_areas_with_yld[
  , .(
    alloc_area_km2 = sum(area_km2, na.rm = TRUE),
    current_prod_t = sum(area_km2 * 100 * yield_t_ha, na.rm = TRUE)
  ),
  by = crop_code
]
target_prod_t <- data.table::as.data.table(targets_prod)[
  , .(crop_code = as.character(crop_code), target_prod_t = as.numeric(target_prod_kt) * 1000)
]
yield_adj_factors_dt <- merge(current_prod_by_crop, target_prod_t, by = "crop_code", all.x = TRUE)
bad_prod_match <- yield_adj_factors_dt[alloc_area_km2 > 0 & (is.na(target_prod_t) | (target_prod_t > 0 & current_prod_t <= 0))]
if (nrow(bad_prod_match) > 0L) {
  stop(sprintf("[11_production_matching] Cannot reconcile production for %s (%s): crop(s) %s have positive area but missing target_prod_t or zero baseline production.",
               curr_nuts0, curr_year, paste(bad_prod_match$crop_code, collapse = ", ")))
}
yield_adj_factors_dt[, adj_factor := data.table::fifelse(current_prod_t > 0, target_prod_t / current_prod_t, 1)]
yield_adj_factors_dt <- yield_adj_factors_dt[, .(crop_code, adj_factor)]
yield_adj_factors    <- dplyr::as_tibble(yield_adj_factors_dt)

message("  Yield adjustment factors:")
for (i in seq_len(nrow(yield_adj_factors_dt))) {
  message(sprintf("    %s : %.4f", yield_adj_factors_dt$crop_code[i], yield_adj_factors_dt$adj_factor[i]))
}

## 3. Apply yield shifter to yield_t_ha & scale_vars (soc_t_c_ha stays unscaled)
final_alloc <- merge(crop_areas_with_yld, yield_adj_factors_dt, by = "crop_code", all.x = TRUE)
sc_cols <- intersect(c("yield_t_ha", scale_vars), names(final_alloc))
for (sc in sc_cols) {
  final_alloc[!is.na(adj_factor), (sc) := get(sc) * adj_factor]
}
final_alloc[, adj_factor := NULL]

oth_dt <- data.table::as.data.table(other_agri_res)[, .(
  grid_id    = as.character(grid_id),
  mgmt_class = "OthAgr",
  crop_code  = "OthAgr",
  area_km2   = as.numeric(oth_agr_km2),
  yield_t_ha = NA_real_
)]
final_alloc <- data.table::rbindlist(list(final_alloc, oth_dt), use.names = TRUE, fill = TRUE)
final_alloc[, `:=`(
  area_ha  = area_km2 * 100,
  nuts0_id = curr_nuts0,
  year     = curr_year
)]
rm(tl_dt, aa_dt, crop_areas_ir, crop_areas_with_yld, fy_dt, oth_dt, current_prod_by_crop, target_prod_t, yield_adj_factors_dt)

## 4. Mandatory conservation & monotonicity assertions
check_area_balance(final_alloc, crop_area)
yield_violations <- test_yield_ordering(final_alloc[!is.na(area_km2) & !is.na(yield_t_ha)])
if (nrow(yield_violations) > 0L) {
  stop(sprintf("[11_production_matching] Yield ordering invariant violated on %d (grid_id x crop_code) row(s) in %s (%s).",
               nrow(yield_violations), curr_nuts0, curr_year))
}

## 5. Country x crop diagnostics summary
final_areas <- final_alloc[crop_code != "OthAgr" & !is.na(area_km2), .(final_area_km2 = sum(area_km2, na.rm = TRUE)), by = crop_code] %>%
  dplyr::as_tibble() %>%
  dplyr::left_join(targets_area, by = "crop_code") %>%
  dplyr::mutate(area_diff_km2 = final_area_km2 - target_area_km2)

final_prod <- final_alloc[crop_code != "OthAgr" & !is.na(area_km2), .(final_prod_kt = sum(area_km2 * 100 * yield_t_ha / 1000, na.rm = TRUE)), by = crop_code] %>%
  dplyr::as_tibble() %>%
  dplyr::left_join(targets_prod, by = "crop_code") %>%
  dplyr::mutate(prod_diff_kt = final_prod_kt - target_prod_kt)

failed_crops <- unique(yield_violations$crop_code)
crop_status <- dplyr::tibble(crop_code = unique(final_alloc$crop_code)) %>%
  dplyr::filter(crop_code != "OthAgr") %>%
  dplyr::mutate(yield_ordering_status = ifelse(crop_code %in% failed_crops, "failed", "passed"))

final_vars <- final_alloc[crop_code != "OthAgr" & !is.na(area_km2)] %>%
  dplyr::as_tibble() %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(
    dplyr::across(dplyr::any_of(extra_vars), ~ stats::weighted.mean(.x, area_km2, na.rm = TRUE), .names = "{.col}_mean"),
    .groups = "drop"
  )

crop_summary <- final_areas %>%
  dplyr::left_join(final_prod, by = "crop_code") %>%
  dplyr::left_join(final_vars, by = "crop_code") %>%
  dplyr::left_join(yield_adj_factors, by = "crop_code") %>%
  dplyr::left_join(crop_status, by = "crop_code") %>%
  dplyr::mutate(nuts0_id = curr_nuts0, year = curr_year)

alloc_crop_km2_c <- sum(final_alloc[crop_code != "OthAgr"]$area_km2, na.rm = TRUE)
sum_crop_km2_c   <- sum(crop_summary$final_area_km2, na.rm = TRUE)
if (abs(alloc_crop_km2_c - sum_crop_km2_c) > 1e-6 * max(1, sum_crop_km2_c)) {
  stop(sprintf("[11_production_matching] Area mismatch in %s %s: final_alloc=%.6f vs crop_summary=%.6f km2",
               curr_nuts0, curr_year, alloc_crop_km2_c, sum_crop_km2_c))
}
