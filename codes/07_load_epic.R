##### CODE 07: EPIC & legacy GLOBIOM matching — yields and additional variables per 1 km cell x mgmt x crop

## Map EPIC crop codes -> canonical GLOBIOM crop_code (combining authoritative crop_lookup + external mapping if present)
ep_parts <- list(
  crop_lookup[!is.na(crop_code) & crop_code != "OthAgr", .(epic_crop_code = as.character(crop_code), crop_code = as.character(crop_code))]
)
if ("epic_code" %in% names(crop_lookup)) {
  ep_parts[[length(ep_parts) + 1L]] <- crop_lookup[
    !is.na(epic_code) & nzchar(epic_code) & !is.na(crop_code) & crop_code != "OthAgr",
    .(epic_crop_code = as.character(epic_code), crop_code = as.character(crop_code))
  ]
}
if ("epic_alias" %in% names(crop_lookup)) {
  ep_parts[[length(ep_parts) + 1L]] <- crop_lookup[
    !is.na(epic_alias) & nzchar(epic_alias) & !is.na(crop_code),
    .(epic_crop_code = as.character(epic_alias), crop_code = as.character(crop_code))
  ]
}
if (exists("epic_crop_mapping_r_path", inherits = TRUE) && nzchar(epic_crop_mapping_r_path) && file.exists(epic_crop_mapping_r_path)) {
  map_env <- new.env(parent = baseenv())
  sys.source(epic_crop_mapping_r_path, envir = map_env)
  ep_ext <- data.table::as.data.table(map_env$eurostat_GLOBIOM_mapping)[
    , .(epic_crop_code = as.character(EPIC_abr), crop_code = as.character(GLOBIOM_abr))
  ]
  alias_dt <- crop_lookup[!is.na(epic_alias) & nzchar(epic_alias), .(epic_alias = as.character(epic_alias), canonical_code = as.character(crop_code))]
  for (k in seq_len(nrow(alias_dt))) {
    ep_ext[crop_code == alias_dt$epic_alias[k], crop_code := alias_dt$canonical_code[k]]
  }
  ep_parts[[length(ep_parts) + 1L]] <- ep_ext[!is.na(epic_crop_code) & !is.na(crop_code)]
}
ep_tbl <- unique(data.table::rbindlist(ep_parts, use.names = TRUE))
ep_tbl <- unique(ep_tbl[!is.na(epic_crop_code) & nzchar(epic_crop_code) & !is.na(crop_code)])

## 1 km cell -> EPIC SimUID mapping (unified master mapping or legacy shapefile fallback)
cg_active <- NULL
if (exists("curr_grid", inherits = TRUE) && !is.null(curr_grid) && nrow(curr_grid) > 0L) {
  cg_active <- if (exists("unique_grid_ids", inherits = TRUE) && length(unique_grid_ids) > 0L) {
    curr_grid[grid_id %in% unique_grid_ids]
  } else {
    curr_grid
  }
  epic_mapping <- unique(
    cg_active[, .(
      grid_id = as.character(grid_id),
      simu_id = as.character(data.table::fifelse(!is.na(epic_simu_id), epic_simu_id, epic_simu_id_imputed))
    )][!is.na(simu_id)],
    by = "grid_id"
  )
} else {
  eea_lookup <- unique(
    standardize_spatial_keys(sf::st_drop_geometry(temp_eea))[, .(grid_id, x_laea_m, y_laea_m)],
    by = "grid_id"
  )
  epic_mapping <- epic_mapping_all[
    eea_lookup,
    on = .(x_laea_m, y_laea_m),
    nomatch = 0L
  ][, .(grid_id = as.character(grid_id), simu_id = as.character(simu_id))]
}

## Load EPIC 1 km yields (reuse preloaded shared tables from stage 03 if available)
req_epic_simus <- unique(epic_mapping$simu_id)
yldg_data <- if (exists("shared_epic_yields", inherits = TRUE) && !is.null(shared_epic_yields)) {
  data.table::copy(shared_epic_yields[simu_id %in% req_epic_simus])
} else {
  normalize_epic_tbl(epic_yields_path)[simu_id %in% req_epic_simus]
}

final_yields_dt <- merge(
  epic_mapping,
  yldg_data[, .(simu_id, mgmt_class, epic_crop_code, yield_t_ha)],
  by = "simu_id",
  all = TRUE,
  allow.cartesian = TRUE
)
rm(yldg_data)

## Fill EEA cells whose SimU lacked direct EPIC rows using regional mean by mgmt_class x epic_crop_code
missing_rows <- unique(final_yields_dt[is.na(mgmt_class) & is.na(epic_crop_code), .(grid_id, simu_id)])
if (nrow(missing_rows) > 0L) {
  avg_yields <- final_yields_dt[
    !is.na(mgmt_class) & !is.na(epic_crop_code) & !is.na(yield_t_ha),
    .(yield_t_ha = mean(yield_t_ha, na.rm = TRUE)),
    by = .(mgmt_class, epic_crop_code)
  ]
  if (nrow(avg_yields) > 0L) {
    expanded_rows <- missing_rows[, as.list(avg_yields), by = .(grid_id, simu_id)]
    final_yields_dt <- data.table::rbindlist(
      list(
        final_yields_dt[!is.na(mgmt_class) & !is.na(epic_crop_code), .(grid_id, simu_id, mgmt_class, epic_crop_code, yield_t_ha)],
        expanded_rows[, .(grid_id, simu_id, mgmt_class, epic_crop_code, yield_t_ha)]
      ),
      use.names = TRUE
    )
    if (exists("curr_fallbacks", inherits = TRUE)) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "07_load_epic", nuts0_id = curr_nuts0, year = curr_year,
        kind = "epic_missing_simu_country_mean_imputed",
        requested = "exact EPIC SimUID yields per cell",
        used = sprintf("%d missing cell(s) filled from country mean", nrow(missing_rows)),
        affected_share = nrow(missing_rows) / max(1L, nrow(epic_mapping)),
        reason = "Cropland cell SimUID absent from EPIC_yields"
      )
    }
  } else {
    warning(sprintf("[07_load_epic] %s (%s): %d cell(s) lack EPIC SimUID yields and country mean is empty; dropping missing cells.",
                    curr_nuts0, curr_year, nrow(missing_rows)))
    final_yields_dt <- final_yields_dt[!is.na(mgmt_class) & !is.na(epic_crop_code)]
  }
}

final_yields_dt <- merge(final_yields_dt, ep_tbl, by = "epic_crop_code", all.x = TRUE, allow.cartesian = TRUE)
final_yields_dt <- final_yields_dt[
  !is.na(crop_code),
  .(yield_t_ha = mean(yield_t_ha, na.rm = TRUE)),
  by = .(grid_id, mgmt_class, crop_code)
]

## GLOBIOM SimUID mapping (unified master mapping or legacy 5-arcmin shapefile fallback)
if (!is.null(cg_active) && nrow(cg_active) > 0L) {
  simu_mapping <- unique(
    cg_active[
      terra_globiom == TRUE & !is.na(globiom_simu_id),
      .(grid_id = as.character(grid_id), simu_id = as.character(globiom_simu_id))
    ]
  )
} else {
  simu_shp <- suppressWarnings(sf::st_crop(simu_shp_all, terra::ext(temp_eea)))
  sf::st_crs(simu_shp) <- sf::st_crs(temp_eea)
  simu_mapping <- sf::st_join(simu_shp, temp_eea, left = FALSE) |>
    sf::st_drop_geometry() |>
    standardize_spatial_keys()
  simu_mapping <- unique(simu_mapping[, .(grid_id = as.character(grid_id), simu_id = as.character(simu_id))])
}

## Fallback yields for crops without EPIC coverage from legacy GLOBIOM table
new_yield_avail <- unique(final_yields_dt$crop_code)
old_yields_dt <- if (exists("shared_globiom_yields", inherits = TRUE) && !is.null(shared_globiom_yields)) {
  data.table::copy(shared_globiom_yields[!crop_code %in% new_yield_avail])
} else if (exists("globiom_yields_path", inherits = TRUE) && nzchar(globiom_yields_path) && file.exists(globiom_yields_path)) {
  normalize_epic_tbl(globiom_yields_path)[!crop_code %in% new_yield_avail]
} else {
  data.table::data.table()
}

if (nrow(old_yields_dt) > 0L && nrow(simu_mapping) > 0L) {
  old_joined <- merge(
    simu_mapping,
    old_yields_dt[, .(simu_id, mgmt_class, crop_code, yield_t_ha)],
    by = "simu_id",
    all.x = TRUE,
    allow.cartesian = TRUE
  )
  old_joined <- old_joined[
    !is.na(crop_code) & !is.na(mgmt_class) & !crop_code %in% new_yield_avail,
    .(yield_t_ha = mean(yield_t_ha, na.rm = TRUE)),
    by = .(grid_id, mgmt_class, crop_code)
  ]
  if (nrow(old_joined) > 0L) {
    final_yields_dt <- data.table::rbindlist(list(final_yields_dt, old_joined), use.names = TRUE)
    if (exists("curr_fallbacks", inherits = TRUE)) {
      legacy_crops <- sort(unique(old_joined$crop_code))
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "07_load_epic", nuts0_id = curr_nuts0, year = curr_year,
        kind = "globiom_legacy_yield_fallback",
        requested = "EPIC crop yields",
        used = sprintf("legacy GLOBIOM yields for %s", paste(legacy_crops, collapse = ",")),
        affected_share = length(legacy_crops) / max(1L, length(c(new_yield_avail, legacy_crops))),
        reason = "Non-EPIC crop yields populated from cropyieldsOLD_GLOBIOM"
      )
    }
  }
}
rm(old_yields_dt)
final_yields_dt <- stats::na.omit(final_yields_dt)
if (nrow(final_yields_dt) == 0L) {
  stop(sprintf("[07_load_epic] No EPIC or legacy GLOBIOM crop yields resolved for %s (%s).", curr_nuts0, curr_year))
}

## Vectorized forward-fill (M1.rf -> M5.ir), backward-fill (M5.ir -> M1.rf) & monotonicity guard
ordered_mgmt <- c("M1.rf", "M2.rf", "M3.rf", "M4.rf", "M5.rf", "M5.ir")
fy_wide <- data.table::dcast(final_yields_dt, grid_id + crop_code ~ mgmt_class, value.var = "yield_t_ha")
rm(final_yields_dt)
for (mc in ordered_mgmt) {
  if (!mc %in% names(fy_wide)) fy_wide[, (mc) := NA_real_]
}
fy_wide <- fy_wide[, c("grid_id", "crop_code", ordered_mgmt), with = FALSE]
na_mgmt_before <- sum(is.na(as.matrix(fy_wide[, ..ordered_mgmt])))
for (i in 2:length(ordered_mgmt)) {
  fy_wide[, (ordered_mgmt[i]) := data.table::fcoalesce(get(ordered_mgmt[i]), get(ordered_mgmt[i - 1L]))]
}
for (i in (length(ordered_mgmt) - 1L):1L) {
  fy_wide[, (ordered_mgmt[i]) := data.table::fcoalesce(get(ordered_mgmt[i]), get(ordered_mgmt[i + 1L]))]
}
na_mgmt_after <- sum(is.na(as.matrix(fy_wide[, ..ordered_mgmt])))
n_mgmt_interp <- na_mgmt_before - na_mgmt_after
if (n_mgmt_interp > 0L && exists("curr_fallbacks", inherits = TRUE)) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "07_load_epic", nuts0_id = curr_nuts0, year = curr_year,
    kind = "epic_mgmt_yield_interpolated",
    requested = "complete M1.rf..M5.ir yields",
    used = sprintf("%d management entries forward/backward filled", n_mgmt_interp),
    affected_share = n_mgmt_interp / max(1L, nrow(fy_wide) * length(ordered_mgmt)),
    reason = "Sparse M1.rf..M5.ir combinations filled across adjacent intensity classes"
  )
}
n_mono_clamped <- 0L
for (i in 2:length(ordered_mgmt)) {
  prev_v <- fy_wide[[ordered_mgmt[i - 1L]]]
  cur_v  <- fy_wide[[ordered_mgmt[i]]]
  fix_i  <- which(is.finite(prev_v) & is.finite(cur_v) & cur_v < prev_v)
  if (length(fix_i) > 0L) {
    n_mono_clamped <- n_mono_clamped + length(fix_i)
    data.table::set(fy_wide, i = fix_i, j = ordered_mgmt[i], value = prev_v[fix_i])
  }
}
if (n_mono_clamped > 0L) {
  if (exists("curr_fallbacks", inherits = TRUE)) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "07_load_epic", nuts0_id = curr_nuts0, year = curr_year,
      kind = "epic_yield_monotonicity_clamp",
      requested = "non-decreasing M1.rf..M5.ir",
      used = sprintf("%d clamped entries", n_mono_clamped),
      affected_share = n_mono_clamped / max(1, nrow(fy_wide) * length(ordered_mgmt)),
      reason = "Clamped non-monotonic management yields prior to scaling"
    )
  }
  message(sprintf("  [07_load_epic] Enforced non-decreasing yield ordering across %d (grid_id x crop_code x mgmt) entries.", n_mono_clamped))
}
final_yields <- data.table::melt(
  fy_wide,
  id.vars = c("grid_id", "crop_code"),
  measure.vars = ordered_mgmt,
  variable.name = "mgmt_class",
  value.name = "yield_t_ha",
  variable.factor = FALSE
)
rm(fy_wide)

## Additional management-dependent variables (n_fert_kg_ha, irri_water_mm, soc_t_c_ha, soc_flux_t_c_ha_yr)
vars_long <- data.table::data.table(grid_id = character(), mgmt_class = character(), crop_code = character())
epic_cell <- NULL

ev_raw <- if (exists("shared_epic_vars", inherits = TRUE) && !is.null(shared_epic_vars)) {
  data.table::copy(shared_epic_vars[simu_id %in% req_epic_simus])
} else if (file.exists(epic_vars_path)) {
  normalize_epic_tbl(epic_vars_path)[simu_id %in% req_epic_simus]
} else {
  NULL
}
if (!is.null(ev_raw) && nrow(ev_raw) > 0L) {
  epic_cell <- merge(epic_mapping, ev_raw, by = "simu_id", all = FALSE, allow.cartesian = TRUE)
  epic_cell <- merge(epic_cell, ep_tbl, by = "epic_crop_code", all.x = TRUE, allow.cartesian = TRUE)
  keep_ev <- intersect(c("grid_id", "mgmt_class", "crop_code", extra_vars), names(epic_cell))
  epic_cell <- epic_cell[crop_code %in% new_yield_avail, ..keep_ev]
  vars_long <- data.table::rbindlist(list(vars_long, epic_cell), fill = TRUE)
}
rm(ev_raw)

gv_raw <- if (exists("shared_globiom_vars", inherits = TRUE) && !is.null(shared_globiom_vars)) {
  data.table::copy(shared_globiom_vars[!crop_code %in% new_yield_avail])
} else if (file.exists(globiom_vars_path)) {
  normalize_epic_tbl(globiom_vars_path)[!crop_code %in% new_yield_avail]
} else {
  NULL
}
if (!is.null(gv_raw) && nrow(gv_raw) > 0L && nrow(simu_mapping) > 0L) {
  glob_vars <- merge(simu_mapping, gv_raw, by = "simu_id", all = FALSE, allow.cartesian = TRUE)
  keep_gv <- intersect(c("grid_id", "mgmt_class", "crop_code", extra_vars), names(glob_vars))
  glob_vars <- glob_vars[, ..keep_gv]
  vars_long <- data.table::rbindlist(list(vars_long, glob_vars), fill = TRUE)
}
rm(gv_raw)

for (v in setdiff(extra_vars, names(vars_long))) vars_long[, (v) := NA_real_]
vars_long <- vars_long[, lapply(.SD, mean, na.rm = TRUE), by = .(grid_id, mgmt_class, crop_code), .SDcols = extra_vars]
for (v in extra_vars) data.table::set(vars_long, which(is.nan(vars_long[[v]])), v, NA_real_)

## Crosswalk proxy variables (SOC stock & flux) from closest EPIC crop
crosswalk <- if (exists("crop_crosswalk_epic", inherits = TRUE) && !is.null(crop_crosswalk_epic)) {
  crop_crosswalk_epic
} else {
  load_lookup_csv(crop_crosswalk_epic_csv, req_cols = c("crop_code", "epic_proxy_code", "rationale"))
}
crosswalk <- crosswalk[!crop_code %in% new_yield_avail & epic_proxy_code %in% new_yield_avail]
xw_vars <- intersect(crosswalk_vars, extra_vars)

if (!is.null(epic_cell) && nrow(crosswalk) > 0L && length(xw_vars) > 0L) {
  xw <- epic_cell[
    crop_code %in% crosswalk$epic_proxy_code,
    lapply(.SD, mean, na.rm = TRUE),
    by = .(grid_id, mgmt_class, epic_proxy_code = crop_code),
    .SDcols = xw_vars
  ]
  xw <- merge(xw, crosswalk[, .(epic_proxy_code, crop_code)], by = "epic_proxy_code", allow.cartesian = TRUE)
  xw[, epic_proxy_code := NULL]
  data.table::setnames(xw, xw_vars, paste0(xw_vars, ".xw"))

  vars_long <- merge(vars_long, xw, by = c("grid_id", "mgmt_class", "crop_code"), all = TRUE)
  for (v in xw_vars) {
    vars_long[crop_code %in% crosswalk$crop_code, (v) := get(paste0(v, ".xw"))]
    vars_long[, (paste0(v, ".xw")) := NULL]
  }
  message("  Crosswalk (", paste(xw_vars, collapse = ", "), "): ",
          paste(crosswalk$crop_code, crosswalk$epic_proxy_code, sep = "<-", collapse = ", "))
}
rm(epic_cell)

final_yields <- merge(final_yields, vars_long, by = c("grid_id", "mgmt_class", "crop_code"), all.x = TRUE)
rm(vars_long)
ev_imp_counts <- integer(length(extra_vars))
names(ev_imp_counts) <- extra_vars
for (v in extra_vars) {
  na_before_v <- sum(is.na(final_yields[[v]]))
  final_yields[, (v) := {
    vv <- as.numeric(get(v))
    if (anyNA(vv) && any(!is.na(vv))) {
      m <- mean(vv, na.rm = TRUE)
      data.table::fifelse(is.na(vv), m, vv)
    } else {
      vv
    }
  }, by = .(crop_code, mgmt_class)]
  data.table::set(final_yields, which(is.nan(final_yields[[v]])), v, NA_real_)
  na_after_v <- sum(is.na(final_yields[[v]]))
  ev_imp_counts[[v]] <- max(0L, na_before_v - na_after_v)
}
ev_imp_pos <- ev_imp_counts[ev_imp_counts > 0L]
if (length(ev_imp_pos) > 0L && exists("curr_fallbacks", inherits = TRUE)) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "07_load_epic", nuts0_id = curr_nuts0, year = curr_year,
    kind = "epic_extra_vars_mean_imputed",
    requested = "exact cell extra_vars (FTN, IRGA, OCPD, dOCPD)",
    used = paste(sprintf("%s=%d", names(ev_imp_pos), ev_imp_pos), collapse = ", "),
    affected_share = mean(ev_imp_pos) / max(1L, nrow(final_yields)),
    reason = "Missing cell extra_vars imputed from country x crop_code x mgmt_class mean"
  )
}

missing_vars <- final_yields[
  , lapply(.SD, function(x) all(is.na(x))),
  by = crop_code,
  .SDcols = extra_vars
]
missing_long <- data.table::melt(missing_vars, id.vars = "crop_code", variable.name = "name", value.name = "val")[val == TRUE]
if (nrow(missing_long) > 0L) {
  message("  No data for: ", paste(missing_long$crop_code, missing_long$name, sep = ":", collapse = ", "))
}

## Zero out prior where max achievable crop yield across management classes is 0 or missing
max_yld_per_cell <- final_yields[, .(max_yld = max(yield_t_ha, na.rm = TRUE)), by = .(grid_id, crop_code)]
max_yld_per_cell[!is.finite(max_yld), max_yld := NA_real_]

priors_long <- data.table::melt(save_priors, id.vars = "grid_id", variable.name = "crop_code", value.name = "prior")
priors_long[, crop_code := as.character(crop_code)]
priors_long <- merge(priors_long, max_yld_per_cell, by = c("grid_id", "crop_code"), all.x = TRUE)
priors_long[crop_code != "OthAgr" & (max_yld == 0 | is.na(max_yld)), prior := 0]

save_priors <- data.table::dcast(priors_long, grid_id ~ crop_code, value.var = "prior")
numeric_cols <- setdiff(names(save_priors), "grid_id")
save_priors[, row_sum := rowSums(.SD), .SDcols = numeric_cols]
save_priors[row_sum <= 0, OthAgr := 1]
save_priors[row_sum <= 0, row_sum := 1]
save_priors[, (numeric_cols) := lapply(.SD, function(x) x / row_sum), .SDcols = numeric_cols]
save_priors[, row_sum := NULL]

assert_contract(
  final_yields, sprintf("07/%s_%s/final_yields", curr_nuts0, curr_year),
  req_cols = c("grid_id", "crop_code", "mgmt_class", "yield_t_ha", extra_vars),
  key_cols = c("grid_id", "crop_code", "mgmt_class")
)
