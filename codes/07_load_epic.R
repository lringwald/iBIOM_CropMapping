##### CODE 07: EPIC & legacy GLOBIOM matching — yields and additional variables per 1 km cell x mgmt x crop

## Map EPIC crop codes -> canonical GLOBIOM crop_code (using FAO_eurostat_EPIC_GLOBIOM_crop_mapping + crop_lookup aliases)
if (file.exists(epic_crop_mapping_r_path)) {
  map_env <- new.env(parent = baseenv())
  sys.source(epic_crop_mapping_r_path, envir = map_env)
  ep_tbl <- data.table::as.data.table(map_env$eurostat_GLOBIOM_mapping)[
    , .(epic_crop_code = as.character(EPIC_abr), crop_code = as.character(GLOBIOM_abr))
  ]
  alias_dt <- crop_lookup[!is.na(epic_alias) & nzchar(epic_alias), .(epic_alias = as.character(epic_alias), canonical_code = as.character(crop_code))]
  for (k in seq_len(nrow(alias_dt))) {
    ep_tbl[crop_code == alias_dt$epic_alias[k], crop_code := alias_dt$canonical_code[k]]
  }
  ep_tbl <- unique(ep_tbl[!is.na(epic_crop_code) & !is.na(crop_code)])
} else {
  ep_tbl <- rbind(
    crop_lookup[!is.na(crop_code) & crop_code != "OthAgr", .(epic_crop_code = as.character(crop_code), crop_code = as.character(crop_code))],
    crop_lookup[!is.na(epic_alias) & nzchar(epic_alias), .(epic_crop_code = as.character(epic_alias), crop_code = as.character(crop_code))]
  )
  ep_tbl <- unique(ep_tbl)
}

## 1 km cell -> EPIC SimUID mapping (unified master mapping or legacy shapefile fallback)
if (exists("curr_grid", inherits = TRUE) && !is.null(curr_grid) && nrow(curr_grid) > 0L) {
  epic_mapping <- unique(
    curr_grid[, .(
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

## Helper to normalize external prepared EPIC / GLOBIOM tables cleanly
normalize_epic_tbl <- function(path) {
  check_file_hydrated(path, check_magic = TRUE)
  dt <- standardize_crop_columns(standardize_spatial_keys(readRDS(path)))
  if ("CROP" %in% names(dt) && !"epic_crop_code" %in% names(dt)) {
    data.table::setnames(dt, "CROP", "epic_crop_code")
  }
  if ("simu_id" %in% names(dt)) dt[, simu_id := as.character(simu_id)]
  if ("mgmt_class" %in% names(dt)) dt[, mgmt_class := as.character(mgmt_class)]
  if ("epic_crop_code" %in% names(dt)) dt[, epic_crop_code := as.character(epic_crop_code)]
  if ("crop_code" %in% names(dt)) dt[, crop_code := as.character(crop_code)]
  dt
}

## Load EPIC 1 km yields
yldg_data <- normalize_epic_tbl(epic_yields_path)
yldg_data <- yldg_data[simu_id %in% unique(epic_mapping$simu_id)]

final_yields_dt <- merge(
  epic_mapping,
  yldg_data[, .(simu_id, mgmt_class, epic_crop_code, yield_t_ha)],
  by = "simu_id",
  all = TRUE,
  allow.cartesian = TRUE
)

## Fill EEA cells whose SimU lacked direct EPIC rows using regional mean by mgmt_class x epic_crop_code
missing_rows <- final_yields_dt[is.na(mgmt_class) & is.na(epic_crop_code), .(grid_id, simu_id)]
missing_rows <- unique(missing_rows)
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
  } else {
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
if (exists("curr_grid", inherits = TRUE) && !is.null(curr_grid) && nrow(curr_grid) > 0L) {
  simu_mapping <- unique(
    curr_grid[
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
old_yields_dt <- normalize_epic_tbl(globiom_yields_path)
old_yields_dt <- old_yields_dt[!crop_code %in% new_yield_avail]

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
  final_yields_dt <- data.table::rbindlist(list(final_yields_dt, old_joined), use.names = TRUE)
}
final_yields_dt <- stats::na.omit(final_yields_dt)

## Vectorized forward-fill (M1.rf -> M5.ir) then backward-fill (M5.ir -> M1.rf) across management classes
ordered_mgmt <- c("M1.rf", "M2.rf", "M3.rf", "M4.rf", "M5.rf", "M5.ir")
final_yields <- dplyr::as_tibble(final_yields_dt) %>%
  tidyr::pivot_wider(names_from = mgmt_class, values_from = yield_t_ha) %>%
  dplyr::select(dplyr::any_of(c("grid_id", "crop_code", ordered_mgmt)))
for (mc in ordered_mgmt) {
  if (!mc %in% names(final_yields)) final_yields[[mc]] <- NA_real_
}
final_yields <- final_yields %>%
  dplyr::select(grid_id, crop_code, dplyr::all_of(ordered_mgmt)) %>%
  dplyr::mutate(
    F1 = M1.rf,
    F2 = dplyr::coalesce(M2.rf, F1),
    F3 = dplyr::coalesce(M3.rf, F2),
    F4 = dplyr::coalesce(M4.rf, F3),
    F5 = dplyr::coalesce(M5.rf, F4),
    F6 = dplyr::coalesce(M5.ir, F5)
  ) %>%
  dplyr::mutate(
    M5.ir = F6,
    M5.rf = dplyr::coalesce(F5, M5.ir),
    M4.rf = dplyr::coalesce(F4, M5.rf),
    M3.rf = dplyr::coalesce(F3, M4.rf),
    M2.rf = dplyr::coalesce(F2, M3.rf),
    M1.rf = dplyr::coalesce(F1, M2.rf)
  ) %>%
  dplyr::select(-F1, -F2, -F3, -F4, -F5, -F6) %>%
  tidyr::pivot_longer(
    cols = dplyr::all_of(ordered_mgmt),
    names_to = "mgmt_class",
    values_to = "yield_t_ha"
  )

## Additional management-dependent variables (n_fert_kg_ha, irri_water_mm, soc_t_c_ha, soc_flux_t_c_ha_yr)
vars_long <- data.table::data.table(grid_id = character(), mgmt_class = character(), crop_code = character())
epic_cell <- NULL

if (file.exists(epic_vars_path)) {
  ev_raw <- normalize_epic_tbl(epic_vars_path)[simu_id %in% unique(epic_mapping$simu_id)]
  epic_cell <- merge(epic_mapping, ev_raw, by = "simu_id", all = FALSE, allow.cartesian = TRUE)
  epic_cell <- merge(epic_cell, ep_tbl, by = "epic_crop_code", all.x = TRUE, allow.cartesian = TRUE)
  keep_ev <- intersect(c("grid_id", "mgmt_class", "crop_code", extra_vars), names(epic_cell))
  epic_cell <- epic_cell[crop_code %in% new_yield_avail, ..keep_ev]
  vars_long <- data.table::rbindlist(list(vars_long, epic_cell), fill = TRUE)
}

if (file.exists(globiom_vars_path)) {
  gv_raw <- normalize_epic_tbl(globiom_vars_path)[!crop_code %in% new_yield_avail]
  if (nrow(gv_raw) > 0L && nrow(simu_mapping) > 0L) {
    glob_vars <- merge(simu_mapping, gv_raw, by = "simu_id", all = FALSE, allow.cartesian = TRUE)
    keep_gv <- intersect(c("grid_id", "mgmt_class", "crop_code", extra_vars), names(glob_vars))
    glob_vars <- glob_vars[, ..keep_gv]
    vars_long <- data.table::rbindlist(list(vars_long, glob_vars), fill = TRUE)
  }
}

for (v in setdiff(extra_vars, names(vars_long))) vars_long[, (v) := NA_real_]
vars_long <- vars_long[, lapply(.SD, mean, na.rm = TRUE), by = .(grid_id, mgmt_class, crop_code), .SDcols = extra_vars]
for (v in extra_vars) data.table::set(vars_long, which(is.nan(vars_long[[v]])), v, NA_real_)

## Crosswalk proxy variables (SOC stock & flux) from closest EPIC crop
crosswalk <- load_lookup_csv(crop_crosswalk_epic_csv, req_cols = c("crop_code", "epic_proxy_code", "rationale"))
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

final_yields <- final_yields %>%
  dplyr::left_join(dplyr::as_tibble(vars_long), by = c("grid_id", "mgmt_class", "crop_code")) %>%
  dplyr::group_by(crop_code, mgmt_class) %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(extra_vars), ~ dplyr::coalesce(.x, mean(.x, na.rm = TRUE)))) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(extra_vars), ~ ifelse(is.nan(.x), NA_real_, .x)))

missing_vars <- final_yields %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(dplyr::across(dplyr::all_of(extra_vars), ~ all(is.na(.x))), .groups = "drop") %>%
  tidyr::pivot_longer(-crop_code) %>%
  dplyr::filter(value)
if (nrow(missing_vars) > 0L) {
  message("  No data for: ", paste(missing_vars$crop_code, missing_vars$name, sep = ":", collapse = ", "))
}

## Bugfix: zero out prior where max achievable crop yield across management classes is 0 or missing
max_yld_per_cell <- final_yields %>%
  dplyr::group_by(grid_id, crop_code) %>%
  dplyr::summarise(max_yld = max(yield_t_ha, na.rm = TRUE), .groups = "drop") %>%
  data.table::as.data.table()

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
