##### CODE 15: aggregate 1 km cropland results to SimU and GLOBIOM LU grid
##### Uses unified 1 km x GLOBIOM fractional crosswalk (ibiom_master_xwalk_1km_globiom.parquet)
##### with transparent fallback to legacy CELLCODE_SimU_mapping.csv + SimU_CR_LU_map.rds in isolated fixtures.

out_base_15 <- file.path(get_output_dir(), RESULT_TAG)
agg_res <- if (exists("agg_res", inherits = TRUE) && is.list(agg_res) && identical(agg_res$run_id, RESULT_TAG)) {
  agg_res
} else {
  agg_path <- file.path(out_base_15, "aggregated", sprintf("%s_cropland_aggregated.rds", RESULT_TAG))
  if (file.exists(agg_path)) {
    readRDS(agg_path)
  } else {
    agg_dir_15 <- file.path(out_base_15, "aggregated")
    list(
      run_id       = RESULT_TAG,
      final_alloc  = arrow::read_parquet(file.path(agg_dir_15, sprintf("%s_cropland_alloc.parquet", RESULT_TAG))),
      crop_summary = arrow::read_parquet(file.path(agg_dir_15, sprintf("%s_cropland_crop_summary.parquet", RESULT_TAG)))
    )
  }
}
if (!identical(agg_res$run_id, RESULT_TAG)) stop("[15_aggregate_simu_lu] Run ID mismatch in agg_res.")

country_lookup   <- load_lookup_csv(country_lookup_csv, req_cols = c("nuts0_id", "globiom_region", "in_eu28_lum"), key_cols = "nuts0_id")
lum_crop_classes <- load_lookup_csv(lum_crop_classes_csv, req_cols = c("lum_class", "mgmt_class", "globiom_tech"), key_cols = "mgmt_class")

alloc_dt <- data.table::as.data.table(agg_res$final_alloc)[, grid_id := as.character(grid_id)]
attr_vars <- intersect(c("yield_t_ha", extra_vars), names(alloc_dt))
attr_w    <- paste0("w.", attr_vars)
res_ids   <- unique(alloc_dt$grid_id)

use_unified_xwalk <- exists("master_xwalk_globiom_pq_path", inherits = TRUE) &&
                     nzchar(master_xwalk_globiom_pq_path) &&
                     file.exists(master_xwalk_globiom_pq_path) &&
                     !(exists("PREFER_LEGACY_SIMU_XWALK", inherits = TRUE) && isTRUE(PREFER_LEGACY_SIMU_XWALK))

eu28_globiom_regions <- as.character(country_lookup[in_eu28_lum == TRUE]$globiom_region)
tech_map <- dplyr::as_tibble(lum_crop_classes[, .(mgmt_class, ALLTECH = globiom_tech)])

if (isTRUE(use_unified_xwalk)) {
  check_file_hydrated(master_xwalk_globiom_pq_path, check_magic = TRUE)
  xw_ds <- arrow::open_dataset(master_xwalk_globiom_pq_path)
  xw_ds <- dplyr::select(xw_ds, grid_id, nuts0_id, globiom_simu_id, area_share_of_1km_cell, globiom_country, globiom_luid, globiom_altitude, globiom_slope, globiom_soil, terra_globiom)
  if ("nuts0_id" %in% names(alloc_dt)) {
    res_nuts0 <- unique(as.character(alloc_dt$nuts0_id))
    xw_ds <- dplyr::filter(xw_ds, nuts0_id %in% res_nuts0)
  }
  xwalk <- data.table::as.data.table(dplyr::collect(xw_ds))[grid_id %in% res_ids]
  if ("nuts0_id" %in% names(xwalk)) xwalk[, nuts0_id := NULL]

  ## Keep raw geometric area_share_of_1km_cell (no reallocation across terra_globiom boundaries)
  xw_joined <- merge(
    alloc_dt,
    xwalk,
    by = "grid_id",
    all.x = FALSE,
    allow.cartesian = TRUE
  )
  xw_joined[, area_km2 := area_km2 * area_share_of_1km_cell]
  for (v in attr_vars) {
    val_vec <- as.numeric(xw_joined[[v]])
    xw_joined[, (paste0("w.", v)) := ifelse(is.na(val_vec), 0, area_km2)]
    xw_joined[, (v) := ifelse(is.na(val_vec), 0, val_vec * area_km2)]
  }

  ## Conservation check across mapped GLOBIOM xwalk cells + explicit accounting of coastal/island exclusions
  total_alloc_km2  <- sum(alloc_dt$area_km2, na.rm = TRUE)
  mapped_ids       <- unique(xwalk$grid_id)
  mapped_alloc_km2 <- sum(alloc_dt[grid_id %in% mapped_ids]$area_km2, na.rm = TRUE)
  xw_alloc_km2     <- sum(xw_joined$area_km2, na.rm = TRUE)
  if (mapped_alloc_km2 > 0 && abs(xw_alloc_km2 - mapped_alloc_km2) > 1e-5 * mapped_alloc_km2) {
    stop(sprintf("[15_aggregate_simu_lu] Area conservation failed on unified GLOBIOM xwalk: xwalk=%.6f km2 vs mapped=%.6f km2",
                 xw_alloc_km2, mapped_alloc_km2))
  }
  unmapped_km2   <- max(0, total_alloc_km2 - mapped_alloc_km2)
  unmapped_share <- if (total_alloc_km2 > 0) unmapped_km2 / total_alloc_km2 else 0
  if (unmapped_share > 0.10) {
    stop(sprintf("[15_aggregate_simu_lu] Unmapped non-GLOBIOM cells exceed 10%% (%.2f%%: %.4f km2 of %.4f km2); check master xwalk integrity.",
                 100 * unmapped_share, unmapped_km2, total_alloc_km2))
  }
  if (unmapped_km2 > 1e-5) {
    message(sprintf("  [15_aggregate_simu_lu] Excluded %.2f km2 (%.2f%% of EU cropland) on coastal/island cells outside 5-arcmin GLOBIOM mask.",
                    unmapped_km2, 100 * unmapped_share))
    if (exists("manifest_fallbacks", inherits = TRUE)) {
      manifest_fallbacks[[length(manifest_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "15_aggregate_simu_lu", nuts0_id = "EU",
        year = paste(sort(unique(as.character(alloc_dt$year))), collapse = ","),
        kind = "globiom_xwalk_unmapped_cells",
        requested = "all EU 1 km cropland cells in GLOBIOM 5-arcmin xwalk",
        used = sprintf("mapped cells only (%.2f%% excluded outside 5-arcmin mask)", 100 * unmapped_share),
        affected_share = unmapped_share,
        reason = "Coastal/island INSPIRE 1 km cells outside GLOBIOM 5-arcmin polygon coverage"
      )
    }
  }

  simu_joined <- xw_joined[
    !is.na(globiom_simu_id),
    c(.(area_km2 = sum(area_km2)), lapply(.SD, sum)),
    by = .(simu_id = as.character(globiom_simu_id), mgmt_class, crop_code, year),
    .SDcols = c(attr_vars, attr_w)
  ]
  if (mapped_alloc_km2 > 0 && abs(sum(simu_joined$area_km2, na.rm = TRUE) - xw_alloc_km2) > 1e-5 * max(1, xw_alloc_km2)) {
    stop("[15_aggregate_simu_lu] Area dropped due to NA globiom_simu_id in unified GLOBIOM xwalk.")
  }
  simu0_km2 <- sum(xw_joined[terra_globiom == FALSE]$area_km2, na.rm = TRUE)
  if (mapped_alloc_km2 > 0 && simu0_km2 > 0) {
    message(sprintf("  [15_aggregate_simu_lu] Preserved %.4f km2 (%.3f%% of mapped) on terra_globiom == FALSE (SimUID == 0)",
                    simu0_km2, 100 * simu0_km2 / mapped_alloc_km2))
  }

  luid_raw <- xw_joined[
    terra_globiom == TRUE & !is.na(globiom_luid) & !is.na(globiom_country) & globiom_country %in% eu28_globiom_regions
  ]
  luid_raw <- merge(luid_raw, data.table::as.data.table(tech_map), by = "mgmt_class", all.x = TRUE)
  if (anyNA(luid_raw$ALLTECH)) {
    bad_mc <- unique(luid_raw$mgmt_class[is.na(luid_raw$ALLTECH)])
    stop(sprintf("[15_aggregate_simu_lu] Unmapped mgmt_class in globiom_tech: %s", paste(bad_mc, collapse = ", ")))
  }

  luid_res <- luid_raw[
    ,
    c(.(area_km2 = sum(area_km2)), lapply(.SD, sum)),
    by = .(ANYREGION = as.character(globiom_country), AllColRow = as.character(globiom_luid),
           AltiClass = as.character(globiom_altitude), SlpClass = as.character(globiom_slope),
           SoilClass = as.character(globiom_soil), crop_code, ALLTECH),
    .SDcols = c(attr_vars, attr_w)
  ] %>% dplyr::as_tibble()
} else {
  message("  [15_aggregate_simu_lu] Unified GLOBIOM xwalk unavailable; using legacy CELLCODE_SimU_mapping.csv + SimU_CR_LU_map.rds.")
  if (exists("manifest_fallbacks", inherits = TRUE)) {
    manifest_fallbacks[[length(manifest_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "15_aggregate_simu_lu", nuts0_id = "EU",
      year = paste(sort(unique(as.character(agg_res$crop_summary$year))), collapse = ","),
      kind = "legacy_simu_xwalk_fallback",
      requested = if (exists("master_xwalk_globiom_pq_path")) master_xwalk_globiom_pq_path else "unified_xwalk",
      used = paste(cell_simu_map_path, simu_map_path, sep = "; "),
      affected_share = 1.0,
      reason = "Unified 1 km x GLOBIOM crosswalk absent or PREFER_LEGACY_SIMU_XWALK set"
    )
  }
  check_file_hydrated(cell_simu_map_path, check_magic = FALSE)
  cropmap <- standardize_spatial_keys(data.table::fread(cell_simu_map_path))[, .(grid_id = as.character(grid_id), simu_id = as.character(simu_id))]
  cropmap <- unique(cropmap[grid_id %in% res_ids])

  ## Area-weighted sums of per-ha attributes through spatial aggregation
  simu_joined <- dplyr::as_tibble(alloc_dt) %>%
    dplyr::left_join(dplyr::as_tibble(cropmap), by = "grid_id", relationship = "many-to-many") %>%
    dplyr::mutate(
      dplyr::across(dplyr::all_of(attr_vars), ~ ifelse(is.na(.x), 0, area_km2), .names = "w.{.col}"),
      dplyr::across(dplyr::all_of(attr_vars), ~ dplyr::coalesce(.x * area_km2, 0))
    ) %>%
    dplyr::group_by(simu_id, mgmt_class, crop_code, year) %>%
    dplyr::summarise(dplyr::across(c(area_km2, dplyr::all_of(attr_vars), dplyr::all_of(attr_w)), sum), .groups = "drop")

  ## Conservation check against ALL 1 km cells in final_alloc
  total_alloc_km2  <- sum(alloc_dt$area_km2, na.rm = TRUE)
  mapped_alloc_km2 <- sum(alloc_dt[grid_id %in% unique(cropmap$grid_id)]$area_km2, na.rm = TRUE)
  simu_alloc_km2   <- sum(simu_joined[!is.na(simu_joined$simu_id), ]$area_km2, na.rm = TRUE)
  if (total_alloc_km2 > 0 && abs(mapped_alloc_km2 - total_alloc_km2) > 1e-5 * max(1, total_alloc_km2)) {
    stop(sprintf("[15_aggregate_simu_lu] Unmapped 1 km cropland cells dropped by legacy SimU mapping: mapped=%.6f km2 vs total=%.6f km2",
                 mapped_alloc_km2, total_alloc_km2))
  }
  if (mapped_alloc_km2 > 0 && abs(simu_alloc_km2 - mapped_alloc_km2) > 1e-6 * mapped_alloc_km2) {
    stop(sprintf("[15_aggregate_simu_lu] Area conservation failed on SimU mapping: simu=%.6f km2 vs mapped=%.6f km2",
                 simu_alloc_km2, mapped_alloc_km2))
  }

  ## Aggregate further to GLOBIOM LU units (ALLCOLROW, AltiClass, SlpClass, SoilClass)
  check_file_hydrated(simu_map_path, check_magic = TRUE)
  full_map <- readRDS(simu_map_path) %>%
    dplyr::rename(AllColRow = ALLCOLROW, ANYREGION = ALLCOUNTRY, AEZCLASS = AezClass) %>%
    dplyr::select(-dplyr::any_of("ColRow30")) %>%
    standardize_spatial_keys() %>%
    dplyr::as_tibble() %>%
    dplyr::mutate(simu_id = as.character(simu_id))

  luid_res <- dplyr::as_tibble(simu_joined) %>%
    dplyr::filter(!is.na(simu_id)) %>%
    dplyr::left_join(full_map, by = "simu_id") %>%
    dplyr::filter(!is.na(ANYREGION), ANYREGION %in% eu28_globiom_regions) %>%
    dplyr::left_join(tech_map, by = "mgmt_class")
  if (anyNA(luid_res$ALLTECH)) {
    bad_mc <- unique(luid_res$mgmt_class[is.na(luid_res$ALLTECH)])
    stop(sprintf("[15_aggregate_simu_lu] Unmapped mgmt_class in globiom_tech: %s", paste(bad_mc, collapse = ", ")))
  }
  luid_res <- luid_res %>%
    dplyr::group_by(ANYREGION, AllColRow, AltiClass, SlpClass, SoilClass, crop_code, ALLTECH) %>%
    dplyr::summarise(dplyr::across(c(area_km2, dplyr::all_of(attr_vars), dplyr::all_of(attr_w)), sum), .groups = "drop")
}

## Canonical SimU summary table (before GLOBIOM LU aggregation & boundary rename)
simu_summary <- data.table::as.data.table(simu_joined)[!is.na(simu_id)]
for (v in attr_vars) {
  wcol <- paste0("w.", v)
  simu_summary[, (v) := ifelse(get(wcol) > 0, get(v) / get(wcol), NA_real_)]
}
simu_summary[, area_ha := area_km2 * 100]
simu_summary[, (attr_w) := NULL]

for (v in attr_vars) {
  wcol <- paste0("w.", v)
  luid_res[[v]] <- ifelse(luid_res[[wcol]] > 0, luid_res[[v]] / luid_res[[wcol]], NA_real_)
}

## Map internal snake_case attribute names back to GLOBIOM CROP_DATA boundary ALLITEM tokens
globiom_item_map <- c(
  BaseArea           = "BaseArea",
  yield_t_ha         = "YLD",
  n_fert_kg_ha       = "FTN",
  irri_water_mm      = "IRGA",
  soc_t_c_ha         = "OCPD",
  soc_flux_t_c_ha_yr = "dOCPD"
)

globiom_lu <- luid_res %>%
  dplyr::mutate(BaseArea = area_km2 / 10, SPECIES = crop_code) %>%
  dplyr::select(-crop_code, -area_km2, -dplyr::all_of(attr_w)) %>%
  dplyr::filter(!(SPECIES == "OthAgr" & ALLTECH != "OthAgr")) %>%
  tidyr::pivot_longer(c(BaseArea, dplyr::all_of(attr_vars)), names_to = "ALLITEM", values_to = "value") %>%
  dplyr::filter(!is.na(value)) %>%
  dplyr::mutate(
    ALLITEM = dplyr::recode(ALLITEM, !!!globiom_item_map),
    ALLITEM = ifelse(ALLITEM == "YLD", SPECIES, ALLITEM)
  )

simu_dir     <- file.path(out_base_15, "simu_res")
dir.create(simu_dir, recursive = TRUE, showWarnings = FALSE)
simu_rds     <- file.path(simu_dir, sprintf("%s_cropland_simu_globiom.rds", RESULT_TAG))
simu_sum_pq  <- file.path(simu_dir, sprintf("%s_cropland_simu_summary.parquet", RESULT_TAG))
globiom_pq   <- file.path(simu_dir, sprintf("%s_cropland_globiom_lu.parquet", RESULT_TAG))

simu_out <- list(run_id = RESULT_TAG, simu_summary = simu_summary, globiom_lu = globiom_lu)
write_simu_rds_15 <- !exists("KEEP_INTERMEDIATES", inherits = TRUE) || isTRUE(KEEP_INTERMEDIATES) ||
                     (exists("SKIP_EXISTING", inherits = TRUE) && isTRUE(SKIP_EXISTING))
if (write_simu_rds_15) {
  save_rds_atomic(simu_out, simu_rds)
}
save_parquet_atomic(simu_summary, simu_sum_pq)
save_parquet_atomic(globiom_lu, globiom_pq)

out_layer_cat <- file.path(out_base_15, "cropland_layer_catalogue.csv")
manifest_rel  <- file.path(out_base_15, "cropland_run_manifest.json")
yrs_str       <- paste(sort(unique(agg_res$crop_summary$year)), collapse = ",")

write_output_sidecar(
  data_path     = simu_sum_pq,
  product_name  = "ibiom_cropland_simu_summary_parquet",
  run_id        = RESULT_TAG,
  year          = yrs_str,
  domain        = "cropland",
  spatial_meta  = list(crs_epsg = "EPSG:3035", unit_id = "simu_id x crop_code x mgmt_class", n_rows = nrow(simu_summary)),
  legend_file   = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
  manifest_path = if (file.exists(manifest_rel)) manifest_rel else NULL
)
write_output_sidecar(
  data_path     = globiom_pq,
  product_name  = "ibiom_cropland_globiom_lu_parquet",
  run_id        = RESULT_TAG,
  year          = yrs_str,
  domain        = "cropland",
  spatial_meta  = list(crs_epsg = "EPSG:3035", unit_id = "ANYREGION x AllColRow x AltiClass x SlpClass x SoilClass", n_rows = nrow(globiom_lu)),
  legend_file   = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
  manifest_path = if (file.exists(manifest_rel)) manifest_rel else NULL
)

message(sprintf("  [15_aggregate_simu_lu] Saved %s (%d SimU rows, %d GLOBIOM LU rows)",
                simu_rds, nrow(simu_summary), nrow(globiom_lu)))
