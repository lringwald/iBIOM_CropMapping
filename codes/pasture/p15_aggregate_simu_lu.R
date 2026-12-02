##### PASTURE p15: aggregate 1 km results to EPIC simu_id and GLOBIOM SimU/LU (conservation-checked)

library(data.table)

out_base_p15 <- file.path(get_output_dir(), PASTURE_RESULT_TAG)
agg_path <- file.path(out_base_p15, "aggregated", sprintf("%s_pasture_aggregated.rds", PASTURE_RESULT_TAG))
agg <- if (exists("agg_bundle", inherits = TRUE) && identical(agg_bundle$run_id, PASTURE_RESULT_TAG)) {
  agg_bundle
} else if (file.exists(agg_path)) {
  readRDS(agg_path)
} else {
  cell_pq <- file.path(out_base_p15, "aggregated", sprintf("%s_pasture_cell_all.parquet", PASTURE_RESULT_TAG))
  list(
    run_id   = PASTURE_RESULT_TAG,
    lum_all  = data.table::as.data.table(arrow::read_parquet(file.path(out_base_p15, "aggregated", sprintf("%s_pasture_lum_all.parquet", PASTURE_RESULT_TAG)))),
    cell_all = if (file.exists(cell_pq)) data.table::as.data.table(arrow::read_parquet(cell_pq)) else NULL
  )
}
if (!identical(agg$run_id, PASTURE_RESULT_TAG)) stop("[p15] Run ID mismatch.")

lum_all <- agg$lum_all
lum_w <- lum_all[, .(
  nuts0_id, year, simu_id, lum_class,
  area_ha, area_km2, forage_dm_t,
  n_ocpd__  = fifelse(!is.na(ocpd_t_c_ha), ocpd_t_c_ha * area_ha, 0),
  d_ocpd__  = fifelse(!is.na(ocpd_t_c_ha), area_ha, 0),
  n_docpd__ = fifelse(!is.na(docpd_t_c_ha_yr), docpd_t_c_ha_yr * area_ha, 0),
  d_docpd__ = fifelse(!is.na(docpd_t_c_ha_yr), area_ha, 0),
  n_nf__    = fifelse(!is.na(nfert_kg_ha), nfert_kg_ha * area_ha, 0),
  d_nf__    = fifelse(!is.na(nfert_kg_ha), area_ha, 0),
  lsu_allocated, heads_total, dairy_cattle_heads, non_dairy_cattle_heads,
  sheep_heads, goats_heads, milk_t, meat_t, ch4_enteric_t, ch4_manure_mgt_t,
  n2o_manure_mgt_total_t, n2o_pasture_prp_total_t, n2o_manure_applied_total_t,
  n2o_synth_fert_total_t, co2_soc_t, ghg_livestock_co2e_t,
  ghg_pasture_soil_co2e_t, ghg_total_co2e_t
)]

simu_lum <- lum_w[, .(
  area_ha                    = sum(area_ha),
  area_km2                   = sum(area_km2),
  forage_dm_t                = sum(forage_dm_t),
  n_ocpd__                   = sum(n_ocpd__),  d_ocpd__  = sum(d_ocpd__),
  n_docpd__                  = sum(n_docpd__), d_docpd__ = sum(d_docpd__),
  n_nf__                     = sum(n_nf__),    d_nf__    = sum(d_nf__),
  lsu_total                  = sum(lsu_allocated),
  heads_total                = sum(heads_total),
  dairy_cattle_heads         = sum(dairy_cattle_heads),
  non_dairy_cattle_heads     = sum(non_dairy_cattle_heads),
  sheep_heads                = sum(sheep_heads),
  goats_heads                = sum(goats_heads),
  milk_t                     = sum(milk_t),
  meat_t                     = sum(meat_t),
  ch4_enteric_t              = sum(ch4_enteric_t),
  ch4_manure_mgt_t           = sum(ch4_manure_mgt_t),
  n2o_manure_mgt_total_t     = sum(n2o_manure_mgt_total_t),
  n2o_pasture_prp_total_t    = sum(n2o_pasture_prp_total_t),
  n2o_manure_applied_total_t = sum(n2o_manure_applied_total_t),
  n2o_synth_fert_total_t     = sum(n2o_synth_fert_total_t),
  co2_soc_t                  = sum(co2_soc_t),
  ghg_livestock_co2e_t       = sum(ghg_livestock_co2e_t),
  ghg_pasture_soil_co2e_t    = sum(ghg_pasture_soil_co2e_t),
  ghg_total_co2e_t           = sum(ghg_total_co2e_t)
), by = .(nuts0_id, year, simu_id, lum_class)]
rm(lum_w)

simu_total <- simu_lum[, .(
  area_ha                 = sum(area_ha),
  forage_dm_t             = sum(forage_dm_t),
  n_ocpd__                = sum(n_ocpd__),  d_ocpd__  = sum(d_ocpd__),
  n_docpd__               = sum(n_docpd__), d_docpd__ = sum(d_docpd__),
  lsu_total               = sum(lsu_total),
  heads_total             = sum(heads_total),
  milk_t                  = sum(milk_t),
  meat_t                  = sum(meat_t),
  ghg_livestock_co2e_t    = sum(ghg_livestock_co2e_t),
  ghg_pasture_soil_co2e_t = sum(ghg_pasture_soil_co2e_t),
  ghg_total_co2e_t        = sum(ghg_total_co2e_t)
), by = .(nuts0_id, year, simu_id)]

simu_lum[, `:=`(
  yldf_t_dm_ha    = forage_dm_t / area_ha,
  ocpd_t_c_ha     = fifelse(d_ocpd__ > 0, n_ocpd__ / d_ocpd__, NA_real_),
  docpd_t_c_ha_yr = fifelse(d_docpd__ > 0, n_docpd__ / d_docpd__, NA_real_),
  nfert_kg_ha     = fifelse(d_nf__ > 0, n_nf__ / d_nf__, NA_real_)
)]
simu_lum[, c("n_ocpd__", "d_ocpd__", "n_docpd__", "d_docpd__", "n_nf__", "d_nf__") := NULL]

simu_total[, `:=`(
  yldf_t_dm_ha    = forage_dm_t / area_ha,
  ocpd_t_c_ha     = fifelse(d_ocpd__ > 0, n_ocpd__ / d_ocpd__, NA_real_),
  docpd_t_c_ha_yr = fifelse(d_docpd__ > 0, n_docpd__ / d_docpd__, NA_real_)
)]
simu_total[, c("n_ocpd__", "d_ocpd__", "n_docpd__", "d_docpd__") := NULL]

assert_contract(simu_lum,   "p15/simu_lum",   key_cols = c("nuts0_id", "year", "simu_id", "lum_class"))
assert_contract(simu_total, "p15/simu_total", key_cols = c("nuts0_id", "year", "simu_id"))

stopifnot(abs(sum(simu_total$area_ha) - sum(lum_all$area_ha)) <= 1e-6 * sum(lum_all$area_ha))
stopifnot(abs(sum(simu_total$lsu_total) - sum(lum_all$lsu_allocated)) <= 1e-6 * sum(lum_all$lsu_allocated))
stopifnot(abs(sum(simu_total$ghg_total_co2e_t) - sum(lum_all$ghg_total_co2e_t)) <= 1e-6 * max(1, sum(abs(lum_all$ghg_total_co2e_t))))

simu_dir     <- file.path(out_base_p15, "simu_res")
dir.create(simu_dir, recursive = TRUE, showWarnings = FALSE)
simu_path    <- file.path(simu_dir, sprintf("%s_pasture_simu_res.rds", PASTURE_RESULT_TAG))
simu_lum_pq  <- file.path(simu_dir, sprintf("%s_pasture_simu_lum.parquet", PASTURE_RESULT_TAG))
simu_tot_pq  <- file.path(simu_dir, sprintf("%s_pasture_simu_total.parquet", PASTURE_RESULT_TAG))

## Aggregate onto unified GLOBIOM SimUID / LUID units via ibiom_master_xwalk_1km_globiom.parquet
globiom_simu_dt <- NULL
globiom_pq <- file.path(simu_dir, sprintf("%s_pasture_globiom_simu.parquet", PASTURE_RESULT_TAG))
if (exists("master_xwalk_globiom_pq_path", inherits = TRUE) &&
    !is.null(master_xwalk_globiom_pq_path) &&
    nzchar(master_xwalk_globiom_pq_path)) {
  check_file_hydrated(master_xwalk_globiom_pq_path, check_magic = TRUE)
  src_gj <- if (!is.null(agg$cell_all)) agg$cell_all else lum_all
  lsu_col_gj <- if ("lsu_total" %in% names(src_gj)) "lsu_total" else "lsu_allocated"
  gj_in <- src_gj[, .(
    grid_id, nuts0_id, year,
    area_ha, forage_dm_t,
    lsu_total = get(lsu_col_gj),
    heads_total, milk_t, meat_t,
    ghg_livestock_co2e_t, ghg_pasture_soil_co2e_t, ghg_total_co2e_t
  )]
  res_ids <- unique(as.character(gj_in$grid_id))
  res_nuts0 <- unique(as.character(gj_in$nuts0_id))
  xw_ds <- arrow::open_dataset(master_xwalk_globiom_pq_path)
  xw_ds <- dplyr::select(xw_ds, grid_id, nuts0_id, globiom_simu_id, globiom_luid, globiom_country, area_share_of_1km_cell)
  xw_ds <- dplyr::filter(xw_ds, nuts0_id %in% res_nuts0)
  xw <- data.table::as.data.table(dplyr::collect(xw_ds))[grid_id %in% res_ids]
  if ("nuts0_id" %in% names(xw)) xw[, nuts0_id := NULL]
  mapped_ids <- unique(as.character(xw$grid_id))
  gj <- merge(gj_in, xw, by = "grid_id", all.x = FALSE, allow.cartesian = TRUE)
  rm(gj_in, xw)
  total_past_ha  <- sum(src_gj$area_ha, na.rm = TRUE)
  mapped_past_ha <- sum(src_gj[grid_id %in% mapped_ids]$area_ha, na.rm = TRUE)
  gj_past_ha     <- sum(gj$area_ha * gj$area_share_of_1km_cell, na.rm = TRUE)
  if (mapped_past_ha > 0 && abs(gj_past_ha - mapped_past_ha) > 1e-5 * max(1, mapped_past_ha)) {
    stop(sprintf("[p15] Area conservation failed on mapped GLOBIOM xwalk cells: xwalk=%.4f ha vs mapped=%.4f ha",
                 gj_past_ha, mapped_past_ha))
  }
  unmapped_ha    <- max(0, total_past_ha - mapped_past_ha)
  unmapped_share <- if (total_past_ha > 0) unmapped_ha / total_past_ha else 0
  if (unmapped_share > 0.10) {
    stop(sprintf("[p15] Unmapped non-GLOBIOM cells exceed 10%% (%.2f%%: %.1f ha of %.1f ha); check master xwalk integrity.",
                 100 * unmapped_share, unmapped_ha, total_past_ha))
  }
  if (unmapped_ha > 1e-3) {
    message(sprintf("  [p15] Excluded %.1f ha (%.2f%% of EU pasture) on coastal/island cells outside 5-arcmin GLOBIOM mask.",
                    unmapped_ha, 100 * unmapped_share))
    if (exists("manifest_fallbacks", inherits = TRUE)) {
      manifest_fallbacks[[length(manifest_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "p15_aggregate_simu_lu", nuts0_id = "EU",
        year = paste(sort(unique(as.character(src_gj$year))), collapse = ","),
        kind = "globiom_xwalk_unmapped_cells",
        requested = "all EU 1 km pasture cells in GLOBIOM 5-arcmin xwalk",
        used = sprintf("mapped cells only (%.2f%% excluded outside 5-arcmin mask)", 100 * unmapped_share),
        affected_share = unmapped_share,
        reason = "Coastal/island INSPIRE 1 km cells outside GLOBIOM 5-arcmin polygon coverage"
      )
    }
  }
  globiom_simu_dt <- gj[!is.na(globiom_simu_id), .(
    area_ha                 = sum(area_ha * area_share_of_1km_cell),
    forage_dm_t             = sum(forage_dm_t * area_share_of_1km_cell),
    lsu_total               = sum(lsu_total * area_share_of_1km_cell),
    heads_total             = sum(heads_total * area_share_of_1km_cell),
    milk_t                  = sum(milk_t * area_share_of_1km_cell),
    meat_t                  = sum(meat_t * area_share_of_1km_cell),
    ghg_livestock_co2e_t    = sum(ghg_livestock_co2e_t * area_share_of_1km_cell),
    ghg_pasture_soil_co2e_t = sum(ghg_pasture_soil_co2e_t * area_share_of_1km_cell),
    ghg_total_co2e_t        = sum(ghg_total_co2e_t * area_share_of_1km_cell)
  ), by = .(nuts0_id, year, globiom_country, globiom_luid, globiom_simu_id)]
  rm(gj)
  globiom_sum_ha <- sum(globiom_simu_dt$area_ha, na.rm = TRUE)
  if (gj_past_ha > 0 && abs(globiom_sum_ha - gj_past_ha) > 1e-5 * max(1, gj_past_ha)) {
    stop(sprintf("[p15] Area dropped due to NA globiom_simu_id: aggregated=%.4f ha vs xwalk=%.4f ha",
                 globiom_sum_ha, gj_past_ha))
  }
  save_parquet_atomic(globiom_simu_dt, globiom_pq)
} else {
  stop("[p15] master_xwalk_globiom_pq_path is required for pasture SimU aggregation.")
}

simu_bundle <- list(run_id = PASTURE_RESULT_TAG, simu_lum = simu_lum, simu_total = simu_total, globiom_simu = globiom_simu_dt)
write_simu_rds_p15 <- !exists("KEEP_INTERMEDIATES", inherits = TRUE) || isTRUE(KEEP_INTERMEDIATES) ||
                      (exists("SKIP_EXISTING", inherits = TRUE) && isTRUE(SKIP_EXISTING))
if (write_simu_rds_p15) {
  save_rds_atomic(simu_bundle, simu_path)
}
save_parquet_atomic(simu_lum, simu_lum_pq)
save_parquet_atomic(simu_total, simu_tot_pq)

manifest_rel <- file.path(out_base_p15, "pasture_run_manifest.json")
yrs_str      <- paste(sort(unique(simu_total$year)), collapse = ",")

write_output_sidecar(
  data_path = simu_lum_pq, product_name = "pasture_simu_lum_parquet",
  run_id = PASTURE_RESULT_TAG, year = yrs_str, domain = "pasture",
  spatial_meta = list(crs_epsg = "EPSG:3035", unit_id = "simu_id x lum_class", n_rows = nrow(simu_lum)),
  manifest_path = manifest_rel
)
write_output_sidecar(
  data_path = simu_tot_pq, product_name = "pasture_simu_total_parquet",
  run_id = PASTURE_RESULT_TAG, year = yrs_str, domain = "pasture",
  spatial_meta = list(crs_epsg = "EPSG:3035", unit_id = "simu_id", n_rows = nrow(simu_total)),
  manifest_path = manifest_rel
)
if (!is.null(globiom_simu_dt)) {
  write_output_sidecar(
    data_path = globiom_pq, product_name = "pasture_globiom_simu_parquet",
    run_id = PASTURE_RESULT_TAG, year = yrs_str, domain = "pasture",
    spatial_meta = list(crs_epsg = "EPSG:3035", unit_id = "globiom_simu_id", n_rows = nrow(globiom_simu_dt)),
    manifest_path = manifest_rel
  )
}
message(sprintf("  [p15] Saved SimU aggregation (%d EPIC simu_id rows%s) to %s (+ Parquet & JSON sidecars)",
                nrow(simu_total),
                if (!is.null(globiom_simu_dt)) sprintf(", %d GLOBIOM simu_id rows", nrow(globiom_simu_dt)) else "",
                simu_path))
