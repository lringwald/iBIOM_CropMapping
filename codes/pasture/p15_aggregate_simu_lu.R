##### PASTURE p15: aggregate 1 km results to EPIC simu_id and GLOBIOM SimU/LU (conservation-checked)

library(data.table)

agg_path <- file.path("output", PASTURE_RESULT_TAG, "aggregated", sprintf("%s_pasture_aggregated.rds", PASTURE_RESULT_TAG))
agg <- readRDS(agg_path)
if (!identical(agg$run_id, PASTURE_RESULT_TAG)) stop("[p15] Run ID mismatch.")

lum_all <- copy(agg$lum_all)
wm_safe <- function(x, w) if (all(is.na(x)) || sum(w[!is.na(x)]) == 0) NA_real_ else stats::weighted.mean(x, w, na.rm = TRUE)

simu_lum <- lum_all[, .(
  area_ha                    = sum(area_ha),
  area_km2                   = sum(area_km2),
  forage_dm_t                = sum(forage_dm_t),
  yldf_t_dm_ha               = sum(forage_dm_t) / sum(area_ha),
  ocpd_t_c_ha                = wm_safe(ocpd_t_c_ha, area_ha),
  docpd_t_c_ha_yr            = wm_safe(docpd_t_c_ha_yr, area_ha),
  nfert_kg_ha                = wm_safe(nfert_kg_ha, area_ha),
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

simu_total <- simu_lum[, .(
  area_ha                 = sum(area_ha),
  forage_dm_t             = sum(forage_dm_t),
  yldf_t_dm_ha            = sum(forage_dm_t) / sum(area_ha),
  ocpd_t_c_ha             = wm_safe(ocpd_t_c_ha, area_ha),
  docpd_t_c_ha_yr         = wm_safe(docpd_t_c_ha_yr, area_ha),
  lsu_total               = sum(lsu_total),
  heads_total             = sum(heads_total),
  milk_t                  = sum(milk_t),
  meat_t                  = sum(meat_t),
  ghg_livestock_co2e_t    = sum(ghg_livestock_co2e_t),
  ghg_pasture_soil_co2e_t = sum(ghg_pasture_soil_co2e_t),
  ghg_total_co2e_t        = sum(ghg_total_co2e_t)
), by = .(nuts0_id, year, simu_id)]

assert_contract(simu_lum,   "p15/simu_lum",   key_cols = c("nuts0_id", "year", "simu_id", "lum_class"))
assert_contract(simu_total, "p15/simu_total", key_cols = c("nuts0_id", "year", "simu_id"))

stopifnot(abs(sum(simu_total$area_ha) - sum(lum_all$area_ha)) <= 1e-6 * sum(lum_all$area_ha))
stopifnot(abs(sum(simu_total$lsu_total) - sum(lum_all$lsu_allocated)) <= 1e-6 * sum(lum_all$lsu_allocated))
stopifnot(abs(sum(simu_total$ghg_total_co2e_t) - sum(lum_all$ghg_total_co2e_t)) <= 1e-6 * max(1, sum(abs(lum_all$ghg_total_co2e_t))))

simu_dir     <- file.path("output", PASTURE_RESULT_TAG, "simu_res")
dir.create(simu_dir, recursive = TRUE, showWarnings = FALSE)
simu_path    <- file.path(simu_dir, sprintf("%s_pasture_simu_res.rds", PASTURE_RESULT_TAG))
simu_lum_pq  <- file.path(simu_dir, sprintf("%s_pasture_simu_lum.parquet", PASTURE_RESULT_TAG))
simu_tot_pq  <- file.path(simu_dir, sprintf("%s_pasture_simu_total.parquet", PASTURE_RESULT_TAG))

## Also aggregate onto unified GLOBIOM SimUID / LUID units via ibiom_master_xwalk_1km_globiom.parquet
globiom_simu_dt <- NULL
globiom_pq <- file.path(simu_dir, sprintf("%s_pasture_globiom_simu.parquet", PASTURE_RESULT_TAG))
if (exists("master_xwalk_globiom_pq_path", inherits = TRUE) &&
    nzchar(master_xwalk_globiom_pq_path) &&
    file.exists(master_xwalk_globiom_pq_path)) {
  check_file_hydrated(master_xwalk_globiom_pq_path, check_magic = TRUE)
  res_ids <- unique(as.character(lum_all$grid_id))
  res_nuts0 <- unique(as.character(lum_all$nuts0_id))
  xw_ds <- arrow::open_dataset(master_xwalk_globiom_pq_path)
  xw_ds <- dplyr::select(xw_ds, grid_id, nuts0_id, globiom_simu_id, globiom_luid, globiom_country, area_share_of_1km_cell, terra_globiom)
  xw_ds <- dplyr::filter(xw_ds, nuts0_id %in% res_nuts0)
  xw <- data.table::as.data.table(dplyr::collect(xw_ds))[grid_id %in% res_ids]
  xw[, nuts0_id := NULL]
  gj <- merge(lum_all, xw, by = "grid_id", all.x = FALSE, allow.cartesian = TRUE)
  gj <- gj[terra_globiom == TRUE & !is.na(globiom_simu_id)]
  globiom_simu_dt <- gj[, .(
    area_ha                 = sum(area_ha * area_share_of_1km_cell),
    forage_dm_t             = sum(forage_dm_t * area_share_of_1km_cell),
    lsu_total               = sum(lsu_allocated * area_share_of_1km_cell),
    heads_total             = sum(heads_total * area_share_of_1km_cell),
    milk_t                  = sum(milk_t * area_share_of_1km_cell),
    meat_t                  = sum(meat_t * area_share_of_1km_cell),
    ghg_livestock_co2e_t    = sum(ghg_livestock_co2e_t * area_share_of_1km_cell),
    ghg_pasture_soil_co2e_t = sum(ghg_pasture_soil_co2e_t * area_share_of_1km_cell),
    ghg_total_co2e_t        = sum(ghg_total_co2e_t * area_share_of_1km_cell)
  ), by = .(nuts0_id, year, globiom_country, globiom_luid, globiom_simu_id)]
  save_parquet_atomic(globiom_simu_dt, globiom_pq)
}

save_rds_atomic(
  list(run_id = PASTURE_RESULT_TAG, simu_lum = simu_lum, simu_total = simu_total, globiom_simu = globiom_simu_dt),
  simu_path
)
save_parquet_atomic(simu_lum, simu_lum_pq)
save_parquet_atomic(simu_total, simu_tot_pq)

manifest_rel <- file.path("output", PASTURE_RESULT_TAG, "pasture_run_manifest.json")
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
