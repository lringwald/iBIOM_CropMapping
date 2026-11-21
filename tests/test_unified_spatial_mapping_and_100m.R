#!/usr/bin/env Rscript
# =============================================================================
# Verification tests for:
#   1. Unified 1 km master spatial mapping & GLOBIOM fractional crosswalk
#   2. Deterministic O(1) 100 m <-> 1 km <-> multi-resolution EEA grid math
#   3. Strictly mass-conserving 1 km -> 100 m disaggregation for Pasture & Cropland
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(arrow)
  library(terra)
  library(jsonlite)
})

source("user_config.R")
source("codes/support/fun_contracts.R")
source("codes/01_settings.R")

cat("=== 1. Verify Unified Master Spatial Mapping & Crosswalk ===\n")
check_file_hydrated(master_spatial_map_pq_path, check_magic = TRUE)
check_file_hydrated(master_xwalk_globiom_pq_path, check_magic = TRUE)

ds_m <- arrow::open_dataset(master_spatial_map_pq_path)
req_m_cols <- c(
  "grid_id", "cell_1km_id", "x_laea_m", "y_laea_m", "x", "y",
  "inspire_1km_id", "eea_1km_id", "pnt_id",
  "epic_simu_id", "epic_simu_id_imputed", "epic_simu_imputed",
  "nuts0_id", "nuts1_id", "nuts2_id", "nuts3_id", "capri_nuts_id",
  "globiom_5arcmin_id", "globiom_simu_id", "globiom_luid", "globiom_country",
  "eea_5km_id", "eea_10km_id", "eea_50km_id", "eea_100km_id", "eea_200km_id"
)
stopifnot(all(req_m_cols %in% names(ds_m$schema)))

## Spot-check sample + global counts via Arrow pushdown
sample_m <- as.data.table(dplyr::collect(
  ds_m %>%
    dplyr::filter(nuts0_id %in% c("AT", "CY", "NL", "ES")) %>%
    dplyr::select(dplyr::all_of(c("grid_id", "cell_1km_id", "x_laea_m", "y_laea_m", "nuts0_id", "nuts2_id", "epic_simu_id", "epic_simu_id_imputed", "globiom_simu_id")))
))
assert_contract(sample_m, "test/master_sample", key_cols = "grid_id")
stopifnot(all(c("AT", "CY", "NL", "ES") %in% unique(sample_m$nuts0_id)))
stopifnot(!anyNA(sample_m$epic_simu_id_imputed))

## Check fractional weights sum to 1.0 per grid_id in GLOBIOM crosswalk
xw_at <- as.data.table(dplyr::collect(
  arrow::open_dataset(master_xwalk_globiom_pq_path) %>%
    dplyr::filter(nuts0_id == "AT") %>%
    dplyr::select(grid_id, globiom_5arcmin_id, globiom_simu_id, area_share_of_1km_cell)
))
stopifnot(nrow(xw_at) > 0L)
share_sums <- xw_at[, .(s = sum(area_share_of_1km_cell)), by = grid_id]
stopifnot(max(abs(share_sums$s - 1.0)) < 1e-6)
cat("  Unified master mapping & AT xwalk weights PASSED (sample rows:", nrow(sample_m), ")\n")

cat("\n=== 2. Verify 100 m <-> 1 km <-> Multi-Resolution Deterministic Arithmetic ===\n")
pts_100 <- map_100m_xy_to_1km(
  c(4500050, 4500950, 6552000),
  c(2800050, 2800950, 5440800)
)
stopifnot(identical(pts_100$grid_100m_id, c("100mE45000N28000", "100mE45009N28009", "100mE65520N54408")))
stopifnot(identical(pts_100$grid_id, c("1kmE4500N2800", "1kmE4500N2800", "1kmE6552N5440")))
stopifnot(abs(pts_100$cell_100m_id[3L] - (65520 * 1e6 + 54408)) == 0)
stopifnot(identical(make_grid_id_res(4501000, 2809000, 10L), "10kmE450N280"))
cat("  100 m <-> 1 km <-> 10 km hierarchy arithmetic PASSED.\n")

cat("\n=== 3. Verify 1 km -> 100 m Pasture Disaggregation Conservation ===\n")
## Build 2 x 1km cells containing 10 + 15 active 100m pixels across two LUM classes
px_past <- data.table(
  x_100m_laea_m = c(4500000L + (0:9) * 100L, 4501000L + rep(0:4, 3) * 100L),
  y_100m_laea_m = c(rep(2800000L, 10L), 2800000L + rep(0:2, each = 5) * 100L),
  lum_class     = c(rep(15L, 6L), rep(19L, 4L), rep(15L, 15L))
)
px_past[, `:=`(
  cell_100m_id = make_cell_100m_id(x_100m_laea_m, y_100m_laea_m),
  grid_100m_id = make_grid_id_100m(x_100m_laea_m, y_100m_laea_m),
  x_laea_m     = snap_1km_origin(x_100m_laea_m),
  y_laea_m     = snap_1km_origin(y_100m_laea_m)
)]
px_past[, grid_id := make_grid_id_1km(x_laea_m, y_laea_m)]

lum_sum_1km <- data.table(
  grid_id                 = c("1kmE4500N2800", "1kmE4500N2800", "1kmE4501N2800"),
  lum_class               = c(15L, 19L, 15L),
  simu_id                 = c(101L, 101L, 102L),
  nuts2_id                = c("AT11", "AT11", "AT11"),
  nuts0_id                = c("AT", "AT", "AT"),
  year                    = c("2018", "2018", "2018"),
  area_ha                 = c(6, 4, 15),
  area_km2                = c(0.06, 0.04, 0.15),
  yldf_t_dm_ha            = c(4.0, 6.0, 3.0),
  forage_dm_t             = c(24.0, 24.0, 45.0),
  lsu_allocated           = c(8.0, 8.0, 15.0),
  heads_total             = c(12.0, 12.0, 22.5),
  dairy_cattle_heads      = c(6.0, 6.0, 10.0),
  non_dairy_cattle_heads  = c(4.0, 4.0, 8.5),
  sheep_heads             = c(2.0, 2.0, 3.0),
  goats_heads             = c(0.0, 0.0, 1.0),
  milk_t                  = c(30.0, 30.0, 50.0),
  meat_t                  = c(2.0, 2.0, 3.5),
  ch4_enteric_t           = c(0.8, 0.8, 1.5),
  ch4_manure_mgt_t        = c(0.2, 0.2, 0.4),
  n2o_manure_mgt_total_t  = c(0.01, 0.01, 0.02),
  n2o_pasture_prp_total_t = c(0.02, 0.02, 0.03),
  n2o_manure_applied_total_t = c(0.01, 0.01, 0.02),
  n2o_synth_fert_total_t  = c(0.03, 0.02, 0.04),
  co2_soc_t               = c(-5.0, -3.0, -10.0),
  ghg_livestock_co2e_t    = c(37.92, 37.92, 70.41),
  ghg_pasture_soil_co2e_t = c(3.19, 2.46, 0.92),
  ghg_total_co2e_t        = c(41.11, 40.38, 71.33),
  ocpd_t_c_ha             = c(50.0, 55.0, 45.0),
  docpd_t_c_ha_yr         = c(0.22, 0.20, 0.18),
  nfert_kg_ha             = c(90.0, 110.0, 80.0)
)
px_past_out <- disaggregate_pasture_1km_to_100m(px_past, lum_sum_1km)
stopifnot(nrow(px_past_out) == 25L)
stopifnot(abs(sum(px_past_out$area_ha) - 25.0) < 1e-12)
stopifnot(abs(sum(px_past_out$lsu_total) - sum(lum_sum_1km$lsu_allocated)) < 1e-12)
stopifnot(abs(sum(px_past_out$ghg_total_co2e_t) - sum(lum_sum_1km$ghg_total_co2e_t)) < 1e-12)

tmp_cog_p <- tempfile(fileext = ".tif")
on.exit(unlink(tmp_cog_p, force = TRUE), add = TRUE)
rasterize_and_write_cog(px_past_out, value_cols = c("area_ha", "lsu_total", "ghg_total_co2e_t"),
                        out_path = tmp_cog_p, x_col = "x_100m_laea_m", y_col = "y_100m_laea_m", res = 100)
chk_p <- verify_raster_vs_table(tmp_cog_p, px_past_out, extensive_cols = c("area_ha", "lsu_total", "ghg_total_co2e_t"), rel_tol = 1e-4)
stopifnot(chk_p$max_rel_diff <= 1e-4)
cat(sprintf("  Pasture 100 m disaggregation & COG check PASSED (max rel diff %.2e)\n", chk_p$max_rel_diff))

cat("\n=== 4. Verify 1 km -> 100 m Cropland Disaggregation Conservation ===\n")
lum_cc <- load_lookup_csv(lum_crop_classes_csv, req_cols = c("lum_class", "mgmt_class"))
px_crop <- data.table(
  x_100m_laea_m = 4500000L + (0:9) * 100L,
  y_100m_laea_m = rep(2800000L, 10L),
  lum_class     = c(rep(2001L, 4L), rep(2004L, 6L))
)
px_crop[, `:=`(
  cell_100m_id = make_cell_100m_id(x_100m_laea_m, y_100m_laea_m),
  grid_100m_id = make_grid_id_100m(x_100m_laea_m, y_100m_laea_m),
  x_laea_m     = snap_1km_origin(x_100m_laea_m),
  y_laea_m     = snap_1km_origin(y_100m_laea_m)
)]
px_crop[, grid_id := make_grid_id_1km(x_laea_m, y_laea_m)]

fa_1km <- data.table(
  grid_id    = rep("1kmE4500N2800", 4L),
  mgmt_class = c("M1.rf", "M4.rf", "M5.ir", "OthAgr"),
  crop_code  = c("Whea", "Corn", "Corn", "OthAgr"),
  area_km2   = c(0.03, 0.04, 0.02, 0.01),
  yield_t_ha = c(4.5, 9.0, 11.0, NA_real_),
  nuts0_id   = "AT",
  year       = "2018"
)
fa_1km[, area_ha := area_km2 * 100]
crop_100_out <- disaggregate_cropland_1km_to_100m(px_crop, fa_1km, lum_cc)
stopifnot(abs(sum(crop_100_out$area_ha) - sum(fa_1km$area_ha)) < 1e-12)
stopifnot(abs(sum(crop_100_out$prod_t, na.rm = TRUE) - sum(fa_1km$area_ha * fa_1km$yield_t_ha, na.rm = TRUE)) < 1e-12)
cat("  Cropland 100 m disaggregation PASSED.\n")

cat("\nALL UNIFIED SPATIAL MAPPING & 100m RESOLUTION TESTS PASSED.\n")

