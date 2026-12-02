#!/usr/bin/env Rscript
# =============================================================================
# Full 7-Gate Verification Suite for:
#   1. Geometry, cell identity & raster template alignment (INSPIRE_Europe_buffer_1km.tif)
#   2. NUTS prefix hierarchy & CAPRI_NUTS country-prefix hygiene across all 37 countries
#   3. Disambiguated EPIC SimUID cross-source validation (LAMA_NUTS_EPIC_SimUID + EPIC_grass_simu_ref)
#   4. Disambiguated GLOBIOM SimUID attributes & country alignment
#   5. Multi-resolution grid contiguity & capacity bounds (2km, 5km, 10km, 50km, 100km)
#   6. Fractional crosswalk closure across entire ibiom_master_xwalk_1km_globiom.parquet
#   7. Deterministic 100 m <-> 1 km arithmetic & Pasture/Cropland 100 m COG conservation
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

cat("=== Gate 1: Geometry, Cell Identity & Template Raster Alignment ===\n")
check_file_hydrated(master_spatial_map_pq_path, check_magic = TRUE)
check_file_hydrated(master_xwalk_globiom_pq_path, check_magic = TRUE)

m <- as.data.table(arrow::read_parquet(master_spatial_map_pq_path))
req_m_cols <- c(
  "grid_id", "cell_1km_id", "x_laea_m", "y_laea_m", "x", "y",
  "inspire_1km_id", "eea_1km_id", "pnt_id",
  "epic_simu_id", "epic_simu_id_imputed", "epic_simu_imputed",
  "nuts0_id", "nuts1_id", "nuts2_id", "nuts3_id", "capri_nuts_id",
  "globiom_5arcmin_id", "globiom_simu_id", "globiom_luid", "globiom_country",
  "eea_2km_id", "eea_5km_id", "eea_10km_id", "eea_50km_id", "eea_100km_id", "eea_200km_id"
)
stopifnot(all(req_m_cols %in% names(m)))
assert_contract(m, "test/master_full", key_cols = "grid_id")
stopifnot(uniqueN(m$cell_1km_id) == nrow(m))
stopifnot(all(m$x == m$x_laea_m + 500))
stopifnot(all(m$y == m$y_laea_m + 500))
stopifnot(all(m$grid_id == make_grid_id_1km(m$x_laea_m, m$y_laea_m)))
stopifnot(!anyNA(m$epic_simu_id_imputed))

inspire_ref <- "../cascadinggamble-core/data/aux_files/INSPIRE_Europe_buffer_1km.tif"
if (file.exists(inspire_ref)) {
  r_buf <- terra::rast(inspire_ref)
  set.seed(42)
  sub_m <- m[!is.na(inspire_1km_id)][sample(.N, min(20000L, .N))]
  ext_buf <- terra::extract(r_buf, as.matrix(sub_m[, .(x, y)]))[, 1L]
  stopifnot(identical(as.integer(ext_buf), as.integer(sub_m$inspire_1km_id)))
  xy_eea <- terra::xyFromCell(r_buf, sub_m$eea_1km_id)
  stopifnot(all(xy_eea[, 1L] == sub_m$x & xy_eea[, 2L] == sub_m$y))
  cat(sprintf("  PASS: %s cells 1:1 unique; 20k/20k exact raster extract & xyFromCell match.\n",
              format(nrow(m), big.mark = ",")))
} else {
  cat(sprintf("  PASS: %s cells 1:1 unique (external INSPIRE tif not present; skipped raster spot extract).\n",
              format(nrow(m), big.mark = ",")))
}

cat("\n=== Gate 2: NUTS Prefix Hierarchy & CAPRI_NUTS Country Hygiene ===\n")
stopifnot(all(substr(m$nuts1_id, 1L, 2L) == m$nuts0_id))
stopifnot(all(substr(m$nuts2_id, 1L, 2L) == m$nuts0_id))
stopifnot(all(substr(m$nuts3_id, 1L, 2L) == m$nuts0_id))
stopifnot(all(substr(m$nuts3_2021_id, 1L, 4L) == m$nuts2_2021_id))

non_capri <- c("CH", "IS", "LI")
stopifnot(all(m[nuts0_id %in% non_capri]$capri_nuts_id == paste0(m[nuts0_id %in% non_capri]$nuts0_id, "000000")))
cap_check <- m[, .(n_pfx = uniqueN(substr(capri_nuts_id, 1L, 2L))), by = nuts0_id]
stopifnot(all(cap_check[nuts0_id != "RS"]$n_pfx == 1L))
stopifnot(all(substr(m[nuts0_id == "RS"]$capri_nuts_id, 1L, 2L) %in% c("CS", "KO")))
cat(sprintf("  PASS: 100%% NUTS0->NUTS3 hierarchy & single-country CAPRI prefixes across %d NUTS0 regions.\n",
            uniqueN(m$nuts0_id)))

cat("\n=== Gate 3: EPIC SimUID Cross-Source Validation ===\n")
lne_path <- file.path(INPUT_DIR, "mappings", "LAMA_NUTS_EPIC_SimUID.rds")
if (file.exists(lne_path)) {
  lne <- as.data.table(readRDS(lne_path))
  lne[, nuts0_lne := substr(NUTS_ID, 1L, 2L)]
  m_ep <- merge(
    m[epic_simu_imputed == FALSE, .(grid_id, nuts0_id, epic_simu_id)],
    unique(lne[, .(epic_simu_id = as.integer(EPIC_SimUID), nuts0_lne)]),
    by = "epic_simu_id"
  )
  agree <- mean(m_ep$nuts0_id == m_ep$nuts0_lne)
  stopifnot(agree >= 0.985)
  cat(sprintf("  PASS: Direct epic_simu_id country agreement vs LAMA_NUTS_EPIC_SimUID = %.2f%% (%s pairs).\n",
              100 * agree, format(nrow(m_ep), big.mark = ",")))
}
if (file.exists(epic_grass_ref_pq_path)) {
  egr <- as.data.table(arrow::read_parquet(epic_grass_ref_pq_path))
  n_hit <- sum(unique(egr$simu_id) %in% unique(m$epic_simu_id))
  stopifnot(n_hit == nrow(egr))
  cat(sprintf("  PASS: All %s EPIC_grass_simu_ref units resolve cleanly into master epic_simu_id.\n",
              format(n_hit, big.mark = ",")))
}

cat("\n=== Gate 4: GLOBIOM SimUID Attributes & Country Alignment ===\n")
xw <- as.data.table(arrow::read_parquet(master_xwalk_globiom_pq_path))
clkp <- fread(country_lookup_csv)
m_cl <- merge(m[terra_globiom == TRUE, .(nuts0_id, globiom_country)], clkp[, .(nuts0_id, globiom_region)], by = "nuts0_id")
cl_agree <- mean(m_cl$globiom_country == m_cl$globiom_region)
# 2026-11-27c keeps 1 km NUTS0 strict to NUTS3/ISO3C and 5-arcmin GLOB_country strict to GLOBIOM SimUs (~99.1% border-strip agreement)
stopifnot(cl_agree >= 0.990)

gf_path <- "../cascadinggamble-core/data/aux_files/GLOBIOM_full_mapping.rds"
if (file.exists(gf_path)) {
  gf <- as.data.table(readRDS(gf_path))
  gf[, globiom_simu_id := as.character(SimUID)]
  m_gf <- merge(
    unique(xw[terra_globiom == TRUE & !is.na(globiom_simu_id), .(globiom_simu_id, globiom_colrow30, globiom_altitude, globiom_slope, globiom_soil, globiom_aez)]),
    gf[, .(globiom_simu_id, ColRow30 = as.character(ColRow30), AltiClass = as.character(AltiClass), SlpClass = as.character(SlpClass), SoilClass = as.character(SoilClass), AezClass = fifelse(as.character(AezClass) %in% c("GLOB_NA", "NA", ""), NA_character_, as.character(AezClass)))],
    by = "globiom_simu_id"
  )
  eq_na <- function(a, b) all((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b))
  stopifnot(eq_na(m_gf$globiom_colrow30, m_gf$ColRow30))
  stopifnot(eq_na(m_gf$globiom_altitude, m_gf$AltiClass))
  stopifnot(eq_na(m_gf$globiom_slope, m_gf$SlpClass))
  stopifnot(eq_na(m_gf$globiom_soil, m_gf$SoilClass))
  stopifnot(eq_na(m_gf$globiom_aez, m_gf$AezClass))
  cat(sprintf("  PASS: %s GLOBIOM SimUIDs match ColRow30/Alti/Slp/Soil/AEZ 100%%; nuts0<->globiom_country=%.2f%%.\n",
              format(nrow(m_gf), big.mark = ","), 100 * cl_agree))
} else {
  cat(sprintf("  PASS: nuts0<->globiom_country=%.2f%%.\n", 100 * cl_agree))
}

cat("\n=== Gate 5: Multi-Resolution Grid Contiguity & Capacity Bounds ===\n")
for (k in c(2L, 5L, 10L, 50L, 100L)) {
  col_k <- paste0("eea_", k, "km_id")
  chk_k <- m[!is.na(get(col_k)), .(
    n_cells = .N,
    dx_km   = (max(x_laea_m) - min(x_laea_m)) / 1000 + 1,
    dy_km   = (max(y_laea_m) - min(y_laea_m)) / 1000 + 1
  ), by = col_k]
  stopifnot(max(chk_k$n_cells) <= k^2)
  stopifnot(max(chk_k$dx_km) <= k)
  stopifnot(max(chk_k$dy_km) <= k)
  cat(sprintf("  PASS %3dkm: max_cells=%5d (<=%5d), max_dx=%3.0f km, max_dy=%3.0f km\n",
              k, max(chk_k$n_cells), k^2, max(chk_k$dx_km), max(chk_k$dy_km)))
}

cat("\n=== Gate 6: Global Fractional Crosswalk Weight Closure ===\n")
share_sums <- xw[, .(s = sum(area_share_of_1km_cell)), by = grid_id]
max_xw_err <- max(abs(share_sums$s - 1.0))
stopifnot(all(xw$area_share_of_1km_cell >= 0))
stopifnot(max_xw_err < 1e-6)
cat(sprintf("  PASS: All %s mapped 1 km cells in GLOBIOM xwalk sum to 1.0 (max abs err %.2e).\n",
            format(nrow(share_sums), big.mark = ","), max_xw_err))
rm(m, xw, share_sums); gc(verbose = FALSE)

cat("\n=== Gate 7: 100 m <-> 1 km Arithmetic & Disaggregation Conservation ===\n")
pts_100 <- map_100m_xy_to_1km(
  c(4500050, 4500950, 6552000),
  c(2800050, 2800950, 5440800)
)
stopifnot(identical(pts_100$grid_100m_id, c("100mE45000N28000", "100mE45009N28009", "100mE65520N54408")))
stopifnot(identical(pts_100$grid_id, c("1kmE4500N2800", "1kmE4500N2800", "1kmE6552N5440")))
stopifnot(abs(pts_100$cell_100m_id[3L] - (65520 * 1e6 + 54408)) == 0)
stopifnot(identical(make_grid_id_res(4501000, 2809000, 10L), "10kmE450N280"))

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
  grid_id            = rep("1kmE4500N2800", 4L),
  mgmt_class         = c("M1.rf", "M4.rf", "M5.ir", "OthAgr"),
  crop_code          = c("Whea", "Corn", "Corn", "OthAgr"),
  area_km2           = c(0.03, 0.04, 0.02, 0.01),
  yield_t_ha         = c(4.5, 9.0, 11.0, NA_real_),
  n_fert_kg_ha       = c(80, 140, 160, 0),
  irri_water_mm      = c(0, 0, 120, 0),
  soc_t_c_ha         = c(35, 38, 40, 30),
  soc_flux_t_c_ha_yr = c(0.1, 0.2, 0.25, 0),
  nuts0_id           = "AT",
  year               = "2018"
)
fa_1km[, area_ha := area_km2 * 100]
crop_100_out <- disaggregate_cropland_1km_to_100m(px_crop, fa_1km, lum_cc)
stopifnot(abs(sum(crop_100_out$area_ha) - sum(fa_1km$area_ha)) < 1e-12)
stopifnot(abs(sum(crop_100_out$prod_t, na.rm = TRUE) - sum(fa_1km$area_ha * fa_1km$yield_t_ha, na.rm = TRUE)) < 1e-12)

lcat_crop <- load_lookup_csv(cropland_layer_catalogue_csv, req_cols = c("layer_key", "source_col", "variable_type"))
crop_sum_100 <- disaggregate_cropland_summary_1km_to_100m(px_crop, fa_1km, lum_cc, lcat_crop)
ref_px <- crop_100_out[, .(
  area_ha_ref    = sum(area_ha),
  yield_t_ha_ref = {
    ok <- crop_code != "OthAgr" & !is.na(yield_t_ha)
    if (any(ok)) stats::weighted.mean(yield_t_ha[ok], area_ha[ok]) else NA_real_
  }
), by = cell_100m_id]
cmp_100 <- merge(crop_sum_100, ref_px, by = "cell_100m_id")
stopifnot(nrow(cmp_100) == nrow(px_crop))
stopifnot(max(abs(cmp_100$area_ha - cmp_100$area_ha_ref)) < 1e-12)
stopifnot(max(abs(cmp_100$yield_t_ha - cmp_100$yield_t_ha_ref), na.rm = TRUE) < 1e-12)
cat(sprintf("  PASS: 100m<->1km round-trip, Pasture COG conservation (max rel diff %.2e), & Cropland 100m conservation.\n",
            chk_p$max_rel_diff))

cat("\nALL 7 SPATIAL MAPPING INTEGRITY & 100m RESOLUTION GATES PASSED.\n")
