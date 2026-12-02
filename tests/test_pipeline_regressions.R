#!/usr/bin/env Rscript
# =============================================================================
# Permanent unit & synthetic end-to-end regression suite covering Batch 1-3:
#   1. COG atomic .aux.xml & positional band_names fallback
#   2. Vectorized yield ordering check (1e-9 tolerance + violation detection)
#   3. Stage 07 active-cell filtering + M1.rf..M5.ir monotonicity clamp + fallback
#   4. Vectorized Stage 10 irrigation allocation without temp_eea
#   5. Vectorized Stage 11 production reconciliation & balance checks
#   6. Stage 12 outputs with temp_eea = NULL & opt-in country export flags FALSE
#   7. Year-matched Stage 08 (2000/2010/2018 QCL ZIP + +/-5y AQUASTAT) & resolve_irri_raster
#   8. Synthetic multi-year Pasture E2E (p07 -> p09 -> p10 -> p11 -> p12 -> p13 -> p15 -> p16)
#      + Cropland multi-year 16_run_report with empty irri_summary
#   9. Full R syntax parse sweep across repository
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(terra)
  library(sf)
  library(arrow)
  library(jsonlite)
  library(ggplot2)
  library(patchwork)
})

source("./codes/support/fun_contracts.R")
source("./codes/support/fun_pasture_contracts.R")
source("./codes/support/fun_area_balance_check.R")
source("./codes/support/fun_yield_ordering_check.R")
ensure_cascade_engine()

## 1. COG atomic .aux.xml & positional band_names fallback
tmp_tif <- tempfile(fileext = ".tif")
tmp_plain <- tempfile(fileext = ".tif")
tmp_gen <- tempfile(fileext = ".tif")
on.exit(unlink(c(
  tmp_tif, paste0(tmp_tif, ".aux.xml"),
  tmp_plain,
  tmp_gen, paste0(tmp_gen, ".aux.xml")
), force = TRUE), add = TRUE)

r <- terra::rast(nrows = 4, ncols = 4, nlyrs = 2, xmin = 4500000, xmax = 4504000, ymin = 2800000, ymax = 2804000, crs = "EPSG:3035", vals = 1)
names(r) <- c("Whea_M1.rf", "OthAgr_OthAgr")
write_cog_raster(r, tmp_tif)
r_plain <- terra::rast(tmp_tif)
terra::writeRaster(r_plain, tmp_plain, overwrite = TRUE)
r_gen <- terra::rast(tmp_plain)
names(r_gen) <- c("lyr.1", "lyr.2")
terra::writeRaster(r_gen, tmp_gen, filetype = "COG", datatype = "FLT4S", NAflag = -9999, overwrite = TRUE)
tbl_chk <- data.table(Whea_M1.rf = rep(1, 16), OthAgr_OthAgr = rep(1, 16))
res_chk <- suppressWarnings(verify_raster_vs_table(
  tmp_gen, tbl_chk,
  extensive_cols = c("Whea_M1.rf", "OthAgr_OthAgr"),
  band_names = c("Whea_M1.rf", "OthAgr_OthAgr")
))
stopifnot(res_chk$max_rel_diff < 1e-6)
cat("PASS [1] write_cog_raster atomic .aux.xml & verify_raster_vs_table index fallback\n")

## 1b. Geospatial I/O contract (Principles 8 & 9): read_geo_raster, overviews <= blocksize, units, read-back failure guards
reset_geo_io_registry()
tmp_big_cog <- tempfile(fileext = ".tif")
tmp_bad_crs <- tempfile(fileext = ".tif")
tmp_no_crs  <- tempfile(fileext = ".tif")
tmp_plain_b <- tempfile(fileext = ".tif")
tmp_ovr_ext <- paste0(tmp_big_cog, ".ovr")
on.exit(unlink(c(tmp_big_cog, tmp_ovr_ext, tmp_bad_crs, tmp_no_crs, tmp_plain_b), force = TRUE), add = TRUE)

r_big <- terra::rast(nrows = 600, ncols = 600, xmin = 4000000, xmax = 4600000, ymin = 2000000, ymax = 2600000, crs = "EPSG:3035")
terra::values(r_big) <- seq_len(terra::ncell(r_big)) %% 100
r_big2 <- r_big * 0.5
s_big <- c(r_big, r_big2)
names(s_big) <- c("area_ha", "forage_dm_t")
write_cog_raster(
  s_big, tmp_big_cog,
  datatype            = "FLT4S",
  nodata              = -9999,
  overview_resampling = "AVERAGE",
  blocksize           = 256L,
  predictor           = "2",
  band_units          = c("ha", "t DM/yr")
)
desc_big <- terra::describe(tmp_big_cog)
stopifnot(
  any(grepl("LAYOUT=COG", desc_big, fixed = TRUE)),
  any(grepl("COMPRESSION=DEFLATE", desc_big, fixed = TRUE)),
  any(grepl("PREDICTOR=2", desc_big, fixed = TRUE)),
  any(grepl("AREA_OR_POINT=Area", desc_big, fixed = TRUE)),
  sum(grepl("Block=256x256", desc_big, fixed = TRUE)) == 2L,
  sum(grepl("Overviews:.*150x150", desc_big)) == 2L,
  !file.exists(tmp_ovr_ext)
)
r_checked <- read_geo_raster(tmp_big_cog, expected_crs = "EPSG:3035", expected_res = c(1000, 1000), label = "test_cog_big")
stopifnot(
  identical(get_cog_band_units(tmp_big_cog), c("ha", "t DM/yr")),
  identical(names(r_checked), c("area_ha", "forage_dm_t")),
  !file.exists(paste0(tmp_big_cog, ".aux.json")),
  !file.exists(paste0(tmp_big_cog, ".aux.xml"))
)
gio <- get_geo_io_manifest()
stopifnot(length(gio$geo_files_read) == 1L, length(gio$geo_files_written) >= 1L)

## Disk-streaming 100-band COG (> 2e7 cells) via VRT -> GDAL COG translate
tmp_stream_cog <- tempfile(fileext = ".tif")
on.exit(unlink(c(tmp_stream_cog, paste0(tmp_stream_cog, c(".aux.json", ".aux.xml", ".ovr"))), force = TRUE), add = TRUE)
dt_stream <- data.table(
  grid_id  = c("1kmE4000N2500", "1kmE4499N2999"),
  x_laea_m = c(4000000, 4499000),
  y_laea_m = c(2500000, 2999000)
)
stream_cols <- c("Cropland", paste0("Cropland_M1.rf_C", sprintf("%02d", 1:99)))
for (sc in stream_cols) dt_stream[, (sc) := c(5.0, 7.5)]
rasterize_and_write_cog(
  dt_stream,
  value_cols          = stream_cols,
  out_path            = tmp_stream_cog,
  res                 = 1000,
  crs                 = "EPSG:3035",
  datatype            = "FLT4S",
  nodata              = -9999,
  overview_resampling = "AVERAGE",
  blocksize           = 256L,
  predictor           = "2",
  band_units          = "ha"
)
r_str_chk <- terra::rast(tmp_stream_cog)
stopifnot(
  identical(names(r_str_chk), stream_cols),
  all(get_cog_band_units(tmp_stream_cog) == "ha"),
  any(grepl("LAYOUT=COG", terra::describe(tmp_stream_cog), fixed = TRUE)),
  !file.exists(paste0(tmp_stream_cog, ".aux.json")),
  !file.exists(paste0(tmp_stream_cog, ".aux.xml"))
)

## Reject wrong CRS / missing CRS in read_geo_raster
r_wgs <- terra::rast(nrows = 4, ncols = 4, xmin = 10, xmax = 14, ymin = 46, ymax = 50, crs = "EPSG:4326", vals = 1)
terra::writeRaster(r_wgs, tmp_bad_crs, overwrite = TRUE)
err_crs <- tryCatch({ read_geo_raster(tmp_bad_crs, expected_crs = "EPSG:3035"); FALSE }, error = function(e) TRUE)
stopifnot(isTRUE(err_crs))

r_nil <- terra::rast(nrows = 4, ncols = 4, xmin = 4000000, xmax = 4004000, ymin = 2000000, ymax = 2004000, crs = "", vals = 1)
terra::writeRaster(r_nil, tmp_no_crs, overwrite = TRUE)
err_nil <- tryCatch({ read_geo_raster(tmp_no_crs, expected_crs = "EPSG:3035"); FALSE }, error = function(e) TRUE)
stopifnot(isTRUE(err_nil))

## verify_cog_readback rejects plain GTiff without COG layout / overviews
terra::writeRaster(r_big, tmp_plain_b, overwrite = TRUE)
err_rb <- tryCatch({ verify_cog_readback(tmp_plain_b, r_big, datatype = "FLT4S", nodata = -9999, blocksize = 256L); FALSE }, error = function(e) TRUE)
stopifnot(isTRUE(err_rb))
cat("PASS [1b] Geospatial I/O read/write contracts, internal overviews <= 256, unit round-trip & read-back guards\n")

## 2. Vectorized test_yield_ordering (tolerance + violation detection)
yo_ok <- rbind(
  data.table(grid_id = c("g1", "g2"), crop_code = c("BeaD", "Whea"), mgmt_class = c("M5.rf", "M5.rf"), yield_t_ha = c(5.0, 6.0)),
  data.table(grid_id = c("g1", "g2"), crop_code = c("BeaD", "Whea"), mgmt_class = c("M3.rf", "M3.rf"), yield_t_ha = c(5.0 + 1e-12, 5.5))
)
stopifnot(nrow(test_yield_ordering(yo_ok)) == 0L)
yo_bad <- rbind(yo_ok, data.table(grid_id = "g2", crop_code = "Whea", mgmt_class = "M1.rf", yield_t_ha = 5.8))
v_bad <- suppressWarnings(test_yield_ordering(yo_bad))
stopifnot(nrow(v_bad) == 1L, identical(v_bad$grid_id, "g2"))
cat("PASS [2] vectorized test_yield_ordering tolerance & violation detection\n")

## 3. Stage 07 active-cell filtering + M1.rf..M5.ir monotonicity clamp + fallback recording
e07 <- new.env(parent = globalenv())
e07$curr_nuts0 <- "AT"; e07$curr_year <- "2000"
e07$curr_fallbacks <- list()
e07$extra_vars <- c("n_fert_kg_ha", "irri_water_mm", "soc_t_c_ha", "soc_flux_t_c_ha_yr")
e07$crosswalk_vars <- c("soc_t_c_ha", "soc_flux_t_c_ha_yr")
e07$epic_crop_mapping_r_path <- tempfile(fileext = ".R") # non-existent -> crop_lookup fallback
e07$crop_crosswalk_epic_csv <- "./codes/support/dictionaries/crop_crosswalk_epic.csv"
e07$crop_lookup <- data.table(crop_code = "Whea", crop_label = "Wheat", crop_group = "Wheat", epic_alias = NA_character_, is_residual = FALSE)
e07$curr_grid <- data.table(
  grid_id = c("g_active", "g_noncrop"),
  epic_simu_id = c("1", "2"),
  epic_simu_id_imputed = c("1", "2"),
  globiom_simu_id = c("10", "20"),
  terra_globiom = c(TRUE, TRUE)
)
e07$unique_grid_ids <- "g_active"
e07$shared_epic_yields <- data.table(
  simu_id = c("1", "1", "2"),
  mgmt_class = c("M1.rf", "M3.rf", "M1.rf"),
  epic_crop_code = c("Whea", "Whea", "Whea"),
  yield_t_ha = c(5.0, 4.2, 3.0) # intentional inversion M3.rf < M1.rf
)
e07$shared_epic_vars <- data.table(
  simu_id = "1", mgmt_class = "M1.rf", epic_crop_code = "Whea",
  n_fert_kg_ha = 80, irri_water_mm = 0, soc_t_c_ha = 30, soc_flux_t_c_ha_yr = 0.1
)
e07$shared_globiom_yields <- data.table(simu_id = character(), mgmt_class = character(), crop_code = character(), yield_t_ha = numeric())
e07$shared_globiom_vars <- data.table(simu_id = character(), mgmt_class = character(), crop_code = character())
e07$save_priors <- data.table(grid_id = "g_active", Whea = 0.8, OthAgr = 0.2)
sys.source("./codes/07_load_epic.R", envir = e07)
stopifnot(identical(unique(e07$final_yields$grid_id), "g_active"))
stopifnot(nrow(test_yield_ordering(e07$final_yields)) == 0L)
fb_kinds_07 <- vapply(e07$curr_fallbacks, `[[`, character(1), "kind")
stopifnot(
  "epic_yield_monotonicity_clamp" %in% fb_kinds_07,
  "epic_mgmt_yield_interpolated" %in% fb_kinds_07
)
cat("PASS [3] Stage 07 active-cell filter + monotonicity clamp + fallback log\n")

## 4. Vectorized Stage 10 irrigation allocation without temp_eea
tmp_ir_rast <- tempfile(fileext = ".tif")
on.exit(unlink(tmp_ir_rast, force = TRUE), add = TRUE)
r_ir <- terra::rast(nrows = 3, ncols = 3, xmin = 4500000, xmax = 4503000, ymin = 2800000, ymax = 2803000, crs = "EPSG:3035", vals = c(95, 55, 5, 0, 0, 0, 0, 0, 0))
terra::writeRaster(r_ir, tmp_ir_rast, overwrite = TRUE)
e10 <- new.env(parent = globalenv())
e10$irri_raster_path <- tmp_ir_rast
e10$INPUT_DIR <- "input"; e10$SHARED_INPUT_DIR <- "input"
e10$curr_year <- "2000"
e10$temp_eea <- NULL
g_ir <- make_grid_id_1km(c(4500000, 4501000, 4502000), c(2802000, 2802000, 2802000))
e10$crop_area <- data.table(grid_id = g_ir, x_laea_m = c(4500000, 4501000, 4502000), y_laea_m = rep(2802000, 3), area_km2 = rep(1.0, 3))
e10$unique_grid_ids <- g_ir
e10$area_alloc <- data.table(grid_id = rep(g_ir, 4), crop_code = rep(c("OthAgr", "Barl", "Whea", "Corn"), each = 3), area_km2 = rep(0.4, 12))
e10$targets_irri <- dplyr::tibble(crop_code = c("Whea", "Corn"), target_irri_km2 = c(0.5, 0.2))
# Point resolve_irri_raster to our test raster inside e10
e10$resolve_irri_raster <- function(...) tmp_ir_rast
sys.source("./codes/10_irri_matching.R", envir = e10)
stopifnot(all(c("crop_code", "grid_id", "irri_area_km2") %in% names(e10$result_irri)))
stopifnot(!"OthAgr" %in% e10$result_irri$crop_code)
stopifnot(abs(sum(e10$result_irri$irri_area_km2[e10$result_irri$crop_code == "Barl"])) < 1e-12)
stopifnot(abs(sum(e10$result_irri$irri_area_km2[e10$result_irri$crop_code == "Whea"]) - 0.5) < 1e-6)
stopifnot(abs(sum(e10$result_irri$irri_area_km2[e10$result_irri$crop_code == "Corn"]) - 0.2) < 1e-6)
stopifnot(!exists("irri_res", envir = e10, inherits = FALSE))
cat("PASS [4] vectorized Stage 10 irrigation without temp_eea\n")

## 5. Vectorized Stage 11 production reconciliation
e11 <- new.env(parent = globalenv())
e11$temp_lum <- data.table(grid_id = c("g1", "g1", "g2"), lum_class = c(2001L, 2003L, 2004L), area_km2 = c(0.2, 0.3, 0.5))
e11$lum_crop_classes <- load_lookup_csv("codes/support/dictionaries/lum_crop_classes.csv")
e11$area_alloc <- data.table(grid_id = c("g1", "g1", "g2", "g2"), crop_code = c("Whea", "OthAgr", "Whea", "OthAgr"), area_km2 = c(0.4, 0.1, 0.3, 0.2))
e11$other_agri_res <- data.table(grid_id = c("g1", "g2"), oth_agr_km2 = c(0.1, 0.2))
e11$crop_area <- data.table(grid_id = c("g1", "g2"), area_km2 = c(0.5, 0.5))
e11$result_irri <- dplyr::tibble(grid_id = c("g1", "g2"), crop_code = c("Whea", "Whea"), irri_area_km2 = c(0.1, 0.0))
e11$final_yields <- data.table::CJ(grid_id = c("g1", "g2"), crop_code = "Whea", mgmt_class = c("M1.rf", "M3.rf", "M4.rf", "M5.ir"))
e11$final_yields[, `:=`(yield_t_ha = c(3, 4, 5, 6, 3, 4, 5, 6), n_fert_kg_ha = 100, irri_water_mm = 10, soc_t_c_ha = 30, soc_flux_t_c_ha_yr = 0.1)]
e11$targets_prod <- dplyr::tibble(crop_code = "Whea", target_prod_kt = 0.35)
e11$targets_area <- dplyr::tibble(crop_code = "Whea", target_area_km2 = 0.7)
e11$ds_targets <- data.frame(year = "2000", crop_code = "Whea", target_area_km2 = 0.7, stringsAsFactors = FALSE)
e11$scale_vars <- c("n_fert_kg_ha", "irri_water_mm", "soc_flux_t_c_ha_yr")
e11$extra_vars <- c(e11$scale_vars, "soc_t_c_ha")
e11$curr_nuts0 <- "NL"; e11$curr_year <- "2000"; e11$country_label <- "Netherlands"
sys.source("./codes/11_production_matching.R", envir = e11)
prod_t <- sum(e11$final_alloc[crop_code == "Whea"]$area_km2 * 100 * e11$final_alloc[crop_code == "Whea"]$yield_t_ha)
stopifnot(abs(prod_t - 350) < 1e-6, abs(sum(e11$final_alloc$area_km2) - 1.0) < 1e-12)
cat("PASS [5] vectorized Stage 11 production matching\n")

## 6. Stage 12 with temp_eea = NULL & opt-in flags FALSE
tag12 <- sprintf("test_reg12_%d", Sys.getpid())
out12 <- file.path("output", tag12)
on.exit(unlink(out12, recursive = TRUE, force = TRUE), add = TRUE)
e12 <- new.env(parent = globalenv())
e12$RESULT_TAG <- tag12
e12$EXPORT_CROPLAND_SPATIAL <- TRUE
e12$EXPORT_COUNTRY_GPKG <- FALSE
e12$EXPORT_COUNTRY_1KM_MULTIBAND_COG <- FALSE
e12$EXPORT_COUNTRY_100M_PARQUET <- FALSE
e12$EXPORT_CROPLAND_100M_PER_CROP <- FALSE
e12$OUTPUT_RESOLUTION <- c("1km", "100m")
e12$cropland_layer_catalogue_csv <- "./codes/support/dictionaries/cropland_layer_catalogue.csv"
e12$lum_crop_classes <- load_lookup_csv("codes/support/dictionaries/lum_crop_classes.csv")
e12$curr_nuts0 <- "AT"; e12$curr_year <- "2000"
e12$temp_eea <- NULL
xs12 <- c(4500000, 4501000)
ys12 <- c(2800000, 2800000)
g12 <- make_grid_id_1km(xs12, ys12)
e12$crop_area <- data.table(grid_id = g12, x_laea_m = xs12, y_laea_m = ys12, area_km2 = c(0.5, 0.5))
e12$final_alloc <- data.table(
  grid_id = c(g12, g12), mgmt_class = c("M1.rf", "M1.rf", "M3.rf", "M3.rf"),
  crop_code = c("Whea", "Whea", "Corn", "Corn"),
  area_km2 = c(0.2, 0.2, 0.3, 0.3), area_ha = c(20, 20, 30, 30),
  yield_t_ha = c(4, 4, 8, 8), n_fert_kg_ha = c(80, 80, 140, 140),
  irri_water_mm = c(0, 0, 20, 20), soc_t_c_ha = c(30, 30, 32, 32), soc_flux_t_c_ha_yr = c(0.1, 0.1, -0.1, -0.1),
  nuts0_id = "AT", year = "2000"
)
e12$curr_crop_pixels_100m <- map_100m_xy_to_1km(c(4500000, 4500100, 4501000, 4501100), rep(2800000, 4))[, .(
  cell_100m_id, grid_100m_id, grid_id, x_100m_laea_m, y_100m_laea_m, x_laea_m, y_laea_m,
  lum_class = c(2001L, 2003L, 2001L, 2003L)
)]
sys.source("./codes/12_country_outputs.R", envir = e12)
cdir12 <- file.path(out12, "country_res")
stopifnot(
  file.exists(file.path(cdir12, sprintf("%s_cropland_1km_AT_2000.parquet", tag12))),
  file.exists(file.path(cdir12, sprintf("%s_cropland_summary_100m_AT_2000.tif", tag12))),
  !file.exists(file.path(cdir12, sprintf("%s_cropland_area_ha_1km_AT_2000.gpkg", tag12))),
  !file.exists(file.path(cdir12, sprintf("%s_cropland_area_ha_1km_AT_2000.tif", tag12))),
  !file.exists(file.path(cdir12, sprintf("%s_cropland_summary_100m_AT_2000.parquet", tag12)))
)
cat("PASS [6] Stage 12 with temp_eea = NULL & opt-in export flags FALSE\n")

## 7. Year-matched Stage 08 + resolve_irri_raster
tmp_aq <- tempfile(fileext = ".csv")
tmp_ir_dir <- tempfile("mock_irri_")
dir.create(file.path(tmp_ir_dir, "irrigation_Bonn"), recursive = TRUE)
writeLines(c(
  "Area,Variable,Year,Value",
  "Germany,Harvested irrigated temporary crop area: Wheat,2000,40",
  "Germany,Harvested irrigated temporary crop area: Wheat,2010,50",
  "Germany,Harvested irrigated temporary crop area: Wheat,2016,60"
), tmp_aq)
writeLines("x", file.path(tmp_ir_dir, "irrigation_Bonn", "Total_IR_A_2010.tif"))
writeLines("x", file.path(tmp_ir_dir, "irrigation_Bonn", "Total_IR_A_2018.tif"))
on.exit(unlink(c(tmp_aq, tmp_ir_dir), recursive = TRUE, force = TRUE), add = TRUE)

res_yrs <- list(); aq_yrs <- list()
for (yr in c("2000", "2010", "2018")) {
  e08 <- new.env(parent = globalenv())
  e08$INPUT_DIR <- "input"; e08$SHARED_INPUT_DIR <- "input"
  e08$faostat_raw_dir <- "input/targets/pasture/faostat_raw"
  e08$faostat_crop_targets_path <- "input/targets/faostat_avg_1998_2002.rds"
  e08$aquastat_irri_path <- tmp_aq
  e08$GLOBIOM_targets <- FALSE
  e08$curr_nuts0 <- "DE"; e08$curr_year <- yr; e08$faostat_country <- "Germany"
  e08$crop_mapping <- data.table(CAPRI = "SWHE", FAO = "Wheat", GLOBIOM = "Whea")
  e08$aquastat_crosswalk <- data.table(aquastat_item = "Wheat", crop_code = "Whea", mapping_tier = "direct")
  e08$final_yields <- data.table(grid_id = "g1", crop_code = "Whea", yield_t_ha = 6.0)
  e08$save_priors <- data.table(grid_id = "g1", Whea = 1.0, OthAgr = 0.0)
  e08$crop_area <- data.table(grid_id = "g1", area_km2 = 1.0)
  e08$col_sums_temp <- data.table(Whea = 100, OthAgr = 0)
  sys.source("./codes/08_prepare_targets.R", envir = e08)
  res_yrs[[yr]] <- e08$targets_area$target_area_km2[1]
  aq_yrs[[yr]]  <- e08$targets_irri$target_irri_km2[1]
}
stopifnot(res_yrs[["2000"]] != res_yrs[["2010"]], res_yrs[["2010"]] != res_yrs[["2018"]], res_yrs[["2018"]] > 0)
stopifnot(abs(aq_yrs[["2000"]] - 400) < 1e-6, abs(aq_yrs[["2010"]] - 500) < 1e-6, abs(aq_yrs[["2018"]] - 600) < 1e-6)
stopifnot(
  identical(basename(resolve_irri_raster("2000", tmp_ir_dir, tmp_ir_dir)), "Total_IR_A_2010.tif"),
  identical(basename(resolve_irri_raster("2010", tmp_ir_dir, tmp_ir_dir)), "Total_IR_A_2010.tif"),
  identical(basename(resolve_irri_raster("2018", tmp_ir_dir, tmp_ir_dir)), "Total_IR_A_2018.tif"),
  identical(basename(resolve_irri_raster("2019", tmp_ir_dir, tmp_ir_dir)), "Total_IR_A_2010.tif")
)
cat("PASS [7] year-matched Stage 08 (FAOSTAT 2000/2010/2018 + +/-5y AQUASTAT) & resolve_irri_raster\n")

## 8. Synthetic Multi-Year Pasture E2E (p07 -> p09 -> p10 -> p11 -> p12 -> p13 -> p15 -> p16)
##    + empty-irri multi-year Cropland 16_run_report
tag_e2e <- sprintf("test_reg_e2e_%d", Sys.getpid())
out_e2e <- file.path("output", tag_e2e)
tmp_pq_xwalk <- tempfile(fileext = ".parquet")
on.exit({
  unlink(out_e2e, recursive = TRUE, force = TRUE)
  unlink(tmp_pq_xwalk, force = TRUE)
}, add = TRUE)

for (sub in c("", "aggregated", "simu_res", "country_res", "raster_res/1km", "raster_res/100m", "plot", "report")) {
  dir.create(file.path(out_e2e, sub), recursive = TRUE, showWarnings = FALSE)
}

ep <- new.env(parent = globalenv())
ep$PASTURE_RESULT_TAG <- tag_e2e
ep$INPUT_DIR <- "input"
ep$LIVESTOCK_ACCOUNTING_SOURCE <- "faostat"
ep$FAOSTAT_EMISSION_SOURCE <- "FAO TIER 1"
ep$USE_EUROSTAT_PRIORS <- TRUE
ep$GWP_VERSION <- "AR6"
ep$EXPORT_PASTURE_SPATIAL <- TRUE
ep$EXPORT_COUNTRY_GPKG <- FALSE
ep$EXPORT_COUNTRY_1KM_MULTIBAND_COG <- FALSE
ep$EXPORT_COUNTRY_100M_PARQUET <- FALSE
ep$OUTPUT_RESOLUTION <- c("1km", "100m")
ep$lum_grass_map <- 15:25
ep$pasture_band_catalogue_csv <- "./codes/support/dictionaries/pasture_band_catalogue.csv"
ep$pasture_constants_csv <- "./codes/support/dictionaries/pasture_reference_constants.csv"
ep$pasture_constants <- load_pasture_constants(ep$pasture_constants_csv)
ep$gwp_pair <- resolve_gwp("AR6", ep$pasture_constants)
ep$band_catalogue <- load_lookup_csv(ep$pasture_band_catalogue_csv, req_cols = c("band_index", "band_name", "variable_type", "unit", "datatype", "nodata"), key_cols = "band_name")
ep$lum_grass_legend <- load_lookup_csv("./codes/support/dictionaries/lum_grass_classes.csv", req_cols = c("lum_class", "grazing_mode"), key_cols = "lum_class")
ep$manifest_ledger <- list()
ep$manifest_fallbacks <- list()

ep$country_grid <- data.frame(
  nuts0_id = c("AT", "AT"), year = c("2000", "2018"),
  country_label = c("Austria", "Austria"), stringsAsFactors = FALSE
)

# Mock crosswalk with 1 coastal boundary cell having SimUID == "0" (terra_globiom = FALSE)
g_p <- make_grid_id_1km(c(4500000, 4501000), c(2800000, 2800000))
xw_mock <- data.table(
  grid_id = c(g_p[1], g_p[1], g_p[2]),
  nuts0_id = c("AT", "AT", "AT"),
  globiom_simu_id = c("10", "0", "20"),
  globiom_luid = c("L1", "L0", "L2"),
  globiom_country = c("Austria", "Austria", "Austria"),
  area_share_of_1km_cell = c(0.9, 0.1, 1.0),
  terra_globiom = c(TRUE, FALSE, TRUE)
)
arrow::write_parquet(xw_mock, tmp_pq_xwalk)
ep$master_xwalk_globiom_pq_path <- tmp_pq_xwalk

man_p <- list(
  run_id = tag_e2e, domain = "pasture", git_commit = "test123", git_branch = "iBIOM_v2",
  git_dirty = TRUE, engine_cascade_core = list(version = "0.1.0", source = "vendored", path = "external/cascade-core", commit = "b009b01", dirty = FALSE)
)
save_rds_atomic(man_p, file.path(out_e2e, "pasture_run_manifest.rds"))
write_lines_atomic(jsonlite::toJSON(man_p, auto_unbox = TRUE, pretty = TRUE), file.path(out_e2e, "pasture_run_manifest.json"))

## Verify p05 zero-pasture country skip (MT pattern) before E2E country runs
tmp_lum_mt <- tempfile(fileext = ".tif")
on.exit(unlink(tmp_lum_mt, force = TRUE), add = TRUE)
r_mt <- terra::rast(nrows = 10, ncols = 10, xmin = 4500000, xmax = 4501000, ymin = 2800000, ymax = 2801000, crs = "EPSG:3035", vals = 2001L)
terra::writeRaster(r_mt, tmp_lum_mt, overwrite = TRUE)
ep_mt <- new.env(parent = globalenv())
ep_mt$lum_file <- tmp_lum_mt
ep_mt$curr_grid <- data.table(grid_id = g_p[1], x_laea_m = 4500000, y_laea_m = 2800000, simu_id = "101", nuts2_id = "MT00")
ep_mt$lum_grass_map <- 15:25
ep_mt$OUTPUT_RESOLUTION <- c("1km", "100m")
ep_mt$curr_nuts0 <- "MT"; ep_mt$curr_year <- "2018"
ep_mt$curr_fallbacks <- list(); ep_mt$curr_ledger <- list()
sys.source("./codes/pasture/p05_prepare_pasture_startmap.R", envir = ep_mt)
stopifnot(isTRUE(ep_mt$skip_zero_pasture),
          length(ep_mt$curr_fallbacks) == 1L,
          identical(ep_mt$curr_fallbacks[[1L]]$kind, "excluded_country_zero_pasture_lum"))

for (k in seq_len(nrow(ep$country_grid))) {
  ep$curr_nuts0 <- ep$country_grid$nuts0_id[k]
  ep$curr_year  <- ep$country_grid$year[k]
  ep$country_label <- ep$country_grid$country_label[k]
  ep$lum_file   <- sprintf("ibiom_LUM_europe_100m_%s.tif", ep$curr_year)
  ep$curr_ledger <- list()
  ep$curr_fallbacks <- list()
  ep$res_file <- pasture_country_rds_path(tag_e2e, ep$curr_nuts0, ep$curr_year)
  ep$temp_pasture <- data.table(
    grid_id = g_p, x_laea_m = c(4500000, 4501000), y_laea_m = c(2800000, 2800000),
    simu_id = c("101", "102"), nuts2_id = c("AT11", "AT12"),
    lum_class = c(15L, 19L), area_ha = c(2, 2), area_km2 = c(0.02, 0.02)
  )
  ep$start_area_ha <- 4
  ep$curr_pasture_pixels_100m <- map_100m_xy_to_1km(c(4500000, 4500100, 4501000, 4501100), rep(2800000, 4))[, .(
    cell_100m_id, grid_100m_id, grid_id, x_100m_laea_m, y_100m_laea_m, x_laea_m, y_laea_m,
    lum_class = c(15L, 15L, 19L, 19L)
  )]
  ep$EPIC_grass_params <- data.table(
    simu_id = "101", lum_class = 15L, yldf_t_dm_ha = 4.0, ocpd_t_c_ha = 50,
    docpd_t_c_ha_yr = 0.2, nfert_kg_ha = 60, fco_kg_c_ha = 100, rsdc_kg_c_ha = 200,
    nfert_org_est_kg_ha = 30, nfert_synth_est_kg_ha = 30, grazing_mode = "grazed"
  )
  ep$epic_eu_means <- data.table(
    lum_class = c(15L, 19L), yldf_eu = c(4.0, 5.0), ocpd_eu = c(50, 55),
    docpd_eu = c(0.2, 0.1), nfert_eu = c(60, 80), fco_eu = c(100, 100), rsdc_eu = c(200, 200),
    nfert_org_est_kg_ha_eu = c(30, 40), nfert_synth_est_kg_ha_eu = c(30, 40)
  )
  ep$curr_accounts <- data.table(
    species = c("dairy_cattle", "non_dairy_cattle", "sheep", "goats"),
    heads = c(40, 30, 20, 10), lsu = c(40, 24, 2, 1), lsu_per_head = c(1.0, 0.8, 0.1, 0.1),
    milk_t = c(240, 0, 1, 0.5), meat_t = c(2, 4, 0.4, 0.2),
    milk_t_head = c(6, 0, 0.05, 0.05), meat_t_head = c(0.05, 4/30, 0.02, 0.02),
    ch4_enteric_t_head = 0.05, ch4_manure_mgt_t_head = 0.01,
    n2o_manure_mgt_dir_t_head = 0.001, n2o_manure_mgt_ind_t_head = 0.0002,
    n2o_pasture_prp_dir_t_head = 0.001, n2o_pasture_prp_ind_t_head = 0.0002,
    n2o_manure_apl_dir_t_head = 0.0005, n2o_manure_apl_ind_t_head = 0.0001,
    n_excreted_kg_head = 50, n_left_on_pasture_kg_head = 20,
    n_treated_mms_kg_head = 30, n_applied_soils_kg_head = 25,
    ch4_enteric_unfccc_t_head = 0.05, ch4_manure_mgt_unfccc_t_head = 0.01,
    n2o_manure_mgt_dir_unfccc_t_head = 0.001,
    ch4_enteric_t = c(2.0, 1.5, 1.0, 0.5), ch4_manure_mgt_t = c(0.4, 0.3, 0.2, 0.1),
    n2o_pasture_prp_total_t = c(0.048, 0.036, 0.024, 0.012), n_excreted_total_kg = c(2000, 1500, 1000, 500)
  )
  ep$curr_eurostat_lsk <- data.table(
    nuts2_id = c("AT11", "AT12", "AT11", "AT12"),
    species  = c("dairy_cattle", "dairy_cattle", "non_dairy_cattle", "non_dairy_cattle"),
    heads_fss = c(30, 10, 10, 20)
  )
  ep$curr_eurostat_milk <- if (k == 1L) {
    data.table(nuts2_id = c("AT11", "AT12"), milk_cow_t_eurostat = c(190, 50))
  } else {
    data.table(nuts2_id = character(), milk_cow_t_eurostat = numeric())
  }
  ep$curr_eurostat_mfa  <- data.table(mfa_grazed_biomass_dm_t = 300, mfa_fodder_crops_dm_t = 100)
  for (st in c("p07_load_epic_grass.R", "p09_livestock_disaggregation.R",
               "p10_milk_meat_production.R", "p11_emissions_accounting.R", "p12_country_outputs.R")) {
    sys.source(file.path("./codes/pasture", st), envir = ep)
  }
  stopifnot(
    !file.exists(file.path(out_e2e, "country_res", sprintf("%s_pasture_1km_AT_%s.tif", tag_e2e, ep$curr_year))),
    !file.exists(file.path(out_e2e, "country_res", sprintf("%s_pasture_100m_AT_%s.parquet", tag_e2e, ep$curr_year))),
    file.exists(file.path(out_e2e, "country_res", sprintf("%s_pasture_100m_AT_%s.tif", tag_e2e, ep$curr_year)))
  )
}
# Simulate pre-existing saved RDS with permuted column order in species_lum_alloc (HU vs IE on /mnt/wdrv)
rds1_p <- pasture_country_rds_path(tag_e2e, "AT", "2000")
pkg1 <- readRDS(rds1_p)
data.table::setcolorder(pkg1$species_lum_alloc, rev(names(pkg1$species_lum_alloc)))
save_rds_atomic(pkg1, rds1_p)
sys.source("./codes/pasture/p13_summarise.R", envir = ep)
sys.source("./codes/pasture/p15_aggregate_simu_lu.R", envir = ep)
sys.source("./codes/pasture/p16_run_report.R", envir = ep)

simu_p15 <- readRDS(file.path(out_e2e, "simu_res", sprintf("%s_pasture_simu_res.rds", tag_e2e)))
stopifnot("0" %in% as.character(simu_p15$globiom_simu$globiom_simu_id))
stopifnot(abs(simu_p15$globiom_simu[globiom_simu_id == "0"]$area_ha[1] - 0.2) < 1e-6) # 2 ha * 0.1 share = 0.2 ha per yr
p_rep <- readRDS(file.path(out_e2e, "report", "pasture_report_objects.rds"))
stopifnot(nrow(p_rep$eu_totals_by_year) == 2L)

## Verify EU 1 km 4-level Livestock dual-hierarchy COGs (semantic system_label x species) + single-band LSU vs heads symmetry
for (yr_chk in c("2000", "2018")) {
  stopifnot(
    !file.exists(file.path(out_e2e, "raster_res", sprintf("%s_pasture_europe_1km_%s.tif", tag_e2e, yr_chk))),
    file.exists(file.path(out_e2e, "raster_res", "1km", sprintf("%s_pasture_dairy_cattle_lsu_europe_1km_%s.tif", tag_e2e, yr_chk))),
    file.exists(file.path(out_e2e, "raster_res", "1km", sprintf("%s_pasture_dairy_cattle_heads_europe_1km_%s.tif", tag_e2e, yr_chk)))
  )
  for (suf_u in list(c("lsu", "LSU"), c("heads", "heads"))) {
    hf <- file.path(out_e2e, "raster_res", "1km", sprintf("%s_livestock_%s_hierarchy_europe_1km_%s.tif", tag_e2e, suf_u[1], yr_chk))
    stopifnot(file.exists(hf), file.exists(paste0(hf, ".json")))
    rh <- terra::rast(hf)
    stopifnot(terra::nlyr(rh) == 15L)
    stopifnot(identical(names(rh)[1:5], c(
      sprintf("livestock_total_%s", suf_u[1]),
      sprintf("livestock_dairy_cattle_%s", suf_u[1]),
      sprintf("livestock_goats_%s", suf_u[1]),
      sprintf("livestock_non_dairy_cattle_%s", suf_u[1]),
      sprintf("livestock_sheep_%s", suf_u[1])
    )))
    stopifnot(identical(names(rh)[6:7], c(sprintf("livestock_grass_vhi_%s", suf_u[1]), sprintf("livestock_pasture_vhi_%s", suf_u[1]))))
    stopifnot(all(get_cog_band_units(hf) == suf_u[2]))
    stopifnot(!file.exists(paste0(hf, ".aux.json")), !file.exists(paste0(hf, ".aux.xml")))
    stopifnot(any(grepl("LAYOUT=COG", terra::describe(hf), fixed = TRUE)))
    sc_h <- jsonlite::fromJSON(paste0(hf, ".json"))
    stopifnot(identical(sc_h$validation$status, "PASS"), sc_h$validation$closure$max_pixel_rel_err < 1e-4)
  }
}

## Also verify empty 0-col irri_summary multi-year Cropland 16_run_report
c_agg <- list(
  run_id = tag_e2e,
  crop_summary = dplyr::tibble(nuts0_id = c("AT", "AT"), year = c("2000", "2018"), crop_code = c("Whea", "Whea"),
                               target_area_km2 = c(1, 1.2), final_area_km2 = c(1, 1.2), target_prod_kt = c(5, 6), final_prod_kt = c(5, 6), adj_factor = c(1, 1)),
  final_alloc = data.table(nuts0_id = c("AT", "AT"), year = c("2000", "2018"), grid_id = c("1kmE4500N2800", "1kmE4500N2800"),
                           x_laea_m = c(4500000, 4500000), y_laea_m = c(2800000, 2800000), crop_code = c("Whea", "Whea"),
                           mgmt_class = c("M1.rf", "M1.rf"), area_km2 = c(1, 1.2), yield_t_ha = c(5, 5),
                           n_fert_kg_ha = c(80, 80), irri_water_mm = c(0, 0), soc_t_c_ha = c(30, 30), soc_flux_t_c_ha_yr = c(0.1, 0.1)),
  irri_summary = dplyr::tibble(),
  country_diag = data.table(nuts0_id = c("AT", "AT"), year = c("2000", "2018"), raster_table_max_rel_diff = c(NA_real_, NA_real_), prior_kl_div = c(0.1, 0.1))
)
save_rds_atomic(c_agg, file.path(out_e2e, "aggregated", sprintf("%s_cropland_aggregated.rds", tag_e2e)))
ec16 <- new.env(parent = globalenv())
ec16$RESULT_TAG <- tag_e2e
ec16$country_lookup_csv <- "./codes/support/dictionaries/country_nuts0_lookup.csv"
ec16$crop_lookup_csv <- "./codes/support/dictionaries/crop_lookup.csv"
ec16$crop_crosswalk_epic_csv <- "./codes/support/dictionaries/crop_crosswalk_epic.csv"
sys.source("./codes/16_run_report.R", envir = ec16)
c_rep <- readRDS(file.path(out_e2e, "report", "cropland_report_objects.rds"))
stopifnot(nrow(c_rep$area_country) == 3L)
cat("PASS [8] synthetic multi-year Pasture E2E + SimUID=0 preservation + Cropland empty irri_summary\n")

## 9. Atomic output/report writers & static sweep for non-atomic file writers
td_atomic <- tempfile("test_atomic_")
dir.create(td_atomic, recursive = TRUE, showWarnings = FALSE)
on.exit(unlink(td_atomic, recursive = TRUE, force = TRUE), add = TRUE)

ro_csv   <- file.path(td_atomic, "perf.csv")
ro_png   <- file.path(td_atomic, "plot.png")
ro_rds   <- file.path(td_atomic, "bundle.rds")
ro_pq    <- file.path(td_atomic, "tbl.parquet")
ro_txt   <- file.path(td_atomic, "report.txt")
ro_copy  <- file.path(td_atomic, "cat.csv")
src_copy <- file.path(td_atomic, "src_cat.csv")
writeLines(c("new_col", "42"), src_copy)
ro_paths <- c(ro_csv, ro_png, ro_rds, ro_pq, ro_txt, ro_copy)
for (p in ro_paths) writeLines("stale", p)
Sys.chmod(ro_paths, mode = "0444")

dt_new <- data.table::data.table(a = 1:2, b = c("x", "y"))
write_csv_atomic(dt_new, ro_csv)
stopifnot(identical(data.table::fread(ro_csv)$a, 1:2))

p_mini <- ggplot2::ggplot(data.frame(x = 1:2, y = 1:2), ggplot2::aes(x, y)) + ggplot2::geom_point()
ggsave_atomic(ro_png, p_mini, width = 2, height = 2, dpi = 72)
stopifnot(file.info(ro_png)$size > 100L)

save_rds_atomic(list(ok = TRUE), ro_rds)
stopifnot(isTRUE(readRDS(ro_rds)$ok))

save_parquet_atomic(dt_new, ro_pq)
stopifnot(nrow(arrow::read_parquet(ro_pq)) == 2L)

write_lines_atomic(c("line1", "line2"), ro_txt)
stopifnot(identical(readLines(ro_txt), c("line1", "line2")))

copy_file_atomic(src_copy, ro_copy)
stopifnot(identical(readLines(ro_copy), c("new_col", "42")))

stopifnot(length(list.files(td_atomic, all.files = TRUE, pattern = "\\.tmp\\.")) == 0L)

r_prod_files <- c("main.R", "main_pasture.R", list.files(c("codes", "codes/pasture", "codes/support"), pattern = "[.]R$", full.names = TRUE))
r_prod_files <- r_prod_files[!basename(r_prod_files) %in% c("fun_contracts.R", "fun_spatial_mapping.R")]
bad_hits <- character()
for (rf in r_prod_files) {
  lns <- readLines(rf, warn = FALSE)
  idx <- which(!grepl("^\\s*#", lns) & grepl("\\b(data\\.table::)?fwrite\\s*\\(|\\b(ggplot2::)?ggsave\\s*\\(|\\bsaveRDS\\s*\\(|\\bfile\\.copy\\s*\\(|\\b(sf::)?st_write\\s*\\(|\\b(terra::)?writeRaster\\s*\\(", lns))
  if (length(idx) > 0L) {
    bad_hits <- c(bad_hits, sprintf("%s:%d", rf, idx))
  }
}
if (length(bad_hits) > 0L) {
  stop("Non-atomic file writer call(s) found: ", paste(bad_hits, collapse = ", "))
}
cat("PASS [9] atomic overwrite on read-only targets + static non-atomic writer check\n")

## 10. Full R parse sweep across repository
r_files <- list.files(c(".", "codes", "codes/pasture", "codes/support", "tests"), pattern = "[.]R$", full.names = TRUE)
for (f in r_files) parse(file = f)
cat(sprintf("PASS [10] parsed all %d R scripts cleanly\n", length(r_files)))

## 11. 4-Level Dual-Hierarchy builder unit test (NA preservation, tier order, singleton suppression, sentinel drop, closure)
dt_hier_crop <- data.table(
  grid_id = c("g1", "g1", "g1", "g2", "g2", "g1", "g_outside"),
  x_laea_m = c(4500000, 4500000, 4500000, 4501000, 4501000, 4500000, 4502000),
  y_laea_m = c(2800000, 2800000, 2800000, 2800000, 2800000, 2800000, 2800000),
  mgmt_class = c("M1.rf", "M5.ir", "M1.rf", "M1.rf", "OthAgr", "M1.rf", "M1.rf"),
  crop_code  = c("Whea",  "Whea",  "Barl",  "Barl",  "OthAgr", "M1.rf_TOTAL", "Whea"),
  area_ha    = c(10, 5, 20, 15, 25, 999, NA_real_)
)
hc <- build_dual_hierarchy_dt(
  dt_hier_crop,
  d1_col = "mgmt_class", d2_col = "crop_code", val_col = "area_ha",
  grand_name = "Cropland",
  d1_marginal_fn = function(s) paste0("Cropland_", s, "_TOTAL"),
  d2_marginal_fn = function(c) paste0("Cropland_", c),
  leaf_fn = function(s, c) paste0("Cropland_", s, "_", c),
  tier_order = c("grand", "d1", "d2", "leaf"),
  skip_singleton_d2 = TRUE
)
# Expected bands: Grand (1) + D1 (3) + D2 (>1 system: Whea only -> Barl & OthAgr omitted) + Leaf (4) = 9
stopifnot(identical(hc$band_names, c(
  "Cropland",
  "Cropland_M1.rf_TOTAL", "Cropland_M5.ir_TOTAL", "Cropland_OthAgr_TOTAL",
  "Cropland_Whea",
  "Cropland_M1.rf_Barl", "Cropland_M1.rf_Whea", "Cropland_M5.ir_Whea", "Cropland_OthAgr_OthAgr"
)))
stopifnot(hc$wide_dt[grid_id == "g1"]$Cropland == 35) # sentinel 999 dropped!
stopifnot(hc$wide_dt[grid_id == "g2"]$Cropland == 40)
stopifnot(hc$wide_dt[grid_id == "g2"]$Cropland_Whea == 0) # missing component inside modeled mask -> 0
stopifnot(all(is.na(unlist(hc$wide_dt[grid_id == "g_outside", hc$band_names, with = FALSE])))) # outside mask stays NA!
stopifnot(hc$closure$max_pixel_rel_err < 1e-12, hc$closure$max_global_rel_err < 1e-12)

dt_hier_lsk <- data.table(
  grid_id = c("g1", "g1", "g2", "g_out"),
  x_laea_m = c(4500000, 4500000, 4501000, 4502000),
  y_laea_m = c(2800000, 2800000, 2800000, 2800000),
  system_id = c("LUM15", "LUM15", "LUM19", "LUM15"),
  species   = c("dairy_cattle", "sheep", "dairy_cattle", "sheep"),
  lsu       = c(12.5, 2.5, 20.0, NA_real_)
)
hl <- build_dual_hierarchy_dt(
  dt_hier_lsk,
  d1_col = "system_id", d2_col = "species", val_col = "lsu",
  grand_name = "Livestock",
  d1_marginal_fn = function(s) sprintf("livestock_%s_lsu", s),
  d2_marginal_fn = function(a) sprintf("livestock_%s_lsu", a),
  leaf_fn = function(s, a) sprintf("livestock_%s_%s_lsu", s, a),
  tier_order = c("grand", "d2", "d1", "leaf"),
  skip_singleton_d2 = FALSE
)
stopifnot(identical(hl$band_names, c(
  "Livestock",
  "livestock_dairy_cattle_lsu", "livestock_sheep_lsu",
  "livestock_LUM15_lsu", "livestock_LUM19_lsu",
  "livestock_LUM15_dairy_cattle_lsu", "livestock_LUM15_sheep_lsu", "livestock_LUM19_dairy_cattle_lsu"
)))
stopifnot(all(is.na(unlist(hl$wide_dt[grid_id == "g_out", hl$band_names, with = FALSE]))))
stopifnot(hl$closure$max_pixel_rel_err < 1e-12, hl$closure$max_global_rel_err < 1e-12)
cat("PASS [11] 4-level dual-hierarchy NA preservation, ordering, sentinel drop & strict closure\n")

## 12. FAOSTAT EK LSU harmonization, p09 guard, p00 canonical parquet checks, Cyprus 2010/2018 target fallback & 0-row 09_area_matching
p00_src <- readLines("./codes/pasture/p00_check_env.R", warn = FALSE)
stopifnot(
  any(grepl("faostat_accounts_pq_path", p00_src)),
  any(grepl("eurostat_priors_lsk_pq_path", p00_src)),
  any(grepl("epic_grass_pq_path", p00_src)),
  !any(grepl("faostat_accounts_rds_path|epic_grass_rds_path|eurostat_priors_rds_path", p00_src))
)
fa_path <- resolve_input_path("targets/pasture/faostat_national_accounts.parquet", input_dir = "input", shared_input_dir = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")
if (file.exists(fa_path)) {
  fa_sc <- paste0(fa_path, ".json")
  if (file.exists(fa_sc)) {
    fa_meta <- jsonlite::fromJSON(fa_sc)
    stopifnot(identical(fa_meta$spatial$lsu_convention, "FAOSTAT_EK"))
  }
  fa_acc <- data.table::as.data.table(arrow::read_parquet(fa_path))
  stopifnot(nrow(fa_acc) == 324L)
  stopifnot(nrow(fa_acc[!is.na(heads) & heads > 0 & (is.na(lsu) | lsu <= 0 | is.na(lsu_per_head) | lsu_per_head <= 0)]) == 0L)
  stopifnot(abs(fa_acc[nuts0_id == "BG" & year == "2000" & species == "non_dairy_cattle"]$lsu_per_head - 0.6) < 1e-6)
  stopifnot(abs(fa_acc[nuts0_id == "HR" & year == "2000" & species == "non_dairy_cattle"]$lsu_per_head - 0.6) < 1e-6)
  stopifnot(abs(fa_acc[nuts0_id == "RO" & year == "2018" & species == "non_dairy_cattle"]$lsu_per_head - 0.6) < 1e-6)
  stopifnot(abs(fa_acc[nuts0_id == "AT" & year == "2018" & species == "non_dairy_cattle"]$lsu_per_head - 0.9) < 1e-6)
}

e09_bad <- new.env(parent = globalenv())
e09_bad$curr_nuts0 <- "BG"; e09_bad$curr_year <- "2000"; e09_bad$curr_fallbacks <- list()
e09_bad$temp_pasture <- data.table(grid_id = "g1", x_laea_m = 4500000, y_laea_m = 2800000, simu_id = "1", nuts2_id = "BG31", lum_class = 15L, forage_dm_t = 100)
e09_bad$curr_accounts <- data.table(
  species = c("dairy_cattle", "non_dairy_cattle", "sheep", "goats"),
  heads = c(100, 100, 10, 10),
  lsu = c(100, 0, 1, 1),
  lsu_per_head = c(1.0, 0.0, 0.1, 0.1)
)
err_p09_bad <- tryCatch({ sys.source("./codes/pasture/p09_livestock_disaggregation.R", envir = e09_bad); FALSE }, error = function(e) TRUE)
stopifnot(isTRUE(err_p09_bad))

f00_cy <- resolve_input_path("targets/faostat_avg_1998_2002.rds", input_dir = "input", shared_input_dir = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")
qcl_all_cy <- resolve_input_path("targets/pasture/faostat_raw/Production_Crops_Livestock_E_All_Data.zip", input_dir = "input", shared_input_dir = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")
qcl_eur_cy <- resolve_input_path("targets/pasture/faostat_raw/Production_Crops_Livestock_E_Europe.zip", input_dir = "input", shared_input_dir = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")
aq_cy  <- resolve_input_path("targets/AQUASTAT_irri.csv", input_dir = "input", shared_input_dir = "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")
qcl_cy <- if (file.exists(qcl_all_cy)) qcl_all_cy else qcl_eur_cy
if (file.exists(f00_cy) && file.exists(qcl_cy) && file.exists(aq_cy)) {
  cy_area_sums <- numeric()
  for (yr_cy in c("2000", "2010", "2018")) {
    ecy <- new.env(parent = globalenv())
    ecy$INPUT_DIR <- "input"; ecy$SHARED_INPUT_DIR <- "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input"
    ecy$faostat_raw_dir <- dirname(qcl_cy)
    ecy$faostat_crop_targets_path <- f00_cy
    ecy$aquastat_irri_path <- aq_cy
    ecy$GLOBIOM_targets <- FALSE
    ecy$curr_nuts0 <- "CY"; ecy$curr_year <- yr_cy; ecy$faostat_country <- "Cyprus"
    ecy$curr_fallbacks <- list()
    ecy$crop_mapping <- data.table(CAPRI = c("BARL", "SWHE"), FAO = c("Barley", "Wheat"), GLOBIOM = c("Barl", "Whea"))
    ecy$aquastat_crosswalk <- data.table(aquastat_item = "Wheat", crop_code = "Whea", mapping_tier = "direct")
    ecy$final_yields <- data.table(grid_id = "g1", crop_code = c("Barl", "Whea"), yield_t_ha = c(3.0, 3.5))
    ecy$save_priors <- data.table(grid_id = "g1", Barl = 0.4, Whea = 0.4, OthAgr = 0.2)
    ecy$crop_area <- data.table(grid_id = "g1", area_km2 = 1.0)
    ecy$col_sums_temp <- data.table(Barl = 100, Whea = 100, OthAgr = 0)
    sys.source("./codes/08_prepare_targets.R", envir = ecy)
    stopifnot(
      nrow(ecy$targets_area) > 0L,
      nrow(ecy$targets_prod) > 0L,
      sum(ecy$targets_area$target_area_km2) > 0,
      length(ecy$curr_fallbacks) == 0L
    )
    cy_area_sums[yr_cy] <- sum(ecy$targets_area$target_area_km2)
  }
  stopifnot(abs(cy_area_sums["2000"] - cy_area_sums["2010"]) > 1, abs(cy_area_sums["2010"] - cy_area_sums["2018"]) > 1)
}

e09_empty <- new.env(parent = globalenv())
e09_empty$curr_nuts0 <- "CY"; e09_empty$curr_year <- "2018"; e09_empty$curr_fallbacks <- list()
e09_empty$crop_area <- data.table(grid_id = c("g1", "g2"), area_km2 = c(0.4, 0.6))
e09_empty$targets_area <- dplyr::tibble(crop_code = character(), target_area_km2 = numeric())
e09_empty$save_priors <- data.table(grid_id = c("g1", "g2"), OthAgr = c(1.0, 1.0))
sys.source("./codes/09_area_matching.R", envir = e09_empty)
stopifnot(
  abs(sum(e09_empty$area_alloc$area_km2) - 1.0) < 1e-12,
  all(e09_empty$area_alloc$crop_code == "OthAgr")
)
cat("PASS [12] FAOSTAT EK LSU harmonization, p09 guard, fresh Cyprus 2000/2010/2018 targets & 0-row 09_area_matching\n")

## 13. Optional Part A GAMMA_LEVEL="nuts2" vs "nuts0" comparison, clamping, fallback & legacy NUTS2 crosswalk
dt_leg_cw <- data.table(
  nuts0_id = c("FR", "EL", "DE", "DE", "AT"),
  nuts2_id = c("FR52", "EL11", "DE41", "DE42", "AT11"),
  species  = rep("dairy_cattle", 5),
  heads_fss = c(100, 50, 10, 15, 40)
)
dt_leg_hm <- harmonize_legacy_nuts2_to_2016(
  dt_leg_cw,
  target_nuts2_ids = c("FRH0", "EL51", "DE40", "AT11"),
  xwalk_path = "./codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv",
  val_col = "heads_fss",
  group_cols = c("nuts0_id", "species")
)
stopifnot(
  identical(dt_leg_hm[nuts0_id == "FR"]$nuts2_id, "FRH0"),
  identical(dt_leg_hm[nuts0_id == "EL"]$nuts2_id, "EL51"),
  nrow(dt_leg_hm[nuts0_id == "DE"]) == 1L,
  identical(dt_leg_hm[nuts0_id == "DE"]$nuts2_id, "DE40"),
  abs(dt_leg_hm[nuts0_id == "DE"]$heads_fss - 25) < 1e-12,
  identical(dt_leg_hm[nuts0_id == "AT"]$nuts2_id, "AT11")
)

make_p09_cmp_env <- function(gamma_lvl) {
  e <- new.env(parent = globalenv())
  e$curr_nuts0 <- "AT"; e$curr_year <- "2018"
  e$USE_EUROSTAT_PRIORS <- TRUE
  e$GAMMA_LEVEL <- gamma_lvl
  e$nuts2_legacy_crosswalk_csv <- "./codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv"
  e$curr_fallbacks <- list(); e$curr_ledger <- list()
  e$temp_pasture <- data.table(
    grid_id     = c("g1", "g2", "g3", "g4"),
    x_laea_m    = c(4500000, 4501000, 4502000, 4503000),
    y_laea_m    = rep(2800000, 4),
    simu_id     = c("101", "102", "103", "104"),
    nuts2_id    = c("AT11", "AT12", "AT13", "AT99"),
    lum_class   = c(15L, 15L, 15L, 15L),
    area_ha     = c(20, 25, 5, 2),
    forage_dm_t = c(80, 100, 15, 5)
  )
  e$curr_accounts <- data.table(
    species      = c("dairy_cattle", "non_dairy_cattle", "sheep", "goats"),
    heads        = c(60, 40, 100, 0),
    lsu          = c(54, 36, 10, 0),
    lsu_per_head = c(0.9, 0.9, 0.1, 0.1)
  )
  e$curr_eurostat_lsk <- data.table(
    nuts2_id  = c("AT11", "AT12", "AT13", "AT11", "AT12", "AT11"),
    species   = c("dairy_cattle", "dairy_cattle", "dairy_cattle", "non_dairy_cattle", "non_dairy_cattle", "sheep"),
    heads_fss = c(50, 10, 0.2, 30, 10, 80)
  )
  sys.source("./codes/pasture/p09_livestock_disaggregation.R", envir = e)
  e
}

e_g0 <- make_p09_cmp_env("nuts0")
e_g2 <- make_p09_cmp_env("nuts2")

stopifnot(
  abs(sum(e_g0$temp_pasture$lsu_total) - 100) < 1e-8,
  abs(sum(e_g2$temp_pasture$lsu_total) - 100) < 1e-8,
  abs(sum(e_g2$nuts2_gamma_summary$lsu_total) - 100) < 1e-8,
  all(e_g0$nuts2_gamma_summary$gamma_source == "nuts0"),
  e_g2$temp_pasture[nuts2_id == "AT11"]$lsu_total > e_g0$temp_pasture[nuts2_id == "AT11"]$lsu_total,
  identical(e_g2$nuts2_gamma_summary[nuts2_id == "AT13"]$gamma_source, "nuts2_clamped"),
  identical(e_g2$nuts2_gamma_summary[nuts2_id == "AT99"]$gamma_source, "nuts0_fallback")
)
fb_kinds_g2 <- vapply(e_g2$curr_fallbacks, `[[`, character(1), "kind")
stopifnot("gamma_nuts2_clamped" %in% fb_kinds_g2, "gamma_nuts2_unmatched_fallback" %in% fb_kinds_g2)
for (sp in c("dairy_cattle", "non_dairy_cattle", "sheep", "goats")) {
  stopifnot(abs(sum(e_g2$alloc_sp[species == sp]$lsu) - e_g2$curr_accounts[species == sp]$lsu) < 1e-7)
  stopifnot(abs(sum(e_g2$alloc_sp[species == sp]$heads) - e_g2$curr_accounts[species == sp]$heads) < 1e-7)
}
cat("PASS [13] optional Part A GAMMA_LEVEL='nuts2' vs 'nuts0', clamping, fallback & legacy NUTS2 crosswalk\n")

## 14. Stage 11 missing cell yield imputation & strict alloc_all vs crop_summary area closure (21306 fix)
e14 <- new.env(parent = globalenv())
e14$temp_lum <- data.table(grid_id = c("g1", "g1", "g2"), lum_class = c(2001L, 2003L, 2003L), area_km2 = c(0.2, 0.3, 0.5))
e14$lum_crop_classes <- load_lookup_csv("codes/support/dictionaries/lum_crop_classes.csv")
e14$area_alloc <- data.table(grid_id = c("g1", "g1", "g2", "g2"), crop_code = c("Whea", "OthAgr", "Whea", "OthAgr"), area_km2 = c(0.4, 0.1, 0.3, 0.2))
e14$other_agri_res <- data.table(grid_id = c("g1", "g2"), oth_agr_km2 = c(0.1, 0.2))
e14$crop_area <- data.table(grid_id = c("g1", "g2"), area_km2 = c(0.5, 0.5))
e14$result_irri <- dplyr::tibble(grid_id = character(), crop_code = character(), irri_area_km2 = numeric())
# Deliberately omit grid_id == "g2" from final_yields (simulating unmapped pixel like 21306)
e14$final_yields <- data.table(
  grid_id = c("g1", "g1"),
  crop_code = c("Whea", "Whea"),
  mgmt_class = c("M1.rf", "M3.rf"),
  yield_t_ha = c(3, 5),
  n_fert_kg_ha = c(80, 120),
  irri_water_mm = c(0, 0),
  soc_t_c_ha = c(30, 30),
  soc_flux_t_c_ha_yr = c(0.1, 0.2)
)
e14$targets_prod <- dplyr::tibble(crop_code = "Whea", target_prod_kt = 0.35)
e14$targets_area <- dplyr::tibble(crop_code = "Whea", target_area_km2 = 0.7)
e14$ds_targets <- data.frame(year = "2018", crop_code = "Whea", target_area_km2 = 0.7, stringsAsFactors = FALSE)
e14$scale_vars <- c("n_fert_kg_ha", "irri_water_mm", "soc_flux_t_c_ha_yr")
e14$extra_vars <- c(e14$scale_vars, "soc_t_c_ha")
e14$curr_nuts0 <- "DE"; e14$curr_year <- "2018"; e14$country_label <- "Germany"
e14$curr_fallbacks <- list()
sys.source("./codes/11_production_matching.R", envir = e14)
stopifnot(
  all(!is.na(e14$final_alloc[crop_code != "OthAgr"]$yield_t_ha)),
  nrow(e14$yield_violations) == 0L,
  abs(sum(e14$final_alloc[crop_code != "OthAgr"]$area_km2) - sum(e14$crop_summary$final_area_km2)) < 1e-12,
  abs(sum(e14$crop_summary$final_area_km2) - 0.7) < 1e-12,
  abs(sum(e14$crop_summary$final_prod_kt) - 0.35) < 1e-6,
  "cropland_missing_cell_yield_imputed" %in% vapply(e14$curr_fallbacks, `[[`, character(1), "kind")
)
cat("PASS [14] Stage 11 missing cell yield imputation & strict alloc_all vs crop_summary closure\n")

## 15. Region-consistent master spatial mapping regression guard (no FI leak south of y=4050 km)
mm_pq_guard <- "./input/mappings/ibiom_master_spatial_mapping_1km.parquet"
if (file.exists(mm_pq_guard)) {
  fi_south <- dplyr::collect(dplyr::filter(
    arrow::open_dataset(mm_pq_guard),
    nuts0_id == "FI",
    y_laea_m < 4050000
  ))
  stopifnot(nrow(fi_south) == 0L)
  cat("PASS [15] master spatial mapping has 0 FI cells south of y=4,050 km (2026-11-27c region integrity)\n")
}

## 16. prune_domain_intermediates keeps EU TIFFs/Parquets/reports & opt-in .gpkg while dropping country intermediates & RDS duplicates
td_pr <- tempfile("test_prune_")
dir.create(file.path(td_pr, "country_res"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(td_pr, "aggregated"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(td_pr, "simu_res"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(td_pr, "raster_res", "1km"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(td_pr, "report"), recursive = TRUE, showWarnings = FALSE)
on.exit(unlink(td_pr, recursive = TRUE, force = TRUE), add = TRUE)
save_rds_atomic(list(ok = TRUE), file.path(td_pr, "pasture_AT_2018_tag1.rds"))
save_rds_atomic(list(ok = TRUE), file.path(td_pr, "country_res", "tmp.rds"))
write_lines_atomic("pq_1km", file.path(td_pr, "country_res", "tag1_pasture_1km_AT_2018.parquet"))
save_rds_atomic(list(ok = TRUE), file.path(td_pr, "aggregated", "tag1_pasture_aggregated.rds"))
save_rds_atomic(list(ok = TRUE), file.path(td_pr, "simu_res", "tag1_pasture_simu_res.rds"))
write_lines_atomic("pq", file.path(td_pr, "aggregated", "tag1_pasture_cell_all.parquet"))
write_lines_atomic("tif", file.path(td_pr, "raster_res", "1km", "tag1_pasture_lsu_total_europe_1km_2018.tif"))
write_lines_atomic("rep", file.path(td_pr, "report", "tag1_pasture_run_report.html"))
prune_domain_intermediates(td_pr, domain = "pasture", run_id = "tag1")
stopifnot(
  !file.exists(file.path(td_pr, "pasture_AT_2018_tag1.rds")),
  !dir.exists(file.path(td_pr, "country_res")),
  !file.exists(file.path(td_pr, "aggregated", "tag1_pasture_aggregated.rds")),
  !file.exists(file.path(td_pr, "simu_res", "tag1_pasture_simu_res.rds")),
  file.exists(file.path(td_pr, "aggregated", "tag1_pasture_cell_all.parquet")),
  file.exists(file.path(td_pr, "raster_res", "1km", "tag1_pasture_lsu_total_europe_1km_2018.tif")),
  file.exists(file.path(td_pr, "report", "tag1_pasture_run_report.html"))
)

td_pr2 <- tempfile("test_prune_gpkg_")
dir.create(file.path(td_pr2, "country_res"), recursive = TRUE, showWarnings = FALSE)
on.exit(unlink(td_pr2, recursive = TRUE, force = TRUE), add = TRUE)
write_lines_atomic("gpkg", file.path(td_pr2, "country_res", "tag1_pasture_AT_2018.gpkg"))
write_lines_atomic("pq_1km", file.path(td_pr2, "country_res", "tag1_pasture_1km_AT_2018.parquet"))
save_rds_atomic(list(ok = TRUE), file.path(td_pr2, "country_res", "tmp.rds"))
prune_domain_intermediates(td_pr2, domain = "pasture", run_id = "tag1")
stopifnot(
  file.exists(file.path(td_pr2, "country_res", "tag1_pasture_AT_2018.gpkg")),
  !file.exists(file.path(td_pr2, "country_res", "tag1_pasture_1km_AT_2018.parquet")),
  !file.exists(file.path(td_pr2, "country_res", "tmp.rds"))
)
cat("PASS [16] prune_domain_intermediates retains EU TIFFs/Parquets/reports + opt-in .gpkg and removes country/RDS intermediates\n")

## 17. Silent-fallback & contract strictness regressions (legacy milk NUTS2, p09 absent prior, verify_raster_vs_table NA/missing col, 08 zero-yield, CLI --bogus-flag, build_id)
# 17a: Legacy NUTS2 harmonization on merged DE41+DE42 milk prior + p10 milk prior application
e10p <- new.env(parent = globalenv())
e10p$curr_nuts0 <- "DE"; e10p$curr_year <- "2018"
e10p$USE_EUROSTAT_PRIORS <- TRUE
e10p$nuts2_legacy_crosswalk_csv <- "./codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv"
e10p$curr_fallbacks <- list(); e10p$curr_ledger <- list()
e10p$alloc_sp <- data.table(
  grid_id   = c("g1", "g2"),
  lum_class = c(15L, 15L),
  nuts2_id  = c("DE40", "DE30"),
  species   = c("dairy_cattle", "dairy_cattle"),
  heads     = c(100, 100),
  lsu       = c(100, 100)
)
e10p$curr_accounts <- data.table(
  species = "dairy_cattle", milk_t = 1500, meat_t = 200,
  milk_t_head = 7.5, meat_t_head = 1.0
)
e10p$curr_eurostat_lsk <- data.table(
  nuts2_id = c("DE41", "DE42", "DE30"),
  species  = rep("dairy_cattle", 3L),
  heads_fss = c(40, 60, 100)
)
e10p$curr_eurostat_milk <- data.table(
  nuts2_id = c("DE41", "DE42", "DE30"),
  milk_cow_t_eurostat = c(320, 480, 600)
)
sys.source("./codes/pasture/p10_milk_meat_production.R", envir = e10p)
stopifnot(
  e10p$alloc_sp[nuts2_id == "DE40"]$milk_t > e10p$alloc_sp[nuts2_id == "DE30"]$milk_t,
  abs(sum(e10p$alloc_sp$milk_t) - 1500) < 1e-6
)

# 17b: p09 logs eurostat_nuts2_prior_absent when USE_EUROSTAT_PRIORS=TRUE has 0 Eurostat rows
e09_abs <- new.env(parent = globalenv())
e09_abs$curr_nuts0 <- "AT"; e09_abs$curr_year <- "2018"
e09_abs$USE_EUROSTAT_PRIORS <- TRUE
e09_abs$GAMMA_LEVEL <- "nuts0"
e09_abs$curr_fallbacks <- list(); e09_abs$curr_ledger <- list()
e09_abs$temp_pasture <- data.table(
  grid_id = c("g1", "g2"), x_laea_m = c(4500000, 4501000), y_laea_m = c(2800000, 2800000),
  simu_id = c("1", "2"), nuts2_id = c("AT11", "AT12"), lum_class = c(15L, 15L),
  area_ha = c(10, 10), forage_dm_t = c(50, 50)
)
e09_abs$curr_accounts <- data.table(
  species = c("dairy_cattle", "non_dairy_cattle", "sheep", "goats"),
  heads = c(50, 50, 0, 0), lsu = c(45, 45, 0, 0), lsu_per_head = c(0.9, 0.9, 0.1, 0.1)
)
e09_abs$curr_eurostat_lsk <- data.table(nuts2_id = character(), species = character(), heads_fss = numeric())
suppressWarnings(sys.source("./codes/pasture/p09_livestock_disaggregation.R", envir = e09_abs))
stopifnot("eurostat_nuts2_prior_absent" %in% vapply(e09_abs$curr_fallbacks, `[[`, character(1), "kind"))

# 17c: verify_raster_vs_table rejects missing columns and all-NA bands loudly
dt_ver <- data.table(grid_id = c("g1", "g2"), x_laea_m = c(4500000, 4501000), y_laea_m = c(2800000, 2800000), a = c(10, 20), b = c(NA_real_, NA_real_))
tf_ver <- tempfile(fileext = ".tif")
on.exit(unlink(tf_ver, force = TRUE), add = TRUE)
rasterize_and_write_cog(dt_ver, value_cols = "a", out_path = tf_ver, x_col = "x_laea_m", y_col = "y_laea_m", res = 1000)
err_miss_col <- tryCatch({ verify_raster_vs_table(tf_ver, dt_ver, extensive_cols = c("a", "missing_col")); FALSE }, error = function(e) TRUE)
stopifnot(isTRUE(err_miss_col))
tf_na_band <- tempfile(fileext = ".tif")
on.exit(unlink(tf_na_band, force = TRUE), add = TRUE)
rasterize_and_write_cog(dt_ver, value_cols = c("a", "b"), out_path = tf_na_band, x_col = "x_laea_m", y_col = "y_laea_m", res = 1000)
dt_ver_pos <- data.table::copy(dt_ver)
dt_ver_pos[, b := c(5, 10)]
err_na_band <- tryCatch({ verify_raster_vs_table(tf_na_band, dt_ver_pos, extensive_cols = c("a", "b")); FALSE }, error = function(e) TRUE)
stopifnot(isTRUE(err_na_band))

# 17d: Stage 08 handles sum_yld == 0 with target_zeroed_missing_yield warning & fallback log
tf_gt <- tempfile(fileext = ".rds")
on.exit(unlink(tf_gt, force = TRUE), add = TRUE)
save_rds_atomic(data.table(nuts_id = c("AT11", "AT11"), crop_code = c("Whea", "Corn"), base_area_ha = c(100, 50), production_t = c(400, 200)), tf_gt)
e08z <- new.env(parent = globalenv())
e08z$GLOBIOM_targets <- TRUE; e08z$globiom_target_path <- tf_gt
e08z$curr_nuts0 <- "AT"; e08z$curr_year <- "2018"; e08z$faostat_country <- "Austria"
e08z$curr_fallbacks <- list()
e08z$crop_mapping <- data.table(CAPRI = c("SWHE", "MAIZ"), FAO = c("Wheat", "Maize (corn)"), GLOBIOM = c("Whea", "Corn"))
e08z$aquastat_crosswalk <- data.table(aquastat_item = "Wheat", crop_code = "Whea", mapping_tier = "direct")
e08z$shared_aquastat_irri <- data.frame(Area = "Austria", Year = 2018L, Variable = "Harvested irrigated temporary crop area: Wheat", Value = 1.0, stringsAsFactors = FALSE)
e08z$final_yields <- data.table(grid_id = c("g1", "g1"), crop_code = c("Whea", "Corn"), yield_t_ha = c(4.0, 0.0))
e08z$save_priors <- data.table(grid_id = "g1", Whea = 0.6, Corn = 0.2, OthAgr = 0.2)
e08z$crop_area <- data.table(grid_id = "g1", area_km2 = 2.0)
e08z$col_sums_temp <- data.table(Whea = 10, Corn = 10, OthAgr = 0)
suppressWarnings(sys.source("./codes/08_prepare_targets.R", envir = e08z))
stopifnot(
  "target_zeroed_missing_yield" %in% vapply(e08z$curr_fallbacks, `[[`, character(1), "kind"),
  abs(e08z$targets_area$target_area_km2[e08z$targets_area$crop_code == "Corn"]) < 1e-12,
  abs(e08z$targets_prod$target_prod_kt[e08z$targets_prod$crop_code == "Corn"]) < 1e-12
)

# 17e: entrypoint.sh rejects unknown CLI flags with exit 2; build_id.sh prints 12-char hex & exits 0
st_bogus <- suppressWarnings(system2("bash", c("entrypoint.sh", "--bogus-flag"), stdout = FALSE, stderr = FALSE))
stopifnot(identical(as.integer(st_bogus), 2L))
bid_out <- system2("sh", c("tools/build_id.sh", "."), stdout = TRUE, stderr = FALSE)
stopifnot(is.null(attr(bid_out, "status")), length(bid_out) == 1L, grepl("^[0-9a-f]{12}$", bid_out))
cat("PASS [17] legacy milk NUTS2, p09 absent prior, verify_raster_vs_table strictness, 08 zero-yield, CLI exit 2 & build_id\n")
cat("\nALL PIPELINE REGRESSION TESTS PASSED.\n")
