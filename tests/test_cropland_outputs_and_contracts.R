#!/usr/bin/env Rscript
# =============================================================================
# End-to-end contract & output tests for cropland stages 12, 13, 14, 15, 16
# + codes/support/fun_contracts.R (2-country synthetic fixture: AT, NL)
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(sf)
  library(terra)
  library(arrow)
  library(jsonlite)
})

source("./codes/support/fun_contracts.R")

tag <- sprintf("test_cropland_contracts_%d", Sys.getpid())
out_root <- file.path("output", tag)
tmp_in   <- tempfile("crop_test_in_")
dir.create(tmp_in, recursive = TRUE, showWarnings = FALSE)
for (sub in c("", "aggregated", "simu_res", "country_res", "plot", "report")) {
  dir.create(file.path(out_root, sub), recursive = TRUE, showWarnings = FALSE)
}
on.exit({
  unlink(out_root, recursive = TRUE, force = TRUE)
  unlink(tmp_in, recursive = TRUE, force = TRUE)
}, add = TRUE)

make_cell_poly <- function(x, y, res = 1000) {
  sf::st_polygon(list(rbind(
    c(x, y), c(x + res, y), c(x + res, y + res), c(x, y + res), c(x, y)
  )))
}

## Build 2-country synthetic fixtures (AT: 4 cells, NL: 4 cells)
env <- new.env(parent = globalenv())
env$RESULT_TAG                   <- tag
env$EXPORT_CROPLAND_SPATIAL      <- TRUE
env$EXPORT_COUNTRY_GPKG          <- TRUE
env$EXPORT_COUNTRY_1KM_MULTIBAND_COG <- TRUE
env$extra_vars                   <- c("n_fert_kg_ha", "irri_water_mm", "soc_t_c_ha", "soc_flux_t_c_ha_yr")
env$country_lookup_csv           <- "./codes/support/dictionaries/country_nuts0_lookup.csv"
env$crop_lookup_csv              <- "./codes/support/dictionaries/crop_lookup.csv"
env$crop_crosswalk_epic_csv      <- "./codes/support/dictionaries/crop_crosswalk_epic.csv"
env$lum_crop_classes_csv         <- "./codes/support/dictionaries/lum_crop_classes.csv"
env$cropland_layer_catalogue_csv <- "./codes/support/dictionaries/cropland_layer_catalogue.csv"

env$country_grid <- data.frame(
  year          = c("2000", "2000"),
  nuts0_id      = c("AT", "NL"),
  country_label = c("Austria", "Netherlands"),
  stringsAsFactors = FALSE
)

## Synthetic SimU mappings for stage 15
cell_simu_dt <- data.table::data.table(
  CELLCODE = c(
    "1kmE4500N2800", "1kmE4501N2800", "1kmE4500N2801", "1kmE4501N2801",
    "1kmE4000N3200", "1kmE4001N3200", "1kmE4000N3201", "1kmE4001N3201"
  ),
  SimUID = c(rep(101L, 4L), rep(202L, 4L))
)
env$cell_simu_map_path <- file.path(tmp_in, "CELLCODE_SimU_mapping.csv")
data.table::fwrite(cell_simu_dt, env$cell_simu_map_path)

simu_map_df <- data.frame(
  SimUID     = c(101L, 202L),
  ALLCOUNTRY = c("Austria", "Netherlands"),
  ALLCOLROW  = c("CR_AT_1", "CR_NL_1"),
  AltiClass  = c("A1", "A1"),
  SlpClass   = c("S1", "S1"),
  SoilClass  = c("So1", "So1"),
  AezClass   = c(1L, 2L),
  ColRow30   = c("DROP1", "DROP2"),
  stringsAsFactors = FALSE
)
env$simu_map_path <- file.path(tmp_in, "SimU_CR_LU_map.rds")
saveRDS(simu_map_df, env$simu_map_path)

manifest_stub <- list(run_id = tag, domain = "cropland", git_commit = "test", git_branch = "test", git_dirty = FALSE)
save_rds_atomic(manifest_stub, file.path(out_root, "cropland_run_manifest.rds"))
write_lines_atomic(jsonlite::toJSON(manifest_stub, auto_unbox = TRUE, pretty = TRUE),
                   file.path(out_root, "cropland_run_manifest.json"))

configs <- list(
  AT = list(xs = c(4500000, 4501000, 4500000, 4501000), ys = c(2800000, 2800000, 2801000, 2801000)),
  NL = list(xs = c(4000000, 4001000, 4000000, 4001000), ys = c(3200000, 3200000, 3201000, 3201000))
)

for (cc in names(configs)) {
  xs <- configs[[cc]]$xs
  ys <- configs[[cc]]$ys
  gids <- make_grid_id_1km(xs, ys)
  polys <- sf::st_sfc(mapply(make_cell_poly, xs, ys, SIMPLIFY = FALSE), crs = 3035)
  env$curr_nuts0 <- cc
  env$curr_year  <- "2000"
  env$temp_eea   <- sf::st_sf(grid_id = gids, x_laea_m = xs, y_laea_m = ys, geometry = polys)

  alloc <- data.table::data.table(
    grid_id            = c(gids, gids, gids),
    mgmt_class         = c(rep("M1.rf", 4L), rep("M3.rf", 4L), rep("OthAgr", 4L)),
    crop_code          = c(rep("Whea", 4L), rep("Corn", 4L), rep("OthAgr", 4L)),
    area_km2           = c(rep(0.25, 4L), rep(0.35, 4L), rep(0.40, 4L)),
    yield_t_ha         = c(rep(4.0, 4L), rep(8.0, 4L), rep(NA_real_, 4L)),
    n_fert_kg_ha       = c(rep(80.0, 4L), rep(160.0, 4L), rep(NA_real_, 4L)),
    irri_water_mm      = c(rep(0.0, 4L), rep(50.0, 4L), rep(NA_real_, 4L)),
    soc_t_c_ha         = c(rep(30.0, 4L), rep(35.0, 4L), rep(NA_real_, 4L)),
    soc_flux_t_c_ha_yr = c(rep(0.1, 4L), rep(-0.2, 4L), rep(NA_real_, 4L)),
    nuts0_id           = cc,
    year               = "2000"
  )
  alloc[, area_ha := area_km2 * 100]
  env$final_alloc <- alloc

  env$crop_summary <- dplyr::tibble(
    crop_code               = c("Whea", "Corn"),
    final_area_km2          = c(1.0, 1.4),
    target_area_km2         = c(1.0, 1.4),
    area_diff_km2           = c(0.0, 0.0),
    final_prod_kt           = c(0.40, 1.12),
    target_prod_kt          = c(0.40, 1.12),
    prod_diff_kt            = c(0.0, 0.0),
    n_fert_kg_ha_mean       = c(80.0, 160.0),
    irri_water_mm_mean      = c(0.0, 50.0),
    soc_t_c_ha_mean         = c(30.0, 35.0),
    soc_flux_t_c_ha_yr_mean = c(0.1, -0.2),
    adj_factor              = c(1.05, 0.95),
    yield_ordering_status   = c("passed", "passed"),
    nuts0_id                = cc,
    year                    = "2000"
  )
  env$overview_irri <- dplyr::tibble(
    crop_code       = "Corn",
    max_irri_km2    = 0.5,
    target_irri_km2 = 0.2,
    actual_irri_km2 = 0.2
  )
  env$area_alloc_result <- data.table::data.table(grid_id = gids, Whea = 0.25, Corn = 0.35, OthAgr = 0.40)

  ## Execute Stage 12
  sys.source("./codes/12_country_outputs.R", envir = env)

  ## Verify FLT4S COG, NAflag=-9999, double-precision check, Parquet, GPKG, and 9-group JSON sidecar
  cog_f  <- file.path(out_root, "country_res", sprintf("%s_cropland_area_ha_1km_%s_2000.tif", tag, cc))
  gpkg_f <- file.path(out_root, "country_res", sprintf("%s_cropland_area_ha_1km_%s_2000.gpkg", tag, cc))
  pq_f   <- file.path(out_root, "country_res", sprintf("%s_cropland_1km_%s_2000.parquet", tag, cc))
  stopifnot(file.exists(cog_f), file.exists(gpkg_f), file.exists(pq_f))
  check_file_hydrated(cog_f, check_magic = TRUE)
  check_file_hydrated(pq_f,  check_magic = TRUE)

  r_in <- terra::rast(cog_f)
  r_desc <- terra::describe(cog_f)
  stopifnot(all(terra::datatype(r_in) == "FLT4S"))
  stopifnot(any(grepl("NoData Value=-9999", r_desc, fixed = TRUE)))
  stopifnot(any(grepl("LAYOUT=COG", r_desc, fixed = TRUE)))
  stopifnot(is.finite(env$raster_table_max_rel_diff), env$raster_table_max_rel_diff <= 1e-4)

  pq_tbl <- arrow::read_parquet(pq_f)
  stopifnot(all(c("grid_id", "x_laea_m", "y_laea_m", "crop_code", "mgmt_class", "area_km2", "area_ha") %in% names(pq_tbl)))
  stopifnot(max(abs(pq_tbl$area_ha - pq_tbl$area_km2 * 100)) < 1e-9)

  gpkg_in <- sf::read_sf(gpkg_f)
  stopifnot("grid_id" %in% names(gpkg_in), nrow(gpkg_in) == 4L)

  sc_cog <- jsonlite::fromJSON(paste0(cog_f, ".json"))
  req_groups <- c("identity", "content", "spatial", "legend", "lineage", "uncertainty", "validation", "software", "terms")
  stopifnot(all(req_groups %in% names(sc_cog)))
  stopifnot(identical(sc_cog$validation$status, "PASS"))

  pkg <- list(
    run_id                    = tag,
    nuts0_id                  = cc,
    year                      = "2000",
    final_alloc               = env$final_alloc,
    crop_summary              = env$crop_summary,
    area_alloc_result         = env$area_alloc_result,
    irri_summary              = env$overview_irri,
    raster_table_max_rel_diff = env$raster_table_max_rel_diff,
    prior_kl_div              = 0.0123
  )
  save_rds_atomic(pkg, country_rds_path(tag, "cropland", cc, "2000"))
}

## Inject stale/orphan RDS files to prove script 13 never globs or double-counts
stale_pkg <- readRDS(country_rds_path(tag, "cropland", "AT", "2000"))
stale_pkg$nuts0_id <- "DE"
stale_pkg$crop_summary$nuts0_id <- "DE"
save_rds_atomic(stale_pkg, country_rds_path(tag, "cropland", "DE", "2000"))
stale_other <- stale_pkg
stale_other$run_id <- "stale_other_run"
save_rds_atomic(stale_other, file.path(out_root, "cropland_FR_2000_stale_other_run.rds"))

## Execute Stage 13, 14, 15, 16
sys.source("./codes/13_summarise.R", envir = env)
agg_out <- readRDS(file.path(out_root, "aggregated", sprintf("%s_cropland_aggregated.rds", tag)))
stopifnot(identical(sort(unique(agg_out$crop_summary$nuts0_id)), c("AT", "NL")))
stopifnot(nrow(agg_out$crop_summary) == 4L)
for (nm in c("alloc", "crop_summary", "irri_summary")) {
  pq_p <- file.path(out_root, "aggregated", sprintf("%s_cropland_%s.parquet", tag, nm))
  check_file_hydrated(pq_p, check_magic = TRUE)
  stopifnot(file.exists(paste0(pq_p, ".json")))
}

## Verify Stage 13 EU 1 km single-band + dual-hierarchy + per-crop intensive COGs & JSON sidecars
ras_1k_dir <- file.path(out_root, "raster_res", "1km")
h_area_f <- file.path(ras_1k_dir, sprintf("%s_cropland_area_ha_hierarchy_europe_1km_2000.tif", tag))
h_prod_f <- file.path(ras_1k_dir, sprintf("%s_cropland_production_t_hierarchy_europe_1km_2000.tif", tag))
y_crop_f <- file.path(ras_1k_dir, sprintf("%s_cropland_yield_t_ha_by_crop_europe_1km_2000.tif", tag))
a_ind_f  <- file.path(ras_1k_dir, sprintf("%s_cropland_area_ha_europe_1km_2000.tif", tag))
stopifnot(
  !file.exists(file.path(out_root, "raster_res", sprintf("%s_cropland_europe_1km_2000.tif", tag))),
  file.exists(a_ind_f), file.exists(h_area_f), file.exists(h_prod_f), file.exists(y_crop_f),
  file.exists(paste0(a_ind_f, ".json")), file.exists(paste0(h_area_f, ".json")),
  file.exists(paste0(h_prod_f, ".json")), file.exists(paste0(y_crop_f, ".json"))
)

r_ha <- terra::rast(h_area_f)
stopifnot(identical(names(r_ha), c(
  "cropland_total_area_ha",
  "cropland_other_agri_area_ha", "cropland_rainfed_med_area_ha", "cropland_rainfed_vlo_area_ha",
  "cropland_other_agri_OthAgr_area_ha", "cropland_rainfed_med_Corn_area_ha", "cropland_rainfed_vlo_Whea_area_ha"
)))
stopifnot(all(get_cog_band_units(h_area_f) == "ha"))
stopifnot(!file.exists(paste0(h_area_f, ".aux.json")), !file.exists(paste0(h_area_f, ".aux.xml")))
stopifnot(abs(as.numeric(terra::global(r_ha[["cropland_total_area_ha"]], "sum", na.rm = TRUE)[1, 1]) - 800) < 1e-3)
stopifnot(identical(jsonlite::fromJSON(paste0(h_area_f, ".json"))$validation$status, "PASS"))

r_hp <- terra::rast(h_prod_f)
stopifnot(identical(names(r_hp), c(
  "cropland_total_production_t",
  "cropland_rainfed_med_production_t", "cropland_rainfed_vlo_production_t",
  "cropland_rainfed_med_Corn_production_t", "cropland_rainfed_vlo_Whea_production_t"
)))
stopifnot(all(get_cog_band_units(h_prod_f) == "t"))
stopifnot(!file.exists(paste0(h_prod_f, ".aux.json")), !file.exists(paste0(h_prod_f, ".aux.xml")))
stopifnot(abs(as.numeric(terra::global(r_hp[["cropland_total_production_t"]], "sum", na.rm = TRUE)[1, 1]) - 3040) < 1e-2)
stopifnot(identical(jsonlite::fromJSON(paste0(h_prod_f, ".json"))$validation$status, "PASS"))

r_yc <- terra::rast(y_crop_f)
stopifnot(identical(names(r_yc), c("yield_t_ha", "yield_t_ha_Corn", "yield_t_ha_Whea")))
stopifnot(all(get_cog_band_units(y_crop_f) == "t/ha"))
stopifnot(!file.exists(paste0(y_crop_f, ".aux.json")), !file.exists(paste0(y_crop_f, ".aux.xml")))
stopifnot(any(grepl("LAYOUT=COG", terra::describe(y_crop_f), fixed = TRUE)))

sys.source("./codes/14_plot_results.R", envir = env)
plot_png <- file.path(out_root, "plot", "cropland_target_comparison.png")
stopifnot(file.exists(plot_png), file.info(plot_png)$size > 1000)

sys.source("./codes/15_aggregate_simu_lu.R", envir = env)
simu_out <- readRDS(file.path(out_root, "simu_res", sprintf("%s_cropland_simu_globiom.rds", tag)))
stopifnot(identical(simu_out$run_id, tag))
## Verify preserved M3.rf -> HI mapping in script 15
m3_tech <- unique(simu_out$globiom_lu$ALLTECH[simu_out$globiom_lu$SPECIES == "Corn"])
stopifnot("HI" %in% m3_tech)

sys.source("./codes/16_run_report.R", envir = env)
rep_md   <- file.path(out_root, "report", sprintf("%s_cropland_run_report.md", tag))
rep_html <- file.path(out_root, "report", sprintf("%s_cropland_run_report.html", tag))
rep_objs <- file.path(out_root, "report", "cropland_report_objects.rds")
stopifnot(file.exists(rep_md), file.exists(rep_html), file.exists(rep_objs))
rep_objs_r <- readRDS(rep_objs)
stopifnot(all(c("na_country", "irri_miss", "shift_watch", "vars_country") %in% names(rep_objs_r)))
md_txt   <- paste(readLines(rep_md, warn = FALSE), collapse = "\n")
stopifnot(
  grepl("## 4. Additional Variables", md_txt, fixed = TRUE),
  grepl("FTN (kg N/ha)", md_txt, fixed = TRUE),
  grepl("OCPD/dOCPD missing (% area)", md_txt, fixed = TRUE),
  grepl("**Watch list", md_txt, fixed = TRUE)
)
if (file.exists(file.path(out_root, "report", "fig", "00_eu_overview.png"))) {
  stopifnot(
    file.exists(file.path(out_root, "report", "fig", "09_eu_water_soil_carbon.png")),
    grepl("07_map_irrigation_fulfilment.png", md_txt, fixed = TRUE),
    grepl("08_map_yield_shifter.png", md_txt, fixed = TRUE),
    grepl("09_eu_water_soil_carbon.png", md_txt, fixed = TRUE)
  )
}
html_txt <- paste(readLines(rep_html, warn = FALSE), collapse = "\n")
stopifnot(grepl('src="fig/', html_txt, fixed = TRUE))
stopifnot(!grepl('data:image/', html_txt, fixed = TRUE))

cat("ALL CROPLAND CONTRACT, OUTPUT, CONSERVATION, AND REPORT TESTS PASSED.\n")

