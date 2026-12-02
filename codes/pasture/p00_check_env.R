##### PASTURE ENV CHECK: verify R version, packages, GDAL drivers, and project input paths
##### Run from repo root: Rscript codes/pasture/p00_check_env.R

required_pkgs <- c(
  "dplyr", "tidyr", "sf", "readr", "terra", "exactextractr",
  "countrycode", "data.table", "stringr", "ggplot2", "patchwork",
  "eurostat", "giscoR", "knitr", "markdown", "readxl", "scales", "arrow", "jsonlite",
  "devtools", "nloptr", "matrixStats", "cli"
)

cat("=== R Environment Check ===\n")
cat("Working directory:", getwd(), "\n")
cat("R version        :", R.version.string, "\n")

pkg_status <- sapply(required_pkgs, requireNamespace, quietly = TRUE)
cat("\n=== Required Packages ===\n")
for (p in names(pkg_status)) {
  ver <- if (pkg_status[[p]]) as.character(utils::packageVersion(p)) else "MISSING"
  cat(sprintf("  %-15s : %s\n", p, ver))
}

missing_pkgs <- names(pkg_status)[!pkg_status]
if (length(missing_pkgs) > 0L) {
  stop("Missing required R packages: ", paste(missing_pkgs, collapse = ", "))
}

cat("\n=== GDAL / Spatial Drivers ===\n")
v_drivers <- sf::st_drivers()$name
r_drivers <- terra::gdal(drivers = TRUE)
cat("  GPKG driver    :", "GPKG" %in% v_drivers, "\n")
cat("  Parquet driver :", "Parquet" %in% v_drivers, "(arrow fallback available:", pkg_status[["arrow"]], ")\n")
cat("  COG raster drv :", "COG" %in% r_drivers$name, "(GTiff:", "GTiff" %in% r_drivers$name, ")\n")

cat("\n=== Configuration & Project Input Paths ===\n")
if (!file.exists("user_config.R")) {
  stop("user_config.R not found. Copy user_config_TEMPLATE.R to user_config.R first.")
}
source("user_config.R")
source("codes/support/fun_contracts.R")
source("codes/01_settings.R")
source("codes/support/fun_pasture_contracts.R")

task_mode     <- tolower(Sys.getenv("TASK", "pasture"))
need_pasture  <- task_mode %in% c("trial", "pasture", "all", "check")
need_cropland <- task_mode %in% c("cropland", "all")

cat("  TASK             :", task_mode, "\n")
cat("  INPUT_DIR        :", INPUT_DIR, "\n")
cat("  LUM_DIR          :", lum_dir_resolved, "\n")
cat("  SHARED_INPUT_DIR :", SHARED_INPUT_DIR, "\n")
cat("  PASTURE_TAG      :", PASTURE_RESULT_TAG, "\n")
cat("  PASTURE_YEARS    :", paste(PASTURE_RUN_YEARS, collapse = ", "), "\n")
cat("  CROPLAND_YEARS   :", paste(RUN_YEARS, collapse = ", "), "\n")

check_path <- function(label, path, required = TRUE) {
  ok <- !is.null(path) && nzchar(path) && (file.exists(path) || dir.exists(path))
  cat(sprintf("  %-26s : %s (%s)\n", label, ifelse(ok, "OK", if (required) "MISSING" else "OPTIONAL"), path))
  if (required && !ok) return(FALSE)
  TRUE
}

all_ok <- TRUE
has_shared_inputs <- nzchar(SHARED_INPUT_DIR) && dir.exists(SHARED_INPUT_DIR)
all_ok <- check_path("INPUT_DIR", INPUT_DIR, required = !has_shared_inputs) && all_ok
all_ok <- check_path("lum_dir_resolved", lum_dir_resolved, required = FALSE) && all_ok
check_yrs <- unique(c(
  if (need_pasture) as.character(PASTURE_RUN_YEARS) else character(),
  if (need_cropland) as.character(RUN_YEARS) else character()
))
for (yr in check_yrs) {
  lum_resolved <- resolve_lum_raster(yr, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = FALSE)
  ok_lum <- nzchar(lum_resolved) && check_path(paste0("LUM_", yr), lum_resolved, required = TRUE)
  if (ok_lum) {
    check_file_hydrated(lum_resolved, check_magic = TRUE)
    cat(sprintf("  %-26s : OK (BigTIFF/TIFF header verified)\n", paste0("LUM_", yr, " header")))
  }
  all_ok <- ok_lum && all_ok
}
all_ok <- check_path("Master 1km mapping", master_spatial_map_pq_path, required = TRUE) && all_ok
all_ok <- check_path("Master GLOBIOM xwalk", master_xwalk_globiom_pq_path, required = TRUE) && all_ok
all_ok <- check_path("Country grid", country_grid_path, required = TRUE) && all_ok

if (need_pasture) {
  need_raw_epic <- !all(file.exists(c(epic_grass_pq_path, epic_grass_ref_pq_path)))
  need_raw_tgt  <- !all(file.exists(c(
    faostat_accounts_pq_path,
    eurostat_priors_lsk_pq_path, eurostat_priors_milk_pq_path, eurostat_priors_mfa_pq_path
  )))
  all_ok <- check_path("EPIC grass Parquet", epic_grass_pq_path, required = FALSE) && all_ok
  all_ok <- check_path("EPIC grass REF Parquet", epic_grass_ref_pq_path, required = FALSE) && all_ok
  all_ok <- check_path("EPIC Grassland YLDF", file.path(epic_grass_raw_dir, "YLDF"), required = need_raw_epic) && all_ok
  all_ok <- check_path("EPIC Grassland Ext", file.path(epic_grass_raw_dir, "Externalities"), required = need_raw_epic) && all_ok
  all_ok <- check_path("FAOSTAT accounts Parquet", faostat_accounts_pq_path, required = FALSE) && all_ok
  all_ok <- check_path("Eurostat lsk Parquet", eurostat_priors_lsk_pq_path, required = FALSE) && all_ok
  all_ok <- check_path("Eurostat milk Parquet", eurostat_priors_milk_pq_path, required = FALSE) && all_ok
  all_ok <- check_path("Eurostat mfa Parquet", eurostat_priors_mfa_pq_path, required = FALSE) && all_ok
  all_ok <- check_path("Pasture target dir", pasture_target_dir, required = need_raw_tgt) && all_ok
}

if (need_cropland) {
  all_ok <- check_path("Cropland prior dir", prior_dir, required = TRUE) && all_ok
  all_ok <- check_path("EPIC crop yields", epic_yields_path, required = TRUE) && all_ok
  all_ok <- check_path("EPIC crop vars", epic_vars_path, required = TRUE) && all_ok
  all_ok <- check_path("CROP_mapping.csv", crop_mapping_csv_path, required = TRUE) && all_ok
  all_ok <- check_path("AQUASTAT irri CSV", aquastat_irri_path, required = TRUE) && all_ok
  for (yr in as.character(RUN_YEARS)) {
    prior_cands <- sort(list.files(prior_dir, full.names = TRUE))
    prior_cands <- prior_cands[!grepl("\\.(ovr|qml|aux|xml|yaml|json|csv|txt)$", prior_cands, ignore.case = TRUE)]
    prior_yr <- prior_cands[grepl(yr, basename(prior_cands))]
    ok_pr <- length(prior_yr) == 1L && file.exists(prior_yr[1L])
    cat(sprintf("  %-26s : %s (%s)\n", paste0("Storm prior ", yr), ifelse(ok_pr, "OK", "MISSING"),
                if (length(prior_yr) > 0L) prior_yr[1L] else prior_dir))
    if (ok_pr) check_file_hydrated(prior_yr[1L], check_magic = TRUE)
    all_ok <- ok_pr && all_ok

    ir_p <- resolve_irri_raster(yr, input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
    all_ok <- check_path(paste0("Bonn irri ", yr), ir_p, required = TRUE) && all_ok
    win_tag <- c("2000" = "1998_2002", "2010" = "2008_2012", "2018" = "2016_2020")[yr]
    if (is.na(win_tag)) win_tag <- sprintf("%d_%d", as.integer(yr) - 2L, as.integer(yr) + 2L)
    fao_c_p <- resolve_input_path(sprintf("targets/faostat_avg_%s.rds", win_tag), input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
    qcl_z_p <- file.path(faostat_raw_dir, "Production_Crops_Livestock_E_Europe.zip")
    ok_t <- file.exists(fao_c_p) || file.exists(qcl_z_p)
    cat(sprintf("  %-26s : %s (%s)\n", paste0("FAO crop targets ", yr), ifelse(ok_t, "OK", "MISSING"), ifelse(file.exists(fao_c_p), fao_c_p, qcl_z_p)))
    all_ok <- ok_t && all_ok
  }
}

if (!all_ok) {
  stop("One or more required input paths were not found across INPUT_DIR, LUM_DIR, or SHARED_INPUT_DIR.")
}

cat("\n=== Cascade-Core Allocation Engine ===\n")
eng <- ensure_cascade_engine()
cat("  fienberg() ok  :", exists("fienberg", where = asNamespace("cascadecore"), mode = "function"), "\n")
cat("  downscale() ok :", exists("downscale", where = asNamespace("cascadecore"), mode = "function"), "\n")

cat("\nEnvironment check PASSED.\n")
