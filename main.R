##### MAIN CROPLAND DOWNSCALING PIPELINE (CDDS — harmonized onto cascadecore + rulebook contracts)
#####
##### 01-03  settings, input preparation, shared inputs
##### 04-12  per country x year: LUM startmap, priors, EPIC yields/vars, targets, area/irri/prod matching, outputs
##### 13-16  run-scoped summary, plots, SimU/GLOBIOM LU aggregation, report & manifest

rm(list = ls())
gc()

run_start_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

if (!file.exists("user_config.R")) stop("user_config.R not found.")
source("user_config.R")

library(dplyr)
library(tidyr)
library(sf)
library(readr)
library(terra)
library(exactextractr)
library(countrycode)
library(data.table)
library(stringr)

## Shared contracts, validation helpers & cascade-core solver engine
source("./codes/support/fun_contracts.R")
reset_geo_io_registry()
source("./codes/support/fun_area_balance_check.R")
source("./codes/support/fun_yield_ordering_check.R")
cascade_engine_info <- ensure_cascade_engine()

## Settings, input preparation, and shared inputs
source("./codes/01_settings.R")
source("./codes/02_prepare_inputs.R")
source("./codes/03_load_shared_inputs.R")

## Run-scoped directories
out_root <- file.path(get_output_dir(), RESULT_TAG)
for (sub in c("", "aggregated", "simu_res", "country_res", "raster_res", "raster_res/1km", "raster_res/100m", "plot", "report")) {
  dir.create(file.path(out_root, sub), recursive = TRUE, showWarnings = FALSE)
}

country_steps <- c(
  "04_initialize_country.R",
  "05_prepare_startmap.R",
  "06_prepare_priors.R",
  "07_load_epic.R",
  "08_prepare_targets.R",
  "09_area_matching.R",
  "10_irri_matching.R",
  "11_production_matching.R",
  "12_country_outputs.R"
)

if (!exists("SKIP_EXISTING")) SKIP_EXISTING <- FALSE

run_state <- new.env(parent = emptyenv())
run_state$failed_jobs <- character()
run_state$skipped_zero_jobs <- logical(nrow(country_grid))
manifest_fallbacks <- list()

need_100m_cog_crop <- exists("EXPORT_CROPLAND_SPATIAL", inherits = TRUE) && isTRUE(EXPORT_CROPLAND_SPATIAL) &&
  exists("OUTPUT_RESOLUTION", inherits = TRUE) && ("100m" %in% tolower(OUTPUT_RESOLUTION))

for (JOB in seq_len(nrow(country_grid))) {
  gc()
  job_nuts0 <- as.character(country_grid$nuts0_id[JOB])
  job_year  <- as.character(country_grid$year[JOB])
  res_file  <- country_rds_path(RESULT_TAG, "cropland", job_nuts0, job_year)
  fail_file <- country_fail_path(RESULT_TAG, "cropland", job_nuts0, job_year)
  cog_100m_file <- file.path(get_output_dir(), RESULT_TAG, "country_res",
                             sprintf("%s_cropland_summary_100m_%s_%s.tif", RESULT_TAG, job_nuts0, job_year))

  if (isTRUE(SKIP_EXISTING) && file.exists(res_file)) {
    if (!need_100m_cog_crop || file.exists(cog_100m_file)) {
      message(sprintf("↷ SKIPPING JOB: %d / %d (nuts0_id=%s, year=%s) — result exists",
                      JOB, nrow(country_grid), job_nuts0, job_year))
      skip_pkg <- tryCatch(readRDS(res_file), error = function(e) {
        warning(sprintf("[main] Failed reading skipped RDS %s for fallback collection: %s", res_file, conditionMessage(e)))
        NULL
      })
      if (!is.null(skip_pkg) && !is.null(skip_pkg$fallbacks) && nrow(skip_pkg$fallbacks) > 0L) {
        manifest_fallbacks[[length(manifest_fallbacks) + 1L]] <- skip_pkg$fallbacks
      }
      next
    }
    message(sprintf("↻ RE-RUNNING JOB: %d / %d (nuts0_id=%s, year=%s) — RDS exists but 100 m COG missing",
                    JOB, nrow(country_grid), job_nuts0, job_year))
  }

  message("\n=======================================================")
  message(sprintf("▶ STARTING CROPLAND JOB: %d / %d (nuts0_id=%s, year=%s)",
                  JOB, nrow(country_grid), job_nuts0, job_year))
  message("=======================================================\n")

  curr_fallbacks <- list()
  tryCatch({
    skip_zero_cropland <- FALSE
    for (step in country_steps) {
      message(sprintf("  [%s] %s...", substr(step, 1, 2), step))
      source(file.path("./codes", step), local = TRUE)
      if (isTRUE(skip_zero_cropland)) break
    }

    if (isTRUE(skip_zero_cropland)) {
      run_state$skipped_zero_jobs[JOB] <- TRUE
      if (length(curr_fallbacks) > 0L) manifest_fallbacks <- c(manifest_fallbacks, curr_fallbacks)
      if (file.exists(fail_file)) try(unlink(fail_file), silent = TRUE)
      message(sprintf("↷ EXCLUDED %s (%s): 0 managed cropland pixels in LUM", job_nuts0, job_year))
    } else {
      pkg <- list(
        run_id                    = RESULT_TAG,
        nuts0_id                  = job_nuts0,
        year                      = job_year,
        final_alloc               = final_alloc,
        crop_summary              = crop_summary,
        irri_summary              = overview_irri,
        raster_table_max_rel_diff = if (exists("raster_table_max_rel_diff")) raster_table_max_rel_diff else NA_real_,
        prior_kl_div              = if (exists("prior_kl_div")) prior_kl_div else NA_real_,
        fallbacks                 = if (length(curr_fallbacks) > 0L) data.table::rbindlist(curr_fallbacks, use.names = TRUE, fill = TRUE) else data.table::data.table()
      )
      save_rds_atomic(pkg, res_file, compress = isTRUE(KEEP_INTERMEDIATES) || isTRUE(SKIP_EXISTING))
      if (length(curr_fallbacks) > 0L) manifest_fallbacks <- c(manifest_fallbacks, curr_fallbacks)
      if (file.exists(fail_file)) try(unlink(fail_file), silent = TRUE)
      message(sprintf("✔ SUCCESS: Job %d (%s %s) saved to %s\n", JOB, job_nuts0, job_year, res_file))
    }
  }, error = function(e) {
    message("Error in iteration ", JOB, ": ", conditionMessage(e))
    run_state$failed_jobs <- c(run_state$failed_jobs, sprintf("%s_%s", job_nuts0, job_year))
    save_rds_atomic(list(nuts0_id = job_nuts0, year = job_year, error = conditionMessage(e)), fail_file)
  })
  suppressWarnings(rm(list = intersect(
    c("final_yields", "final_alloc", "crop_area", "temp_lum", "temp_eea",
      "save_priors", "area_alloc", "area_alloc_result", "other_agri_res",
      "curr_crop_pixels_100m", "crop_areas_lum", "pkg", "curr_fallbacks"),
    ls()
  )))
}

if (length(run_state$failed_jobs) > 0L) {
  stop(sprintf("Cropland pipeline stopped: %d country job(s) failed: %s",
               length(run_state$failed_jobs), paste(run_state$failed_jobs, collapse = ", ")))
}
if (any(run_state$skipped_zero_jobs)) {
  country_grid <- country_grid[!run_state$skipped_zero_jobs, , drop = FALSE]
}
if (nrow(country_grid) == 0L) {
  stop("Cropland pipeline stopped: 0 country jobs produced managed cropland outputs.")
}
suppressWarnings(rm(list = intersect(
  c("shared_epic_yields", "shared_epic_vars", "shared_globiom_yields", "shared_globiom_vars", "master_grid_1km"),
  ls()
)))
gc()

## Run manifest (Principle 9) before aggregation & reporting
git_cmd <- function(...) safe_git_cmd(...)
lum_files_resolved <- setNames(
  vapply(as.character(RUN_YEARS), function(y) resolve_lum_raster(y, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = FALSE), character(1)),
  as.character(RUN_YEARS)
)
cand_input_files <- c(
  master_spatial_map_pq_path, master_xwalk_globiom_pq_path,
  epic_yields_path, epic_vars_path, crop_mapping_csv_path,
  aquastat_irri_path, country_lookup_csv, crop_lookup_csv,
  lum_crop_classes_csv, cropland_layer_catalogue_csv
)
cand_input_files <- cand_input_files[!is.na(cand_input_files) & nzchar(cand_input_files) & file.exists(cand_input_files)]
manifest <- list(
  run_id              = RESULT_TAG,
  domain              = "cropland",
  start_utc           = run_start_utc,
  end_utc             = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  git_commit          = git_cmd("rev-parse", "HEAD")[1],
  git_branch          = git_cmd("rev-parse", "--abbrev-ref", "HEAD")[1],
  git_dirty           = length(git_cmd("status", "--porcelain", "--untracked-files=no")) > 0L,
  machine             = Sys.info()[["nodename"]],
  r_version           = R.version.string,
  engine_cascade_core = cascade_engine_info,
  lum_files           = as.list(lum_files_resolved),
  config = list(
    INPUT_DIR                        = INPUT_DIR,
    LUM_DIR                          = lum_dir_resolved,
    SHARED_INPUT_DIR                 = SHARED_INPUT_DIR,
    OUTPUT_DIR                       = get_output_dir(),
    RESULT_TAG                       = RESULT_TAG,
    RUN_YEARS                        = RUN_YEARS,
    CROPLAND_COUNTRIES               = CROPLAND_COUNTRIES,
    GLOBIOM_targets                  = GLOBIOM_targets,
    lum_crop_map                     = lum_crop_map,
    OUTPUT_RESOLUTION                = OUTPUT_RESOLUTION,
    KEEP_INTERMEDIATES               = isTRUE(KEEP_INTERMEDIATES),
    EXPORT_CROPLAND_SPATIAL          = EXPORT_CROPLAND_SPATIAL,
    EXPORT_COUNTRY_GPKG              = EXPORT_COUNTRY_GPKG,
    EXPORT_COUNTRY_1KM_MULTIBAND_COG = EXPORT_COUNTRY_1KM_MULTIBAND_COG,
    EXPORT_COUNTRY_100M_PARQUET      = EXPORT_COUNTRY_100M_PARQUET,
    EXPORT_CROPLAND_100M_PER_CROP    = EXPORT_CROPLAND_100M_PER_CROP
  ),
  spatial_mapping   = if (exists("master_spatial_map_pq_path")) master_spatial_map_pq_path else NA_character_,
  input_files       = cand_input_files,
  input_md5         = unname(tools::md5sum(cand_input_files)),
  fallbacks         = if (length(manifest_fallbacks) > 0L) data.table::rbindlist(manifest_fallbacks, use.names = TRUE, fill = TRUE) else data.table::data.table(),
  geo_files_read    = get_geo_io_manifest()$geo_files_read,
  geo_files_written = get_geo_io_manifest()$geo_files_written
)

## Aggregate across countries, plot, SimU aggregation, and report
source("./codes/13_summarise.R")
source("./codes/14_plot_results.R")
source("./codes/15_aggregate_simu_lu.R")
source("./codes/16_run_report.R")

geo_io_final <- get_geo_io_manifest()
manifest$fallbacks         <- if (length(manifest_fallbacks) > 0L) data.table::rbindlist(manifest_fallbacks, use.names = TRUE, fill = TRUE) else data.table::data.table()
manifest$geo_files_read    <- geo_io_final$geo_files_read
manifest$geo_files_written <- geo_io_final$geo_files_written
manifest$end_utc           <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
if (isTRUE(KEEP_INTERMEDIATES) || isTRUE(SKIP_EXISTING)) {
  save_rds_atomic(manifest, file.path(out_root, "cropland_run_manifest.rds"))
}
if (requireNamespace("jsonlite", quietly = TRUE)) {
  write_lines_atomic(
    jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE),
    file.path(out_root, "cropland_run_manifest.json")
  )
}
if (!isTRUE(KEEP_INTERMEDIATES) && !isTRUE(SKIP_EXISTING)) {
  prune_domain_intermediates(out_root, domain = "cropland", run_id = RESULT_TAG)
}
message("\n✔ Cropland pipeline finished cleanly.")
