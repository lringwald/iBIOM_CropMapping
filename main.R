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
source("./codes/support/fun_area_balance_check.R")
source("./codes/support/fun_yield_ordering_check.R")
cascade_engine_info <- ensure_cascade_engine()

## Settings, input preparation, and shared inputs
source("./codes/01_settings.R")
source("./codes/02_prepare_inputs.R")
source("./codes/03_load_shared_inputs.R")

## Run-scoped directories
out_root <- file.path("output", RESULT_TAG)
for (sub in c("", "aggregated", "simu_res", "country_res", "plot", "report")) {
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

for (JOB in seq_len(nrow(country_grid))) {
  gc()
  job_nuts0 <- as.character(country_grid$nuts0_id[JOB])
  job_year  <- as.character(country_grid$year[JOB])
  res_file  <- country_rds_path(RESULT_TAG, "cropland", job_nuts0, job_year)
  fail_file <- country_fail_path(RESULT_TAG, "cropland", job_nuts0, job_year)

  if (isTRUE(SKIP_EXISTING) && file.exists(res_file)) {
    message(sprintf("↷ SKIPPING JOB: %d / %d (nuts0_id=%s, year=%s) — result exists",
                    JOB, nrow(country_grid), job_nuts0, job_year))
    next
  }

  message("\n=======================================================")
  message(sprintf("▶ STARTING CROPLAND JOB: %d / %d (nuts0_id=%s, year=%s)",
                  JOB, nrow(country_grid), job_nuts0, job_year))
  message("=======================================================\n")

  tryCatch({
    for (step in country_steps) {
      message(sprintf("  [%s] %s...", substr(step, 1, 2), step))
      source(file.path("./codes", step), local = TRUE)
    }

    pkg <- list(
      run_id                    = RESULT_TAG,
      nuts0_id                  = job_nuts0,
      year                      = job_year,
      final_alloc               = final_alloc,
      crop_summary              = crop_summary,
      area_alloc_result         = area_alloc_result,
      irri_summary              = overview_irri,
      raster_table_max_rel_diff = if (exists("raster_table_max_rel_diff")) raster_table_max_rel_diff else NA_real_,
      prior_kl_div              = if (exists("prior_kl_div")) prior_kl_div else NA_real_
    )
    save_rds_atomic(pkg, res_file)
    if (file.exists(fail_file)) file.remove(fail_file)
    message(sprintf("✔ SUCCESS: Job %d (%s %s) saved to %s\n", JOB, job_nuts0, job_year, res_file))
  }, error = function(e) {
    message("Error in iteration ", JOB, ": ", conditionMessage(e))
    save_rds_atomic(list(nuts0_id = job_nuts0, year = job_year, error = conditionMessage(e)), fail_file)
  })
}

failed_files <- list.files(out_root, pattern = "^FAILED_cropland_", full.names = TRUE)
if (length(failed_files) > 0L) {
  stop(sprintf("Cropland pipeline stopped: %d country job(s) failed: %s",
               length(failed_files), paste(basename(failed_files), collapse = ", ")))
}

## Run manifest (Principle 9) before aggregation & reporting
git_cmd <- function(...) tryCatch(system2("git", c(...), stdout = TRUE, stderr = FALSE), error = function(e) NA_character_)
lum_files_resolved <- setNames(
  vapply(as.character(RUN_YEARS), function(y) resolve_lum_raster(y, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = FALSE), character(1)),
  as.character(RUN_YEARS)
)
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
    INPUT_DIR               = INPUT_DIR,
    LUM_DIR                 = lum_dir_resolved,
    SHARED_INPUT_DIR        = SHARED_INPUT_DIR,
    RESULT_TAG              = RESULT_TAG,
    RUN_YEARS               = RUN_YEARS,
    CROPLAND_COUNTRIES      = CROPLAND_COUNTRIES,
    GLOBIOM_targets         = GLOBIOM_targets,
    lum_crop_map            = lum_crop_map,
    OUTPUT_RESOLUTION       = OUTPUT_RESOLUTION,
    EXPORT_CROPLAND_SPATIAL = EXPORT_CROPLAND_SPATIAL
  ),
  spatial_mapping = if (exists("master_spatial_map_pq_path")) master_spatial_map_pq_path else NA_character_
)
save_rds_atomic(manifest, file.path(out_root, "cropland_run_manifest.rds"))
if (requireNamespace("jsonlite", quietly = TRUE)) {
  write_lines_atomic(
    jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE),
    file.path(out_root, "cropland_run_manifest.json")
  )
}

## Aggregate across countries, plot, SimU aggregation, and report
source("./codes/13_summarise.R")
source("./codes/14_plot_results.R")
source("./codes/15_aggregate_simu_lu.R")
source("./codes/16_run_report.R")
message("\n✔ Cropland pipeline finished cleanly.")
