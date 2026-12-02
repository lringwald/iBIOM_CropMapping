##### MAIN PASTURE & RUMINANT LIVESTOCK PIPELINE
#####
##### p02       prepare EPIC grassland, FAOSTAT accounting (QCL/GLE/EMN/EK), and Eurostat NUTS2 priors
##### p03       load shared grids, accounts, priors, and sourced reference constants
##### p04-p12   per country x year: LUM startmap, EPIC forage, gamma_c, 2D IPF livestock, milk/meat, GHG, exports
##### p13-p16   run-scoped summary, plots, SimU aggregation, independent benchmarks, report & manifest

rm(list = ls())
gc()

run_start_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

if (!file.exists("user_config.R")) stop("user_config.R not found.")
source("user_config.R")
source("codes/support/fun_contracts.R")
reset_geo_io_registry()
source("codes/01_settings.R")
source("codes/support/fun_pasture_contracts.R")

cascade_engine_info <- ensure_cascade_engine()

library(dplyr)
library(tidyr)
library(sf)
library(readr)
library(terra)
library(countrycode)
library(data.table)
library(stringr)

req_cfg <- c("INPUT_DIR", "PASTURE_RESULT_TAG", "PASTURE_RUN_YEARS", "lum_grass_map",
             "LIVESTOCK_ACCOUNTING_SOURCE", "FAOSTAT_EMISSION_SOURCE",
             "USE_EUROSTAT_PRIORS", "GWP_VERSION", "EXPORT_PASTURE_SPATIAL")
miss_cfg <- req_cfg[!vapply(req_cfg, exists, logical(1))]
if (length(miss_cfg) > 0L) stop("Missing required config options in user_config.R: ", paste(miss_cfg, collapse = ", "))

out_root <- file.path(get_output_dir(), PASTURE_RESULT_TAG)
for (sub in c("", "aggregated", "simu_res", "country_res", "raster_res", "raster_res/1km", "raster_res/100m", "plot", "report")) {
  dir.create(file.path(out_root, sub), recursive = TRUE, showWarnings = FALSE)
}

manifest_fallbacks <- list()

source("./codes/pasture/p02_prepare_pasture_inputs.R")
source("./codes/pasture/p03_load_shared_pasture.R")

country_steps <- c(
  "p04_initialize_country.R",
  "p05_prepare_pasture_startmap.R",
  "p07_load_epic_grass.R",
  "p09_livestock_disaggregation.R",
  "p10_milk_meat_production.R",
  "p11_emissions_accounting.R"
)

if (!exists("SKIP_EXISTING")) SKIP_EXISTING <- FALSE

run_state <- new.env(parent = emptyenv())
run_state$failed_jobs <- character()
run_state$skipped_zero_jobs <- logical(nrow(country_grid))

need_100m_cog_past <- exists("EXPORT_PASTURE_SPATIAL", inherits = TRUE) && isTRUE(EXPORT_PASTURE_SPATIAL) &&
  exists("OUTPUT_RESOLUTION", inherits = TRUE) && ("100m" %in% tolower(OUTPUT_RESOLUTION))

for (JOB in seq_len(nrow(country_grid))) {
  gc()
  job_nuts0 <- as.character(country_grid$nuts0_id[JOB])
  job_year  <- as.character(country_grid$year[JOB])
  res_file  <- pasture_country_rds_path(PASTURE_RESULT_TAG, job_nuts0, job_year)
  fail_file <- pasture_country_fail_path(PASTURE_RESULT_TAG, job_nuts0, job_year)
  cog_100m_file <- file.path(get_output_dir(), PASTURE_RESULT_TAG, "country_res",
                             sprintf("%s_pasture_100m_%s_%s.tif", PASTURE_RESULT_TAG, job_nuts0, job_year))

  if (isTRUE(SKIP_EXISTING) && file.exists(res_file)) {
    if (!need_100m_cog_past || file.exists(cog_100m_file)) {
      message(sprintf("↷ SKIPPING JOB: %d / %d (nuts0_id=%s, year=%s) — result exists",
                      JOB, nrow(country_grid), job_nuts0, job_year))
      skip_pkg <- tryCatch(readRDS(res_file), error = function(e) {
        warning(sprintf("[main_pasture] Failed reading skipped RDS %s for fallback collection: %s", res_file, conditionMessage(e)))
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

  message(sprintf("\n=== [%d/%d] %s (%s) ===", JOB, nrow(country_grid), job_nuts0, job_year))
  tryCatch({
    skip_zero_pasture <- FALSE
    curr_fallbacks <- list()
    for (step in country_steps) {
      source(file.path("./codes/pasture", step), local = TRUE)
      if (isTRUE(skip_zero_pasture)) break
    }
    if (isTRUE(skip_zero_pasture)) {
      run_state$skipped_zero_jobs[JOB] <- TRUE
      if (length(curr_fallbacks) > 0L) {
        manifest_fallbacks <- c(manifest_fallbacks, curr_fallbacks)
      }
      if (file.exists(fail_file)) try(unlink(fail_file), silent = TRUE)
      message(sprintf("↷ EXCLUDED %s (%s): 0 managed pasture pixels in LUM", job_nuts0, job_year))
    } else {
      source("./codes/pasture/p12_country_outputs.R", local = TRUE)
      if (file.exists(fail_file)) try(unlink(fail_file), silent = TRUE)
      message(sprintf("✔ COMPLETED %s (%s)", job_nuts0, job_year))
    }
  }, error = function(e) {
    message(sprintf("✘ FAILED %s (%s): %s", job_nuts0, job_year, conditionMessage(e)))
    run_state$failed_jobs <- c(run_state$failed_jobs, sprintf("%s_%s", job_nuts0, job_year))
    save_rds_atomic(list(nuts0_id = job_nuts0, year = job_year, error = conditionMessage(e)), fail_file)
  })
  suppressWarnings(rm(list = intersect(
    c("temp_pasture", "alloc_sp", "lum_summary", "cell_summary", "curr_pasture_pixels_100m", "curr_grid", "country_pkg"),
    ls()
  )))
}

if (length(run_state$failed_jobs) > 0L) {
  stop(sprintf("Pipeline stopped: %d country job(s) failed: %s",
               length(run_state$failed_jobs), paste(run_state$failed_jobs, collapse = ", ")))
}
if (any(run_state$skipped_zero_jobs)) {
  country_grid <- country_grid[!run_state$skipped_zero_jobs, , drop = FALSE]
}
if (nrow(country_grid) == 0L) {
  stop("Pipeline stopped: 0 country jobs produced managed pasture outputs.")
}
suppressWarnings(rm(list = intersect(c("grid_1km_all", "EPIC_grass_params"), ls())))
gc()

source("./codes/pasture/p13_summarise.R")
source("./codes/pasture/p15_aggregate_simu_lu.R")
source("./codes/pasture/p13b_performance_checks.R")
source("./codes/pasture/p14_plot_results.R")

git_cmd <- function(...) safe_git_cmd(...)
lum_files_resolved <- setNames(
  vapply(as.character(PASTURE_RUN_YEARS), function(y) resolve_lum_raster(y, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = FALSE), character(1)),
  as.character(PASTURE_RUN_YEARS)
)
fb_final_p <- if (exists("agg_bundle", inherits = TRUE) && !is.null(agg_bundle$fallbacks)) {
  agg_bundle$fallbacks
} else if (length(manifest_fallbacks) > 0L) {
  data.table::rbindlist(manifest_fallbacks, use.names = TRUE, fill = TRUE)
} else {
  data.table::data.table()
}
ld_max_p <- if (exists("agg_bundle", inherits = TRUE) && !is.null(agg_bundle$ledger) && nrow(agg_bundle$ledger) > 0L) {
  max(abs(agg_bundle$ledger$rel_diff), na.rm = TRUE)
} else {
  NA_real_
}

manifest <- list(
  run_id              = PASTURE_RESULT_TAG,
  domain              = "pasture",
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
    PASTURE_RESULT_TAG               = PASTURE_RESULT_TAG,
    PASTURE_RUN_YEARS                = PASTURE_RUN_YEARS,
    PASTURE_COUNTRIES                = PASTURE_COUNTRIES,
    lum_grass_map                    = lum_grass_map,
    LIVESTOCK_ACCOUNTING_SOURCE      = LIVESTOCK_ACCOUNTING_SOURCE,
    FAOSTAT_EMISSION_SOURCE          = FAOSTAT_EMISSION_SOURCE,
    USE_EUROSTAT_PRIORS              = USE_EUROSTAT_PRIORS,
    GAMMA_LEVEL                      = GAMMA_LEVEL,
    GWP_VERSION                      = GWP_VERSION,
    OUTPUT_RESOLUTION                = OUTPUT_RESOLUTION,
    KEEP_INTERMEDIATES               = isTRUE(KEEP_INTERMEDIATES),
    EXPORT_PASTURE_SPATIAL           = EXPORT_PASTURE_SPATIAL,
    EXPORT_COUNTRY_GPKG              = EXPORT_COUNTRY_GPKG,
    EXPORT_COUNTRY_1KM_MULTIBAND_COG = EXPORT_COUNTRY_1KM_MULTIBAND_COG,
    EXPORT_COUNTRY_100M_PARQUET      = EXPORT_COUNTRY_100M_PARQUET
  ),
  input_md5 = unname(tools::md5sum(c(
    epic_grass_pq_path, epic_grass_ref_pq_path, faostat_accounts_pq_path,
    eurostat_priors_lsk_pq_path, eurostat_priors_milk_pq_path, eurostat_priors_mfa_pq_path,
    grid_1km_map_path, pasture_constants_csv, lum_grass_classes_csv, pasture_band_catalogue_csv
  ))),
  input_files = c(
    epic_grass_pq_path, epic_grass_ref_pq_path, faostat_accounts_pq_path,
    eurostat_priors_lsk_pq_path, eurostat_priors_milk_pq_path, eurostat_priors_mfa_pq_path,
    grid_1km_map_path, pasture_constants_csv, lum_grass_classes_csv, pasture_band_catalogue_csv
  ),
  fallbacks           = fb_final_p,
  ledger_max_rel_diff = ld_max_p,
  geo_files_read      = get_geo_io_manifest()$geo_files_read,
  geo_files_written   = get_geo_io_manifest()$geo_files_written
)

source("./codes/pasture/p16_run_report.R")

geo_io_final <- get_geo_io_manifest()
manifest$geo_files_read    <- geo_io_final$geo_files_read
manifest$geo_files_written <- geo_io_final$geo_files_written
manifest$end_utc           <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
if (isTRUE(KEEP_INTERMEDIATES) || isTRUE(SKIP_EXISTING)) {
  save_rds_atomic(manifest, file.path(out_root, "pasture_run_manifest.rds"))
}
if (requireNamespace("jsonlite", quietly = TRUE)) {
  write_lines_atomic(jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE), file.path(out_root, "pasture_run_manifest.json"))
}
if (!isTRUE(KEEP_INTERMEDIATES) && !isTRUE(SKIP_EXISTING)) {
  prune_domain_intermediates(out_root, domain = "pasture", run_id = PASTURE_RESULT_TAG)
}
message("\n✔ Pasture & Livestock pipeline finished cleanly.")
