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

out_root <- file.path("output", PASTURE_RESULT_TAG)
for (sub in c("", "aggregated", "simu_res", "country_res", "plot", "report")) {
  dir.create(file.path(out_root, sub), recursive = TRUE, showWarnings = FALSE)
}

manifest_ledger    <- list()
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

for (JOB in seq_len(nrow(country_grid))) {
  gc()
  job_nuts0 <- as.character(country_grid$nuts0_id[JOB])
  job_year  <- as.character(country_grid$year[JOB])
  res_file  <- pasture_country_rds_path(PASTURE_RESULT_TAG, job_nuts0, job_year)
  fail_file <- pasture_country_fail_path(PASTURE_RESULT_TAG, job_nuts0, job_year)

  if (isTRUE(SKIP_EXISTING) && file.exists(res_file)) {
    message(sprintf("↷ SKIPPING JOB: %d / %d (nuts0_id=%s, year=%s) — result exists",
                    JOB, nrow(country_grid), job_nuts0, job_year))
    next
  }

  message(sprintf("\n=== [%d/%d] %s (%s) ===", JOB, nrow(country_grid), job_nuts0, job_year))
  tryCatch({
    for (step in country_steps) {
      source(file.path("./codes/pasture", step), local = TRUE)
    }
    source("./codes/pasture/p12_country_outputs.R", local = TRUE)
    if (file.exists(fail_file)) file.remove(fail_file)
    message(sprintf("✔ COMPLETED %s (%s)", job_nuts0, job_year))
  }, error = function(e) {
    message(sprintf("✘ FAILED %s (%s): %s", job_nuts0, job_year, conditionMessage(e)))
    save_rds_atomic(list(nuts0_id = job_nuts0, year = job_year, error = conditionMessage(e)), fail_file)
  })
}

failed_files <- list.files(out_root, pattern = "^FAILED_pasture_", full.names = TRUE)
if (length(failed_files) > 0L) {
  stop(sprintf("Pipeline stopped: %d country job(s) failed: %s",
               length(failed_files), paste(basename(failed_files), collapse = ", ")))
}

source("./codes/pasture/p13_summarise.R")
source("./codes/pasture/p15_aggregate_simu_lu.R")
source("./codes/pasture/p13b_performance_checks.R")
source("./codes/pasture/p14_plot_results.R")

git_cmd <- function(...) tryCatch(system2("git", c(...), stdout = TRUE, stderr = FALSE), error = function(e) NA_character_)
lum_files_resolved <- setNames(
  vapply(as.character(PASTURE_RUN_YEARS), function(y) resolve_lum_raster(y, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = FALSE), character(1)),
  as.character(PASTURE_RUN_YEARS)
)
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
    INPUT_DIR                   = INPUT_DIR,
    LUM_DIR                     = lum_dir_resolved,
    SHARED_INPUT_DIR            = SHARED_INPUT_DIR,
    PASTURE_RESULT_TAG          = PASTURE_RESULT_TAG,
    PASTURE_RUN_YEARS           = PASTURE_RUN_YEARS,
    PASTURE_COUNTRIES           = PASTURE_COUNTRIES,
    lum_grass_map               = lum_grass_map,
    LIVESTOCK_ACCOUNTING_SOURCE = LIVESTOCK_ACCOUNTING_SOURCE,
    FAOSTAT_EMISSION_SOURCE     = FAOSTAT_EMISSION_SOURCE,
    USE_EUROSTAT_PRIORS         = USE_EUROSTAT_PRIORS,
    GWP_VERSION                 = GWP_VERSION,
    OUTPUT_RESOLUTION           = OUTPUT_RESOLUTION,
    EXPORT_PASTURE_SPATIAL      = EXPORT_PASTURE_SPATIAL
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
  )
)
save_rds_atomic(manifest, file.path(out_root, "pasture_run_manifest.rds"))
if (requireNamespace("jsonlite", quietly = TRUE)) {
  write_lines_atomic(jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE), file.path(out_root, "pasture_run_manifest.json"))
}

source("./codes/pasture/p16_run_report.R")
message("\n✔ Pasture & Livestock pipeline finished cleanly.")
