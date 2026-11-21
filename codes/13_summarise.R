##### CODE 13: resolve cropland country outputs explicitly (no globs), assert contracts,
##### verify area conservation, and export atomic RDS + canonical Parquets + JSON sidecars

expected_files <- vapply(
  seq_len(nrow(country_grid)),
  function(i) country_rds_path(RESULT_TAG, "cropland", country_grid$nuts0_id[i], country_grid$year[i]),
  character(1)
)
missing_files <- expected_files[!file.exists(expected_files)]
if (length(missing_files) > 0L) {
  stop(sprintf("[13_summarise] Missing %d expected country output file(s): %s",
               length(missing_files), paste(missing_files, collapse = ", ")))
}

crop_list  <- vector("list", length(expected_files))
alloc_list <- vector("list", length(expected_files))
irri_list  <- vector("list", length(expected_files))
diag_list  <- vector("list", length(expected_files))

for (i in seq_along(expected_files)) {
  check_file_hydrated(expected_files[i], check_magic = TRUE)
  pkg <- readRDS(expected_files[i])
  if (!identical(pkg$run_id, RESULT_TAG)) {
    stop(sprintf("[13_summarise] Run ID mismatch in %s: expected '%s', got '%s'.",
                 expected_files[i], RESULT_TAG, as.character(pkg$run_id)))
  }

  cs <- data.table::copy(data.table::as.data.table(pkg$crop_summary))
  cs[, `:=`(nuts0_id = as.character(pkg$nuts0_id), year = as.character(pkg$year), run_id = pkg$run_id)]
  crop_list[[i]] <- cs

  ir <- data.table::copy(data.table::as.data.table(pkg$irri_summary))
  if (nrow(ir) > 0L) {
    ir[, `:=`(nuts0_id = as.character(pkg$nuts0_id), year = as.character(pkg$year), run_id = pkg$run_id)]
  } else {
    ir <- data.table::data.table(
      crop_code = character(), max_irri_km2 = numeric(), target_irri_km2 = numeric(),
      actual_irri_km2 = numeric(), nuts0_id = character(), year = character(), run_id = character()
    )
  }
  irri_list[[i]] <- ir

  al <- data.table::copy(data.table::as.data.table(pkg$final_alloc))
  for (drop_c in intersect(c("area", "irrigation"), names(al))) al[, (drop_c) := NULL]
  al[, `:=`(
    nuts0_id = as.character(pkg$nuts0_id),
    year     = as.character(pkg$year),
    run_id   = pkg$run_id
  )]
  if (!"area_ha" %in% names(al)) al[, area_ha := area_km2 * 100]
  alloc_list[[i]] <- al

  diag_list[[i]] <- data.table::data.table(
    nuts0_id                  = as.character(pkg$nuts0_id),
    year                      = as.character(pkg$year),
    raster_table_max_rel_diff = if (!is.null(pkg$raster_table_max_rel_diff)) as.numeric(pkg$raster_table_max_rel_diff) else NA_real_,
    prior_kl_div              = if (!is.null(pkg$prior_kl_div)) as.numeric(pkg$prior_kl_div) else NA_real_,
    run_id                    = pkg$run_id
  )
}

crop_summary_all <- data.table::rbindlist(crop_list, fill = TRUE)
alloc_all        <- data.table::rbindlist(alloc_list, fill = TRUE)
irri_summary_all <- data.table::rbindlist(irri_list, fill = TRUE)
country_diag     <- data.table::rbindlist(diag_list, fill = TRUE)

assert_contract(
  alloc_all, "13_summarise/final_alloc",
  req_cols     = c("nuts0_id", "year", "grid_id", "crop_code", "mgmt_class", "area_km2", "area_ha"),
  key_cols     = c("nuts0_id", "year", "grid_id", "crop_code", "mgmt_class"),
  non_neg_cols = c("area_km2", "area_ha")
)
assert_contract(
  crop_summary_all, "13_summarise/crop_summary",
  req_cols = c("nuts0_id", "year", "crop_code", "final_area_km2", "target_area_km2", "final_prod_kt", "target_prod_kt", "adj_factor"),
  key_cols = c("nuts0_id", "year", "crop_code")
)
assert_contract(
  irri_summary_all, "13_summarise/irri_summary",
  req_cols    = c("nuts0_id", "year", "crop_code", "max_irri_km2", "target_irri_km2", "actual_irri_km2"),
  key_cols    = c("nuts0_id", "year", "crop_code"),
  allow_empty = TRUE
)
assert_contract(
  country_diag, "13_summarise/country_diag",
  req_cols = c("nuts0_id", "year", "raster_table_max_rel_diff", "prior_kl_div"),
  key_cols = c("nuts0_id", "year")
)

## Cross-table conservation check (no double counting or missing rows)
alloc_crop_km2 <- sum(alloc_all[crop_code != "OthAgr"]$area_km2, na.rm = TRUE)
sum_crop_km2   <- sum(crop_summary_all$final_area_km2, na.rm = TRUE)
if (abs(alloc_crop_km2 - sum_crop_km2) > 1e-6 * max(1, sum_crop_km2)) {
  stop(sprintf("[13_summarise] Area mismatch between alloc_all (%.6f km2) and crop_summary (%.6f km2).",
               alloc_crop_km2, sum_crop_km2))
}

agg_dir  <- file.path("output", RESULT_TAG, "aggregated")
dir.create(agg_dir, recursive = TRUE, showWarnings = FALSE)
agg_path <- file.path(agg_dir, sprintf("%s_cropland_aggregated.rds", RESULT_TAG))

agg_res <- list(
  run_id       = RESULT_TAG,
  crop_summary = crop_summary_all,
  final_alloc  = alloc_all,
  irri_summary = irri_summary_all,
  country_diag = country_diag
)
save_rds_atomic(agg_res, agg_path)

## Write 3 canonical Apache Parquet tables + JSON sidecars (spatial-downscaling.md Principle 8)
out_layer_cat <- file.path("output", RESULT_TAG, "cropland_layer_catalogue.csv")
manifest_rel  <- file.path("output", RESULT_TAG, "cropland_run_manifest.json")
yrs_str       <- paste(sort(unique(crop_summary_all$year)), collapse = ",")

pq_tables <- list(
  alloc        = alloc_all,
  crop_summary = crop_summary_all,
  irri_summary = irri_summary_all
)
for (nm in names(pq_tables)) {
  pq_f <- file.path(agg_dir, sprintf("%s_cropland_%s.parquet", RESULT_TAG, nm))
  save_parquet_atomic(pq_tables[[nm]], pq_f)
  write_output_sidecar(
    data_path     = pq_f,
    product_name  = paste0("ibiom_cropland_aggregated_", nm),
    run_id        = RESULT_TAG,
    year          = yrs_str,
    domain        = "cropland",
    spatial_meta  = list(crs_epsg = "EPSG:3035", grid_id_col = "grid_id", n_rows = nrow(pq_tables[[nm]])),
    legend_file   = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
    manifest_path = if (file.exists(manifest_rel)) manifest_rel else NULL
  )
}

message(sprintf("  [13_summarise] Combined %d country x year files into %s (+ 3 Parquet tables)",
                length(expected_files), agg_path))
