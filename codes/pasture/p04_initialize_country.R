##### PASTURE p04: initialize country x year inputs and contracts

curr_year  <- as.character(country_grid$year[JOB])
curr_nuts0 <- as.character(country_grid$nuts0_id[JOB])
c_row <- country_lookup[nuts0_id == curr_nuts0]
country_label <- if (nrow(c_row) == 1L) c_row$country_label[1L] else as.character(country_grid$country_label[JOB])

lum_file <- resolve_lum_raster(curr_year, lum_dir = lum_dir_resolved, input_dir = INPUT_DIR, must_exist = TRUE)
check_file_hydrated(lum_file, check_magic = TRUE)

message(sprintf("  [p04] LUM layer: %s", lum_file))

if (!exists("curr_fallbacks", inherits = FALSE)) curr_fallbacks <- list()
curr_ledger <- list()

curr_grid <- grid_1km_all[nuts0_id == curr_nuts0]
if (nrow(curr_grid) == 0L) {
  stop(sprintf("[p04] No 1 km grid cells found for nuts0_id='%s'.", curr_nuts0))
}

if ("epic_simu_imputed" %in% names(curr_grid)) {
  n_simu_imp <- sum(isTRUE(curr_grid$epic_simu_imputed) | (!is.na(curr_grid$epic_simu_imputed) & curr_grid$epic_simu_imputed))
  if (n_simu_imp > 0L) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "p04_initialize", nuts0_id = curr_nuts0, year = curr_year,
      kind = "epic_simu_nn_imputed", requested = "direct 1 km EPIC SimUID",
      used = sprintf("%d coastal/buffer cells via epic_simu_id_imputed", n_simu_imp),
      affected_share = n_simu_imp / nrow(curr_grid),
      reason = "Master spatial mapping used nearest-neighbor epic_simu_id_imputed on border/coastal cells"
    )
  }
}

foreign_nuts2 <- curr_grid[is.na(nuts2_id) | substr(nuts2_id, 1L, 2L) != curr_nuts0]
if (nrow(foreign_nuts2) > 0L) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "p04_initialize", nuts0_id = curr_nuts0, year = curr_year,
    kind = "border_nuts2_mismatch", requested = paste0(curr_nuts0, "*"),
    used = paste(unique(foreign_nuts2$nuts2_id), collapse = ","),
    affected_share = nrow(foreign_nuts2) / nrow(curr_grid),
    reason = "1 km border cells carry neighboring imputed NUTS2 codes; priors fall back to national shares on these cells"
  )
}

curr_accounts <- faostat_accounts[nuts0_id == curr_nuts0 & year == curr_year]
assert_contract(
  curr_accounts, sprintf("p04/%s_%s/faostat_accounts", curr_nuts0, curr_year),
  req_cols = c("nuts0_id", "year", "species", "heads", "lsu", "lsu_per_head",
               "milk_t", "meat_t", "ch4_enteric_t", "ch4_manure_mgt_t",
               "n2o_manure_mgt_total_t", "n2o_pasture_prp_total_t", "n2o_manure_applied_total_t"),
  key_cols = "species",
  non_neg_cols = c("heads", "lsu")
)
if (nrow(curr_accounts) != 4L) {
  stop(sprintf("[p04] Expected 4 ruminant species for %s %s, got %d.",
               curr_nuts0, curr_year, nrow(curr_accounts)))
}

curr_eurostat_lsk  <- eurostat_priors$nuts2_livestock[nuts0_id == curr_nuts0 & year == curr_year]
curr_eurostat_milk <- eurostat_priors$nuts2_milk[nuts0_id == curr_nuts0 & year == curr_year]
curr_eurostat_mfa  <- eurostat_priors$nat_mfa[nuts0_id == curr_nuts0 & year == curr_year]

message(sprintf("  [p04] %s (%s): %d grid cells, %.2f M LSU (FAOSTAT)",
                curr_nuts0, curr_year, nrow(curr_grid), sum(curr_accounts$lsu, na.rm = TRUE) / 1e6))
