##### PASTURE p02: prepare required inputs if missing, stale-schema, or listed in FORCE_PREP
##### Offline sync handles cached eurostat_priors_nuts2.rds -> canonical snake_case Parquets without API calls.

if (!exists("FORCE_PREP")) FORCE_PREP <- character()

has_cols_pq <- function(pq_path, req_cols) {
  if (!file.exists(pq_path)) return(FALSE)
  sch_names <- names(arrow::open_dataset(pq_path)$schema)
  all(req_cols %in% sch_names)
}

## Offline sync for cached Eurostat priors (converts legacy region/NUTS2 columns to nuts0_id/nuts2_id without network API)
need_euro_sync <- file.exists(eurostat_priors_rds_path) &&
  !"eurostat_priors" %in% FORCE_PREP && (
    !all(file.exists(c(eurostat_priors_lsk_pq_path, eurostat_priors_milk_pq_path, eurostat_priors_mfa_pq_path))) ||
    !has_cols_pq(eurostat_priors_lsk_pq_path, c("nuts0_id", "nuts2_id")) ||
    !has_cols_pq(eurostat_priors_milk_pq_path, c("nuts0_id", "nuts2_id")) ||
    !has_cols_pq(eurostat_priors_mfa_pq_path, "nuts0_id")
  )

if (need_euro_sync) {
  ep_cached <- readRDS(eurostat_priors_rds_path)
  ep_lsk_c  <- standardize_spatial_keys(ep_cached$nuts2_livestock)
  ep_milk_c <- standardize_spatial_keys(ep_cached$nuts2_milk)
  ep_mfa_c  <- standardize_spatial_keys(ep_cached$nat_mfa)
  save_parquet_atomic(ep_lsk_c, eurostat_priors_lsk_pq_path)
  save_parquet_atomic(ep_milk_c, eurostat_priors_milk_pq_path)
  save_parquet_atomic(ep_mfa_c, eurostat_priors_mfa_pq_path)
  write_output_sidecar(eurostat_priors_lsk_pq_path, "eurostat_priors_nuts2_livestock", "cached_rds_sync", domain = "pasture")
  write_output_sidecar(eurostat_priors_milk_pq_path, "eurostat_priors_nuts2_milk", "cached_rds_sync", domain = "pasture")
  write_output_sidecar(eurostat_priors_mfa_pq_path, "eurostat_priors_nat_mfa", "cached_rds_sync", domain = "pasture")
  rm(ep_cached, ep_lsk_c, ep_milk_c, ep_mfa_c)
}

## Also check if EPIC_grass or faostat_accounts Parquets still carry legacy uppercase columns and auto-trigger prep if so
if (file.exists(epic_grass_pq_path) && !has_cols_pq(epic_grass_pq_path, c("simu_id", "lum_class", "yldf_t_dm_ha"))) {
  FORCE_PREP <- union(FORCE_PREP, "epic_grass")
}
if (file.exists(faostat_accounts_pq_path) &&
    !has_cols_pq(faostat_accounts_pq_path, c("nuts0_id", "year_window", "ch4_enteric_t"))) {
  FORCE_PREP <- union(FORCE_PREP, "faostat_accounts")
}

pasture_prep_steps <- list(
  list(
    name   = "master_spatial_mapping",
    script = "prep_master_spatial_mapping.R",
    out    = c(master_spatial_map_pq_path, master_xwalk_globiom_pq_path)
  ),
  list(
    name   = "country_grid",
    script = "prep_country_grid.R",
    out    = country_grid_path
  ),
  list(
    name   = "epic_grass",
    script = "prep_epic_grass.R",
    out    = c(epic_grass_pq_path, epic_grass_ref_pq_path)
  ),
  list(
    name   = "faostat_accounts",
    script = "prep_faostat_accounts.R",
    out    = faostat_accounts_pq_path
  ),
  list(
    name   = "eurostat_priors",
    script = "prep_eurostat_priors.R",
    out    = c(eurostat_priors_lsk_pq_path, eurostat_priors_milk_pq_path, eurostat_priors_mfa_pq_path)
  )
)

ran_any_prep <- FALSE
for (step in pasture_prep_steps) {
  if (all(file.exists(step$out)) && !step$name %in% FORCE_PREP) next

  ran_any_prep <- TRUE
  message(sprintf("▶ PREPARING %s (support/%s)...", step$name, step$script))
  source(file.path("./codes/support", step$script), local = new.env(parent = globalenv()))
  gc()

  if (!all(file.exists(step$out))) {
    stop("Preparation step '", step$name, "' did not create: ",
         paste(step$out[!file.exists(step$out)], collapse = ", "))
  }
}
if (!ran_any_prep) {
  message("  [p02] All preprocessed auxiliary inputs found on shared/local storage — skipping auxiliary prep.")
}
