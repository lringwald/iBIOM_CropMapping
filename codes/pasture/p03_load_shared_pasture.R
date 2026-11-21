##### PASTURE p03: load shared inputs once before the country x year loop

library(data.table)
library(dplyr)

check_file_hydrated(country_grid_path, check_magic = TRUE)
check_file_hydrated(epic_grass_pq_path, check_magic = TRUE)
check_file_hydrated(epic_grass_ref_pq_path, check_magic = TRUE)
check_file_hydrated(faostat_accounts_pq_path, check_magic = TRUE)
check_file_hydrated(eurostat_priors_lsk_pq_path, check_magic = TRUE)
check_file_hydrated(eurostat_priors_milk_pq_path, check_magic = TRUE)
check_file_hydrated(eurostat_priors_mfa_pq_path, check_magic = TRUE)
check_file_hydrated(grid_1km_map_path, check_magic = TRUE)
check_file_hydrated(pasture_band_catalogue_csv, check_magic = FALSE)

country_lookup <- load_lookup_csv(
  country_lookup_csv,
  req_cols = c("nuts0_id", "country_label", "faostat_name", "globiom_region", "in_eu28_lum"),
  key_cols = "nuts0_id"
)

country_grid <- standardize_spatial_keys(readRDS(country_grid_path)) %>%
  as.data.frame()
country_grid$year     <- as.character(country_grid$year)
country_grid$nuts0_id <- as.character(country_grid$nuts0_id)
country_grid <- country_grid %>%
  dplyr::arrange(dplyr::desc(as.integer(year)), nuts0_id) %>%
  dplyr::filter(year %in% as.character(PASTURE_RUN_YEARS))

if (nrow(country_grid) == 0L) {
  stop("[p03] No rows in country_grid match PASTURE_RUN_YEARS = ",
       paste(PASTURE_RUN_YEARS, collapse = ", "))
}

## Explicit exclusion of Cyprus (CY): 0 rows in one_km_to_lower_resolution_mapping_NUTS_2016_imputed.rds
if ("CY" %in% country_grid$nuts0_id) {
  cy_years <- unique(country_grid$year[country_grid$nuts0_id == "CY"])
  for (cy_y in cy_years) {
    manifest_fallbacks[[length(manifest_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "p03_load_shared", nuts0_id = "CY", year = cy_y,
      kind = "excluded_country", requested = "CY in country_grid", used = "skipped",
      affected_share = 1.0,
      reason = "CY has 0 pixels in 1 km grid mapping and is excluded from FAOSTAT Europe bulk files"
    )
  }
  message("  [p03] Excluding CY (0 pixels in 1 km grid mapping; logged in manifest).")
  country_grid <- country_grid %>% dplyr::filter(nuts0_id != "CY")
}

if (!is.null(PASTURE_COUNTRIES) && length(PASTURE_COUNTRIES) > 0L) {
  unknown_regs <- setdiff(PASTURE_COUNTRIES, unique(country_grid$nuts0_id))
  if (length(unknown_regs) > 0L) {
    stop("[p03] Unknown PASTURE_COUNTRIES codes: ", paste(unknown_regs, collapse = ", "))
  }
  country_grid <- country_grid %>% dplyr::filter(nuts0_id %in% PASTURE_COUNTRIES)
}

if (nrow(country_grid) == 0L) {
  stop("[p03] Country grid is empty after filtering.")
}

## Load canonical Apache Parquet tables (with boundary normalization for any external/cached schemas)
EPIC_grass_params <- standardize_spatial_keys(arrow::read_parquet(epic_grass_pq_path))
EPIC_simu_ref     <- standardize_spatial_keys(arrow::read_parquet(epic_grass_ref_pq_path))
faostat_accounts  <- standardize_spatial_keys(arrow::read_parquet(faostat_accounts_pq_path))

eurostat_priors <- list(
  nuts2_livestock = standardize_spatial_keys(arrow::read_parquet(eurostat_priors_lsk_pq_path)),
  nuts2_milk      = standardize_spatial_keys(arrow::read_parquet(eurostat_priors_milk_pq_path)),
  nat_mfa         = standardize_spatial_keys(arrow::read_parquet(eurostat_priors_mfa_pq_path))
)
pasture_constants <- load_pasture_constants(pasture_constants_csv)
lum_grass_legend  <- load_lookup_csv(lum_grass_classes_csv, req_cols = c("lum_class", "grazing_mode", "allow_synth_nfert"), key_cols = "lum_class")
band_catalogue    <- load_lookup_csv(
  pasture_band_catalogue_csv,
  req_cols = c("band_index", "band_name", "variable_type", "value_semantics", "unit", "datatype", "nodata"),
  key_cols = "band_name"
)
gwp_pair <- resolve_gwp(GWP_VERSION, pasture_constants)

## Load 1 km master grid lookup and verify 1:1 grid_id uniqueness
grid_1km_all <- as.data.table(readRDS(grid_1km_map_path))
grid_1km_all <- grid_1km_all[, .(
  pnt_id   = as.integer(PNTIDupdt),
  simu_id  = as.integer(SimUID),
  nuts0_id = as.character(NUTS0),
  nuts2_id = as.character(NUTS2),
  x_laea_m = floor(as.numeric(x) / 1000) * 1000,
  y_laea_m = floor(as.numeric(y) / 1000) * 1000
)]
grid_1km_all[, grid_id := make_grid_id_1km(x_laea_m, y_laea_m)]
assert_contract(
  grid_1km_all, "p03/grid_1km_all",
  req_cols = c("pnt_id", "simu_id", "nuts0_id", "nuts2_id", "x_laea_m", "y_laea_m", "grid_id"),
  key_cols = "grid_id"
)

## Precompute EU mean EPIC grass values by lum_class for explicit fallback if a country lacks EPIC coverage
epic_eu_means <- EPIC_grass_params[, .(
  yldf_eu                  = mean(yldf_t_dm_ha, na.rm = TRUE),
  ocpd_eu                  = mean(ocpd_t_c_ha, na.rm = TRUE),
  docpd_eu                 = mean(docpd_t_c_ha_yr, na.rm = TRUE),
  nfert_eu                 = mean(nfert_kg_ha, na.rm = TRUE),
  fco_eu                   = mean(fco_kg_c_ha, na.rm = TRUE),
  rsdc_eu                  = mean(rsdc_kg_c_ha, na.rm = TRUE),
  nfert_org_est_kg_ha_eu   = mean(nfert_org_est_kg_ha, na.rm = TRUE),
  nfert_synth_est_kg_ha_eu = mean(nfert_synth_est_kg_ha, na.rm = TRUE)
), by = lum_class]

message(sprintf("  [p03] Loaded %d 1 km grid cells, %d EPIC grass rows, %d country x year jobs.",
                nrow(grid_1km_all), nrow(EPIC_grass_params), nrow(country_grid)))
