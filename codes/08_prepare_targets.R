##### CODE 08: prepare national area, production and irrigation targets (FAO / GLOBIOM, AQUASTAT)

fao_to_globiom <- crop_mapping %>%
  dplyr::distinct(FAO, GLOBIOM) %>%
  dplyr::filter(!is.na(FAO) & nzchar(FAO) & !is.na(GLOBIOM) & nzchar(GLOBIOM)) %>%
  { stats::setNames(.$GLOBIOM, .$FAO) }

## Normalize FAOSTAT / AQUASTAT country name aliases to country_lookup$faostat_name
fao_country_alias <- c(
  "United Kingdom of Great Britain and Northern Ireland" = "Great-Britain",
  "Netherlands (Kingdom of the)"                         = "Netherlands"
)

if (isTRUE(GLOBIOM_targets)) {
  check_file_hydrated(globiom_target_path, check_magic = TRUE)
  glob_dt <- standardize_crop_columns(standardize_spatial_keys(readRDS(globiom_target_path)))
  if ("BaseArea" %in% names(glob_dt) && !"base_area_ha" %in% names(glob_dt)) {
    data.table::setnames(glob_dt, "BaseArea", "base_area_ha")
  }
  if ("production" %in% names(glob_dt) && !"production_t" %in% names(glob_dt)) {
    data.table::setnames(glob_dt, "production", "production_t")
  }
  if ("SPECIES" %in% names(glob_dt) && !"crop_code" %in% names(glob_dt)) {
    data.table::setnames(glob_dt, "SPECIES", "crop_code")
  }

  glob_sub <- glob_dt[substr(nuts_id, 1L, nchar(curr_nuts0)) == curr_nuts0, .(
    base_area_ha = sum(as.numeric(base_area_ha), na.rm = TRUE),
    production_t = sum(as.numeric(production_t), na.rm = TRUE)
  ), by = crop_code]

  targets_area <- dplyr::tibble(crop_code = as.character(glob_sub$crop_code), target_area_km2 = glob_sub$base_area_ha / 100)
  targets_prod <- dplyr::tibble(crop_code = as.character(glob_sub$crop_code), target_prod_kt = glob_sub$production_t / 1000)
} else {
  check_file_hydrated(faostat_crop_targets_path, check_magic = TRUE)
  fao_targets <- readRDS(faostat_crop_targets_path)
  matches <- fao_targets$Area %in% names(fao_country_alias)
  fao_targets$Area[matches] <- fao_country_alias[fao_targets$Area[matches]]

  targets_area <- fao_targets %>%
    dplyr::filter(Area == faostat_country, Element == "Area harvested") %>%
    dplyr::mutate(
      crop_code       = as.character(fao_to_globiom[Item]),
      target_area_km2 = as.numeric(Mean_Value) / 100
    ) %>%
    dplyr::filter(!is.na(crop_code), !is.na(target_area_km2)) %>%
    dplyr::select(crop_code, target_area_km2)

  targets_prod <- fao_targets %>%
    dplyr::filter(Area == faostat_country, Element == "Production") %>%
    dplyr::mutate(
      crop_code      = as.character(fao_to_globiom[Item]),
      target_prod_kt = as.numeric(Mean_Value) / 1000
    ) %>%
    dplyr::filter(!is.na(crop_code), !is.na(target_prod_kt)) %>%
    dplyr::select(crop_code, target_prod_kt)
}

## Zero out targets for crops with zero/missing yield across the whole country
which_zero <- final_yields %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(sum_yld = sum(yield_t_ha, na.rm = TRUE), .groups = "drop") %>%
  stats::na.omit()
zero_crops_yld <- setdiff(targets_area$crop_code, which_zero$crop_code)

targets_area$target_area_km2[targets_area$crop_code %in% zero_crops_yld] <- 0
targets_prod$target_prod_kt[targets_prod$crop_code %in% zero_crops_yld]   <- 0

## Replace near-empty spatial priors for crops with positive targets
col_sums <- as.numeric(col_sums_temp[1L, ])
names(col_sums) <- colnames(col_sums_temp)

to_correct <- targets_area %>%
  dplyr::filter(target_area_km2 > 0) %>%
  dplyr::filter(dplyr::coalesce(col_sums[crop_code], 0) < target_area_km2 / 100) %>%
  dplyr::pull(crop_code)

for (jjj in to_correct) {
  mean_y <- final_yields %>%
    dplyr::filter(crop_code == jjj) %>%
    dplyr::group_by(grid_id) %>%
    dplyr::summarise(yield_t_ha = mean(yield_t_ha, na.rm = TRUE), .groups = "drop")
  update_prior <- crop_area %>%
    dplyr::select(grid_id, area_km2) %>%
    dplyr::left_join(mean_y, by = "grid_id") %>%
    dplyr::mutate(new_pri = area_km2 * yield_t_ha) %>%
    dplyr::select(grid_id, new_pri)
  colnames(update_prior)[2L] <- jjj
  save_priors <- save_priors %>%
    dplyr::select(-dplyr::any_of(jjj)) %>%
    dplyr::left_join(update_prior, by = "grid_id") %>%
    data.table::as.data.table()
}

if (length(to_correct) > 0L) {
  crop_cols_p <- setdiff(names(save_priors), "grid_id")
  save_priors[, total := rowSums(.SD, na.rm = TRUE), .SDcols = crop_cols_p]
  save_priors[total <= 0, OthAgr := 1]
  save_priors[total <= 0, total := 1]
  save_priors[, (crop_cols_p) := lapply(.SD, function(x) x / total), .SDcols = crop_cols_p]
  save_priors[, total := NULL]
}

## AQUASTAT irrigation targets via checked-in aquastat_crop_crosswalk.csv (direct + aggregate tiers)
check_file_hydrated(aquastat_irri_path, check_magic = FALSE)
aqua_targets <- utils::read.csv(aquastat_irri_path, stringsAsFactors = FALSE)
matches_aq <- aqua_targets$Area %in% names(fao_country_alias)
aqua_targets$Area[matches_aq] <- fao_country_alias[aqua_targets$Area[matches_aq]]

aqua_direct <- aquastat_crosswalk[mapping_tier == "direct", .(Item = aquastat_item, crop_code)]
aqua_agg    <- aquastat_crosswalk[mapping_tier == "aggregate", .(Item = aquastat_item, crop_code)]

reported_items <- aqua_targets %>%
  dplyr::filter(Area == faostat_country, Value != 0) %>%
  dplyr::mutate(Item = sub("Harvested irrigated temporary crop area: ", "", Variable)) %>%
  dplyr::pull(Item)

covered_crops <- aqua_direct %>%
  dplyr::filter(Item %in% reported_items) %>%
  dplyr::pull(crop_code)

aqua_map_use <- dplyr::bind_rows(
  dplyr::as_tibble(aqua_direct),
  dplyr::as_tibble(aqua_agg) %>% dplyr::filter(!crop_code %in% covered_crops)
) %>%
  dplyr::distinct(Item, crop_code)

targets_irri <- aqua_targets %>%
  dplyr::filter(Area == faostat_country) %>%
  dplyr::mutate(
    Item  = sub("Harvested irrigated temporary crop area: ", "", Variable),
    value = as.numeric(Value) * 10
  ) %>%
  dplyr::left_join(aqua_map_use, by = "Item") %>%
  dplyr::left_join(targets_area %>% dplyr::select(crop_code, target_area_km2), by = "crop_code") %>%
  dplyr::filter(!is.na(crop_code), !is.na(value), !is.na(target_area_km2), target_area_km2 > 0) %>%
  dplyr::group_by(Item, Year) %>%
  dplyr::mutate(
    share = dplyr::case_when(
      sum(target_area_km2, na.rm = TRUE) > 0 ~ target_area_km2 / sum(target_area_km2, na.rm = TRUE),
      TRUE ~ 1 / dplyr::n()
    ),
    value = value * share
  ) %>%
  dplyr::ungroup() %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(target_irri_km2 = mean(value, na.rm = TRUE), .groups = "drop") %>%
  dplyr::left_join(targets_area %>% dplyr::select(crop_code, target_area_km2), by = "crop_code") %>%
  dplyr::mutate(target_irri_km2 = pmin(target_irri_km2, 0.8 * target_area_km2)) %>%
  dplyr::select(crop_code, target_irri_km2)
