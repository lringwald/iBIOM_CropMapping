##### CODE 11: production matching via uniform yield scaling & area/ordering checks

## 1. Build crop x management (LUM) area table from 100 m rainfed share + M5.ir irrigated share
lum_rf_map <- lum_crop_classes[!is.na(lum_class), .(lum_class = as.integer(lum_class), mgmt_class)]

crop_areas_lum <- dplyr::as_tibble(temp_lum) %>%
  dplyr::group_by(grid_id) %>%
  dplyr::mutate(total = sum(area_km2), share = area_km2 / total) %>%
  dplyr::ungroup() %>%
  dplyr::select(grid_id, lum_class, share) %>%
  dplyr::full_join(dplyr::as_tibble(area_alloc) %>% dplyr::filter(crop_code != "OthAgr"), by = "grid_id", relationship = "many-to-many") %>%
  dplyr::mutate(area_km2 = share * area_km2) %>%
  dplyr::left_join(dplyr::as_tibble(lum_rf_map), by = "lum_class") %>%
  dplyr::mutate(mgmt_class = dplyr::coalesce(mgmt_class, as.character(lum_class))) %>%
  dplyr::select(grid_id, mgmt_class, crop_code, area_km2)

crop_areas_lum <- crop_areas_lum %>%
  dplyr::left_join(result_irri %>% dplyr::select(grid_id, crop_code, irri_area_km2), by = c("grid_id", "crop_code")) %>%
  dplyr::group_by(grid_id, crop_code) %>%
  dplyr::mutate(
    irri_area_km2   = dplyr::coalesce(dplyr::first(irri_area_km2), 0),
    total_crop_area = sum(area_km2),
    irri_area_km2   = pmin(irri_area_km2, total_crop_area),
    irri_frac       = dplyr::if_else(total_crop_area > 0, irri_area_km2 / total_crop_area, 0),
    area_km2        = area_km2 * (1 - irri_frac)
  ) %>%
  dplyr::ungroup()

crop_areas_ir <- crop_areas_lum %>%
  dplyr::group_by(grid_id, crop_code) %>%
  dplyr::summarise(area_km2 = dplyr::first(irri_area_km2), .groups = "drop") %>%
  dplyr::filter(area_km2 > 0) %>%
  dplyr::mutate(mgmt_class = "M5.ir")

crop_areas_lum <- dplyr::bind_rows(
  crop_areas_lum %>% dplyr::select(grid_id, mgmt_class, crop_code, area_km2),
  crop_areas_ir
)

## 2. Join yields & additional per-ha variables and compute crop yield shifter
crop_areas_with_yld <- crop_areas_lum %>%
  dplyr::left_join(final_yields, by = c("grid_id", "mgmt_class", "crop_code"))

current_prod_by_crop <- crop_areas_with_yld %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(current_prod_t = sum(area_km2 * 100 * yield_t_ha, na.rm = TRUE), .groups = "drop")

target_prod_t <- targets_prod %>%
  dplyr::mutate(target_prod_t = target_prod_kt * 1000) %>%
  dplyr::select(crop_code, target_prod_t)

yield_adj_factors <- current_prod_by_crop %>%
  dplyr::left_join(target_prod_t, by = "crop_code") %>%
  dplyr::mutate(adj_factor = ifelse(current_prod_t > 0, target_prod_t / current_prod_t, 1)) %>%
  dplyr::select(crop_code, adj_factor)

message("  Yield adjustment factors:")
for (i in seq_len(nrow(yield_adj_factors))) {
  message(sprintf("    %s : %.4f", yield_adj_factors$crop_code[i], yield_adj_factors$adj_factor[i]))
}

## 3. Apply yield shifter to yield_t_ha & scale_vars (soc_t_c_ha stays unscaled)
final_alloc <- crop_areas_with_yld %>%
  dplyr::left_join(yield_adj_factors, by = "crop_code") %>%
  dplyr::mutate(
    dplyr::across(dplyr::any_of(c("yield_t_ha", scale_vars)), ~ ifelse(!is.na(adj_factor), .x * adj_factor, .x))
  ) %>%
  dplyr::select(-adj_factor)

final_alloc <- dplyr::bind_rows(
  final_alloc,
  dplyr::as_tibble(other_agri_res) %>%
    dplyr::transmute(
      grid_id    = grid_id,
      mgmt_class = "OthAgr",
      crop_code  = "OthAgr",
      area_km2   = oth_agr_km2,
      yield_t_ha = NA_real_
    )
) %>%
  dplyr::mutate(
    area_ha  = area_km2 * 100,
    nuts0_id = curr_nuts0,
    year     = curr_year
  ) %>%
  data.table::as.data.table()

## 4. Mandatory conservation & monotonicity assertions
area_balance <- check_area_balance(final_alloc, crop_area)
yield_violations <- test_yield_ordering(final_alloc[!is.na(area_km2) & !is.na(yield_t_ha)])

## 5. Country x crop diagnostics summary
final_areas <- final_alloc[!is.na(area_km2) & !is.na(yield_t_ha), .(final_area_km2 = sum(area_km2, na.rm = TRUE)), by = crop_code] %>%
  dplyr::as_tibble() %>%
  dplyr::left_join(targets_area, by = "crop_code") %>%
  dplyr::mutate(area_diff_km2 = final_area_km2 - target_area_km2)

final_prod <- final_alloc[, .(final_prod_kt = sum(area_km2 * 100 * yield_t_ha / 1000, na.rm = TRUE)), by = crop_code] %>%
  dplyr::as_tibble() %>%
  dplyr::left_join(targets_prod, by = "crop_code") %>%
  dplyr::mutate(prod_diff_kt = final_prod_kt - target_prod_kt)

failed_crops <- unique(yield_violations$crop_code)
crop_status <- dplyr::tibble(crop_code = unique(final_alloc$crop_code)) %>%
  dplyr::filter(crop_code != "OthAgr") %>%
  dplyr::mutate(yield_ordering_status = ifelse(crop_code %in% failed_crops, "failed", "passed"))

final_vars <- final_alloc[crop_code != "OthAgr" & !is.na(area_km2)] %>%
  dplyr::as_tibble() %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(
    dplyr::across(dplyr::any_of(extra_vars), ~ stats::weighted.mean(.x, area_km2, na.rm = TRUE), .names = "{.col}_mean"),
    .groups = "drop"
  )

crop_summary <- final_areas %>%
  dplyr::left_join(final_prod, by = "crop_code") %>%
  dplyr::left_join(final_vars, by = "crop_code") %>%
  dplyr::left_join(yield_adj_factors, by = "crop_code") %>%
  dplyr::left_join(crop_status, by = "crop_code") %>%
  dplyr::mutate(nuts0_id = curr_nuts0, year = curr_year)

final_targets <- ds_targets %>%
  dplyr::left_join(targets_prod, by = "crop_code") %>%
  dplyr::mutate(nuts0_id = curr_nuts0, country_label = country_label)
