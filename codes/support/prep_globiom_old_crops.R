##### SUPPORT: legacy GLOBIOM yields, fertilizer (n_fert_kg_ha) and irrigation water (WATER -> irri_water_mm)
##### from data_crops.gdx for crops without new EPIC data

source("./codes/support/fun_read_gms.R")
library(dplyr)
library(tidyr)

gdx_res <- load_globiom_crop_gdx(INPUT_DIR, SHARED_INPUT_DIR, simu_map_path)
crop_dat <- gdx_res$raw_crop_dat
crop_dat_proc <- gdx_res$crop_dat_proc

crop_dat_vars <- crop_dat %>%
  filter(ALLITEM %in% c("FTN", "WATER")) %>%
  mutate(ALLTECH = ifelse(grepl("^IR_", ALLTECH), "IR", ALLTECH)) %>%
  filter(nchar(ALLTECH) == 2L) %>%
  group_by(ANYREGION, AllColRow, AltiClass, SlpClass, SoilClass, AEZCLASS, SPECIES, ALLTECH, ALLITEM) %>%
  summarise(CROP_DATA = mean(CROP_DATA), .groups = "drop") %>%
  pivot_wider(names_from = ALLITEM, values_from = CROP_DATA)

crop_dat_proc <- crop_dat_proc %>%
  left_join(crop_dat_vars, by = c("ANYREGION", "AllColRow", "AltiClass", "SlpClass", "SoilClass", "AEZCLASS", "SPECIES", "ALLTECH")) %>%
  mutate(irri_water_mm = ifelse(ALLTECH == "IR", WATER * 100, 0)) %>%
  dplyr::select(-WATER)

area_wmean <- function(x, w) {
  ifelse(
    sum(w[!is.na(x)], na.rm = TRUE) > 0,
    weighted.mean(x, w = w, na.rm = TRUE),
    mean(x, na.rm = TRUE)
  )
}

n_unmatched <- sum(is.na(crop_dat_proc$simu_id))
if (n_unmatched > 0L) {
  message(sprintf("[prep_globiom_old_crops] Dropping %d rows with missing simu_id prior to SimU aggregation.", n_unmatched))
}

final_cropdat <- crop_dat_proc %>%
  filter(!is.na(simu_id)) %>%
  group_by(simu_id, ALLTECH, SPECIES) %>%
  summarise(
    yield_t_ha    = area_wmean(Yield, BaseArea),
    n_fert_kg_ha  = area_wmean(FTN, BaseArea),
    irri_water_mm = area_wmean(irri_water_mm, BaseArea),
    base_area_ha  = sum(BaseArea, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(c(yield_t_ha, n_fert_kg_ha, irri_water_mm), ~ ifelse(is.nan(.x), NA_real_, .x)))

tech_mapping <- tibble(
  ALLTECH    = c("HI", "HI", "HI", "LI", "LI", "IR"),
  mgmt_class = c("M5.rf", "M4.rf", "M3.rf", "M2.rf", "M1.rf", "M5.ir")
)

final_cropdat <- final_cropdat %>%
  inner_join(tech_mapping, by = "ALLTECH", relationship = "many-to-many") %>%
  dplyr::select(-ALLTECH) %>%
  rename(crop_code = SPECIES)

save_rds_atomic(
  final_cropdat %>% dplyr::select(simu_id, crop_code, yield_t_ha, base_area_ha, mgmt_class),
  globiom_yields_path
)
save_rds_atomic(
  final_cropdat %>% dplyr::select(simu_id, mgmt_class, crop_code, n_fert_kg_ha, irri_water_mm),
  globiom_vars_path
)
