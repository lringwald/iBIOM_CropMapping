##### SUPPORT: GLOBIOM area and production targets per NUTS from data_crops.gdx
##### Only executed if GLOBIOM_targets = TRUE

source("./codes/support/fun_read_gms.R")
library(dplyr)
library(tidyr)

gdx_res <- load_globiom_crop_gdx(INPUT_DIR, SHARED_INPUT_DIR, simu_map_path)
crop_dat_proc <- gdx_res$crop_dat_proc %>%
  mutate(production = Yield * BaseArea)

n_unmatched_simu <- sum(is.na(crop_dat_proc$simu_id))
if (n_unmatched_simu > 0L) {
  message(sprintf("[prep_globiom_targets] Dropping %d rows with missing simu_id before NUTS target aggregation.", n_unmatched_simu))
}

final_cropdat <- crop_dat_proc %>%
  filter(!is.na(simu_id)) %>%
  group_by(simu_id, SPECIES) %>%
  summarise(base_area_ha = sum(BaseArea), production_t = sum(production), .groups = "drop")

reg_map <- readRDS(file.path(mapping_dir, "SimU_NUTS_weighted.rds")) %>%
  standardize_spatial_keys() %>%
  as.data.frame() %>%
  mutate(nuts_id = ifelse(substr(nuts_id, 1, 2) == "BG", "BG", nuts_id))

joined_targets <- final_cropdat %>%
  mutate(simu_id = as.numeric(simu_id)) %>%
  left_join(reg_map %>% mutate(simu_id = as.numeric(simu_id)), by = "simu_id")

n_unmapped_reg <- sum(is.na(joined_targets$nuts_id) | is.na(joined_targets$area.share))
if (n_unmapped_reg > 0L) {
  message(sprintf("[prep_globiom_targets] Dropping %d SimU x crop rows without SimU_NUTS_weighted match.", n_unmapped_reg))
}

crop_targets_glob <- joined_targets %>%
  filter(!is.na(nuts_id), !is.na(area.share), !is.na(base_area_ha), !is.na(production_t)) %>%
  mutate(
    base_area_ha = base_area_ha * area.share,
    production_t = production_t * area.share
  ) %>%
  group_by(nuts_id, crop_code = SPECIES) %>%
  summarise(base_area_ha = sum(base_area_ha), production_t = sum(production_t), .groups = "drop")

if (nrow(crop_targets_glob) == 0L) {
  stop("[prep_globiom_targets] Zero GLOBIOM target rows after SimU -> NUTS aggregation.")
}
save_rds_atomic(crop_targets_glob, globiom_target_path)
