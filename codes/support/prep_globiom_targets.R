##### SUPPORT: GLOBIOM area and production targets per NUTS from data_crops.gdx
##### Only executed if GLOBIOM_targets = TRUE

if (!exists("GAMS_PATH") || !nzchar(GAMS_PATH)) {
  stop("[prep_globiom_targets] GAMS_PATH must be set (via env var GAMS_PATH or user_config.R) to read .gdx files.")
}

library(gdxrrw)
library(dplyr)
library(tidyr)
igdx(GAMS_PATH)

glob_dir  <- resolve_input_path("GLOBIOM", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
crop_file <- list.files(glob_dir, pattern = "[.]gdx$", full.names = TRUE)
if (length(crop_file) == 0L) stop("[prep_globiom_targets] No .gdx file found in ", glob_dir)
crop_dat <- gdxrrw::rgdx.param(file.path(crop_file[1L]), symName = "CROP_DATA")

crop_dat_proc <- crop_dat %>%
  mutate(across(where(is.factor), as.character)) %>%
  filter(SPECIES == ALLITEM | ALLITEM == "BaseArea", nchar(ALLTECH) == 2) %>%
  mutate(ALLITEM = ifelse(ALLITEM == "BaseArea", "BaseArea", "Yield")) %>%
  pivot_wider(names_from = ALLITEM, values_from = CROP_DATA, values_fill = 0) %>%
  mutate(BaseArea = BaseArea * 1000)

full_map <- readRDS(simu_map_path) %>%
  rename("AllColRow" = "ALLCOLROW", "ANYREGION" = "ALLCOUNTRY", "AEZCLASS" = "AezClass") %>%
  dplyr::select(-any_of("ColRow30")) %>%
  standardize_spatial_keys() %>%
  as.data.frame()

crop_dat_proc <- crop_dat_proc %>% left_join(full_map)

dup_chk <- crop_dat_proc %>%
  group_by(ANYREGION, AllColRow, AltiClass, SlpClass, SoilClass, AEZCLASS, SPECIES, ALLTECH) %>%
  summarise(duplication_factor = n(), .groups = "drop")

crop_dat_proc <- crop_dat_proc %>%
  left_join(dup_chk) %>%
  mutate(
    BaseArea   = BaseArea / duplication_factor,
    production = Yield * BaseArea
  )
final_cropdat <- crop_dat_proc %>%
  group_by(simu_id, SPECIES) %>%
  summarise(base_area_ha = sum(BaseArea), production_t = sum(production), .groups = "drop")

reg_map <- readRDS(file.path(mapping_dir, "SimU_NUTS_weighted.rds")) %>%
  standardize_spatial_keys() %>%
  as.data.frame() %>%
  mutate(nuts_id = ifelse(substr(nuts_id, 1, 2) == "BG", "BG", nuts_id))

crop_targets_glob <- final_cropdat %>%
  mutate(simu_id = as.numeric(simu_id)) %>%
  left_join(reg_map %>% mutate(simu_id = as.numeric(simu_id)), by = "simu_id") %>%
  na.omit() %>%
  mutate(
    base_area_ha = base_area_ha * area.share,
    production_t = production_t * area.share
  ) %>%
  group_by(nuts_id, crop_code = SPECIES) %>%
  summarise(base_area_ha = sum(base_area_ha), production_t = sum(production_t), .groups = "drop")

save_rds_atomic(crop_targets_glob, globiom_target_path)
