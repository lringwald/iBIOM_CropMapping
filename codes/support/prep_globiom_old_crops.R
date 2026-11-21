##### SUPPORT: legacy GLOBIOM yields, fertilizer (n_fert_kg_ha) and irrigation water (WATER -> irri_water_mm)
##### from data_crops.gdx for crops without new EPIC data

if (!exists("GAMS_PATH") || !nzchar(GAMS_PATH)) {
  stop("[prep_globiom_old_crops] GAMS_PATH must be set (via env var GAMS_PATH or user_config.R) to read .gdx files.")
}

library(gdxrrw)
library(dplyr)
library(tidyr)
igdx(GAMS_PATH)

glob_dir  <- resolve_input_path("GLOBIOM", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
crop_file <- list.files(glob_dir, pattern = "[.]gdx$", full.names = TRUE)
if (length(crop_file) == 0L) stop("[prep_globiom_old_crops] No .gdx file found in ", glob_dir)
crop_dat <- gdxrrw::rgdx.param(file.path(crop_file[1L]), symName = "CROP_DATA") %>%
  mutate(across(where(is.factor), as.character))

crop_dat_proc <- crop_dat %>%
  filter(SPECIES == ALLITEM | ALLITEM == "BaseArea", nchar(ALLTECH) == 2) %>%
  mutate(ALLITEM = ifelse(ALLITEM == "BaseArea", "BaseArea", "Yield")) %>%
  pivot_wider(names_from = ALLITEM, values_from = CROP_DATA, values_fill = 0) %>%
  mutate(BaseArea = BaseArea * 1000)

crop_dat_vars <- crop_dat %>%
  filter(ALLITEM %in% c("FTN", "WATER")) %>%
  mutate(ALLTECH = ifelse(grepl("^IR_", ALLTECH), "IR", ALLTECH)) %>%
  filter(nchar(ALLTECH) == 2) %>%
  group_by(ANYREGION, AllColRow, AltiClass, SlpClass, SoilClass, AEZCLASS, SPECIES, ALLTECH, ALLITEM) %>%
  summarise(CROP_DATA = mean(CROP_DATA), .groups = "drop") %>%
  pivot_wider(names_from = ALLITEM, values_from = CROP_DATA)

crop_dat_proc <- crop_dat_proc %>%
  left_join(crop_dat_vars, by = c("ANYREGION", "AllColRow", "AltiClass", "SlpClass", "SoilClass", "AEZCLASS", "SPECIES", "ALLTECH")) %>%
  mutate(irri_water_mm = ifelse(ALLTECH == "IR", WATER * 100, 0)) %>%
  dplyr::select(-WATER)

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
  left_join(dup_chk, by = c("ANYREGION", "AllColRow", "AltiClass", "SlpClass", "SoilClass", "AEZCLASS", "SPECIES", "ALLTECH")) %>%
  mutate(BaseArea = BaseArea / duplication_factor)

area_wmean <- function(x, w) {
  ifelse(
    sum(w[!is.na(x)], na.rm = TRUE) > 0,
    weighted.mean(x, w = w, na.rm = TRUE),
    mean(x, na.rm = TRUE)
  )
}

final_cropdat <- crop_dat_proc %>%
  group_by(simu_id, ALLTECH, SPECIES) %>%
  summarise(
    yield_t_ha    = area_wmean(Yield, BaseArea),
    n_fert_kg_ha  = area_wmean(FTN, BaseArea),
    irri_water_mm = area_wmean(irri_water_mm, BaseArea),
    base_area_ha  = sum(BaseArea, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(c(n_fert_kg_ha, irri_water_mm), ~ ifelse(is.nan(.x), NA_real_, .x)))

tech_mapping <- tibble(
  ALLTECH    = c("HI", "HI", "LI", "LI", "LI", "IR"),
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
