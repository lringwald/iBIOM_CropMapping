##### SUPPORT: EPIC management-dependent cropland variables prepare
##### Same key as EPIC_yields.rds (simu_id x mgmt_class x epic_crop_code):
#####   n_fert_kg_ha       : N-fertilization (kg N/ha)
#####   irri_water_mm      : annual irrigation volume (mm), only M5.ir -> 0 for rainfed
#####   soc_t_c_ha         : initial topsoil organic C stock (t C/ha)
#####   soc_flux_t_c_ha_yr : 20-year mean annual change in topsoil SOC (t C/ha/yr)

library(data.table)

read_epic_dir <- function(sub) {
  d <- resolve_input_path(file.path("EPIC", sub), input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
  files <- sort(list.files(d, pattern = "[.]txt$", full.names = TRUE))
  files <- grep("REF|ReadMe", files, invert = TRUE, value = TRUE)
  if (length(files) == 0L) stop("[prep_epic_vars] No .txt files found in ", d)
  rbindlist(lapply(files, fread))
}

ocpd_dt <- read_epic_dir("OCPD")
irga_dt <- read_epic_dir("IRGA")

epic_vars <- ocpd_dt[, .(
  simu_id            = as.integer(SimUID),
  mgmt_class         = as.character(Scen),
  epic_crop_code     = as.character(CROP),
  n_fert_kg_ha       = as.numeric(sub("^N", "", N)),
  soc_t_c_ha         = as.numeric(OCPD.init),
  soc_flux_t_c_ha_yr = as.numeric(dOCPD)
)]

irga_sub <- irga_dt[, .(
  simu_id        = as.integer(SimUID),
  mgmt_class     = as.character(Scen),
  epic_crop_code = as.character(CROP),
  irri_water_mm  = as.numeric(IRGA)
)]

epic_vars <- merge(epic_vars, irga_sub, by = c("simu_id", "mgmt_class", "epic_crop_code"), all.x = TRUE)
epic_vars[is.na(irri_water_mm) & mgmt_class != "M5.ir", irri_water_mm := 0]

assert_contract(
  epic_vars, "prep_epic_vars",
  req_cols = c("simu_id", "mgmt_class", "epic_crop_code", "n_fert_kg_ha", "soc_t_c_ha", "soc_flux_t_c_ha_yr", "irri_water_mm"),
  key_cols = c("simu_id", "mgmt_class", "epic_crop_code"),
  non_neg_cols = c("n_fert_kg_ha", "irri_water_mm")
)
save_rds_atomic(as.data.frame(epic_vars), epic_vars_path)
