##### SUPPORT: prepare EPIC cropland yields (YLDG -> dry-matter-adjusted yield_t_ha)

source(epic_crop_mapping_r_path)

yldg_dir <- resolve_input_path("EPIC/YLDG", input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
yldg_files <- sort(list.files(yldg_dir, pattern = "[.]txt$", full.names = TRUE))
yldg_files <- grep("REF|ReadMe", yldg_files, invert = TRUE, value = TRUE)
if (length(yldg_files) == 0L) stop("[prep_epic_yields] No YLDG .txt files found in ", yldg_dir)

yldg_dt <- data.table::rbindlist(lapply(yldg_files, data.table::fread))
check_file_hydrated(epic_dm_content_path, check_magic = FALSE)
dm_conv <- data.table::as.data.table(utils::read.csv(epic_dm_content_path))

ep_map <- data.table::as.data.table(eurostat_GLOBIOM_mapping)[
  , .(epic_crop_code = as.character(EPIC_abr), crop_code = as.character(GLOBIOM_abr))
]
dm_map <- merge(dm_conv, ep_map, by.x = "CROP", by.y = "crop_code", all = FALSE)[
  , .(epic_crop_code, dm_factor_inv = 1 / as.numeric(value))
]

yldg_dt <- yldg_dt[, .(
  simu_id        = as.integer(SimUID),
  mgmt_class     = as.character(Scen),
  epic_crop_code = as.character(CROP),
  yldg           = as.numeric(YLDG)
)]
yldg_dt <- merge(yldg_dt, dm_map, by = "epic_crop_code", all.x = TRUE)
yldg_dt[, yield_t_ha := yldg * dm_factor_inv]
if (anyNA(yldg_dt$yield_t_ha)) {
  stop(sprintf("[prep_epic_yields] %d rows have NA yield_t_ha after DM conversion.", sum(is.na(yldg_dt$yield_t_ha))))
}

final_yields <- as.data.frame(yldg_dt[, .(simu_id, mgmt_class, epic_crop_code, yield_t_ha)])
assert_contract(
  final_yields, "prep_epic_yields",
  req_cols = c("simu_id", "mgmt_class", "epic_crop_code", "yield_t_ha"),
  key_cols = c("simu_id", "mgmt_class", "epic_crop_code"),
  non_neg_cols = "yield_t_ha"
)
save_rds_atomic(final_yields, epic_yields_path)
