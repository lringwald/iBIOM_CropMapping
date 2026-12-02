##### SUPPORT: standalone processor for raw EPIC-IIASA Grassland parameters
##### Run standalone: Rscript codes/support/prep_epic_grass.R

library(data.table)

if (!exists("INPUT_DIR")) {
  if (!file.exists("user_config.R")) stop("user_config.R not found; run from repo root.")
  source("user_config.R")
  source("codes/support/fun_contracts.R")
  source("codes/01_settings.R")
  source("codes/support/fun_pasture_contracts.R")
}

read_epic_grass_dir <- function(sub_dir, var_tag) {
  dir_path <- file.path(epic_grass_raw_dir, sub_dir)
  files <- sort(list.files(dir_path, pattern = paste0("_", var_tag, "[.]txt$"), full.names = TRUE))
  files <- grep("REF|ReadMe", files, invert = TRUE, value = TRUE)
  if (length(files) != 12L) {
    stop(sprintf("[prep_epic_grass] Expected 12 LUM files for '%s' in %s, found %d.",
                 var_tag, dir_path, length(files)))
  }
  lapply(files, check_file_hydrated, check_magic = FALSE)
  dt <- rbindlist(lapply(files, fread))
  assert_contract(dt, paste0("prep_epic_grass/", var_tag),
                  req_cols = c("SimUID", "Scen", "Area.ha"),
                  key_cols = c("SimUID", "Scen"))
  dt
}

yl_dt <- read_epic_grass_dir("YLDF", "YLDF")[, .(
  simu_id      = as.integer(SimUID),
  Scen         = as.character(Scen),
  epic_area_ha = as.numeric(Area.ha),
  yldf_t_dm_ha = as.numeric(YLDF)
)]
oc_dt <- read_epic_grass_dir("Externalities", "dOCPD")[, .(
  simu_id         = as.integer(SimUID),
  Scen            = as.character(Scen),
  ocpd_t_c_ha     = as.numeric(OCPD.init),
  docpd_t_c_ha_yr = as.numeric(dOCPD)
)]
nf_dt <- read_epic_grass_dir("Externalities", "NFERT")[, .(simu_id = as.integer(SimUID), Scen = as.character(Scen), nfert_kg_ha = as.numeric(NFERT))]
fc_dt <- read_epic_grass_dir("Externalities", "FCO")[, .(simu_id = as.integer(SimUID), Scen = as.character(Scen), fco_kg_c_ha = as.numeric(FCO))]
rs_dt <- read_epic_grass_dir("Externalities", "RSDC")[, .(simu_id = as.integer(SimUID), Scen = as.character(Scen), rsdc_kg_c_ha = as.numeric(RSDC))]

epic_grass <- Reduce(function(a, b) merge(a, b, by = c("simu_id", "Scen"), all = FALSE),
                     list(yl_dt, oc_dt, nf_dt, fc_dt, rs_dt))

if (nrow(epic_grass) != nrow(yl_dt)) {
  stop(sprintf("[prep_epic_grass] Inner merge dropped rows: YLDF=%d vs merged=%d",
               nrow(yl_dt), nrow(epic_grass)))
}

epic_grass[, lum_class := as.integer(sub("^LUM", "", Scen))]
n_nonfin_ocpd <- sum(!is.finite(epic_grass$ocpd_t_c_ha))
if (n_nonfin_ocpd > 0L) {
  message(sprintf("  [prep_epic_grass] Converting %d non-finite (Inf/NaN) ocpd_t_c_ha entries to NA_real_.", n_nonfin_ocpd))
  epic_grass[!is.finite(ocpd_t_c_ha), ocpd_t_c_ha := NA_real_]
}
n_na_docpd <- sum(!is.finite(epic_grass$docpd_t_c_ha_yr))
if (n_na_docpd > 0L) {
  message(sprintf("  [prep_epic_grass] Converting %d missing/non-finite docpd_t_c_ha_yr entries to 0.", n_na_docpd))
  epic_grass[!is.finite(docpd_t_c_ha_yr), docpd_t_c_ha_yr := 0]
}

consts  <- load_pasture_constants(pasture_constants_csv)
lum_cls <- load_lookup_csv(lum_grass_classes_csv, req_cols = c("lum_class", "grazing_mode", "allow_synth_nfert"), key_cols = "lum_class")

epic_grass <- merge(
  epic_grass,
  lum_cls[, .(lum_class = as.integer(lum_class), grazing_mode, allow_synth_nfert)],
  by = "lum_class", all.x = TRUE
)
if (any(is.na(epic_grass$grazing_mode))) {
  stop("[prep_epic_grass] Unmapped lum_class in EPIC Grassland files.")
}

cn_ratio <- consts[["manure_CN_ratio_default"]]
epic_grass[, `:=`(
  nfert_org_est_kg_ha   = pmin(nfert_kg_ha, fco_kg_c_ha / cn_ratio),
  nfert_synth_est_kg_ha = ifelse(allow_synth_nfert, pmax(0, nfert_kg_ha - pmin(nfert_kg_ha, fco_kg_c_ha / cn_ratio)), 0)
)]
epic_grass[, `:=`(Scen = NULL, allow_synth_nfert = NULL)]
setorder(epic_grass, simu_id, lum_class)

assert_contract(
  epic_grass, "prep_epic_grass/out",
  req_cols = c("simu_id", "lum_class", "epic_area_ha", "yldf_t_dm_ha", "ocpd_t_c_ha", "docpd_t_c_ha_yr",
               "nfert_kg_ha", "fco_kg_c_ha", "rsdc_kg_c_ha", "nfert_org_est_kg_ha", "nfert_synth_est_kg_ha", "grazing_mode"),
  key_cols = c("simu_id", "lum_class"),
  non_neg_cols = c("epic_area_ha", "yldf_t_dm_ha", "ocpd_t_c_ha", "nfert_kg_ha", "fco_kg_c_ha", "rsdc_kg_c_ha",
                   "nfert_org_est_kg_ha", "nfert_synth_est_kg_ha")
)

save_parquet_atomic(epic_grass, epic_grass_pq_path)
write_output_sidecar(
  data_path    = epic_grass_pq_path,
  product_name = "epic_grass_params",
  run_id       = "raw_ingest",
  domain       = "pasture",
  spatial_meta = list(crs_epsg = "EPSG:3035", unit_id = "simu_id x lum_class", nodata = NULL),
  legend_file  = lum_grass_classes_csv,
  validation_summary = list(n_rows = nrow(epic_grass), n_simuid = uniqueN(epic_grass$simu_id))
)

## Process REF files & Auxiliary/GRS_LUM_AreaHa_BySimUID.txt
aux_file <- file.path(epic_grass_raw_dir, "Auxiliary/GRS_LUM_AreaHa_BySimUID.txt")
ref_files <- list(
  YLDF  = file.path(epic_grass_raw_dir, "YLDF/LAMASUS_EPIC_Grassland_REF_mean_YLDF.txt"),
  dOCPD = file.path(epic_grass_raw_dir, "Externalities/LAMASUS_EPIC_Grassland_REF_mean_dOCPD.txt"),
  NFERT = file.path(epic_grass_raw_dir, "Externalities/LAMASUS_EPIC_Grassland_REF_mean_NFERT.txt"),
  FCO   = file.path(epic_grass_raw_dir, "Externalities/LAMASUS_EPIC_Grassland_REF_mean_FCO.txt"),
  RSDC  = file.path(epic_grass_raw_dir, "Externalities/LAMASUS_EPIC_Grassland_REF_mean_RSDC.txt")
)
lapply(c(list(aux_file), ref_files), check_file_hydrated, check_magic = FALSE)

aux_dt <- fread(aux_file)
x_cols <- paste0("X", 15:26)
x_mgt_cols <- paste0("X", 15:25)
assert_contract(aux_dt, "prep_epic_grass/aux_GRS_LUM_AreaHa",
                req_cols = c("SimUID", x_cols, "GRS.Area"),
                key_cols = "SimUID",
                non_neg_cols = c(x_cols, "GRS.Area"))

aux_sum_err <- max(abs(rowSums(aux_dt[, ..x_cols]) - aux_dt$GRS.Area))
if (aux_sum_err > 1e-2) {
  stop(sprintf("[prep_epic_grass] GRS_LUM_AreaHa_BySimUID row sum mismatch: max diff = %.4f ha", aux_sum_err))
}
aux_dt[, `:=`(
  simu_id               = as.integer(SimUID),
  epic_managed_grass_ha = rowSums(.SD),
  epic_unmanaged_26_ha  = as.numeric(X26),
  epic_total_grass_ha   = as.numeric(GRS.Area)
), .SDcols = x_mgt_cols]

r_yl <- fread(ref_files$YLDF)[, .(simu_id = as.integer(SimUID), ref_area_ha = as.numeric(Area.ha), yldf_ref_t_dm_ha = as.numeric(YLDF))]
r_oc <- fread(ref_files$dOCPD)[, .(simu_id = as.integer(SimUID), ocpd_ref_t_c_ha = as.numeric(OCPD.init), docpd_ref_t_c_ha_yr = as.numeric(dOCPD))]
r_nf <- fread(ref_files$NFERT)[, .(simu_id = as.integer(SimUID), nfert_ref_kg_ha = as.numeric(NFERT))]
r_fc <- fread(ref_files$FCO)[, .(simu_id = as.integer(SimUID), fco_ref_kg_c_ha = as.numeric(FCO))]
r_rs <- fread(ref_files$RSDC)[, .(simu_id = as.integer(SimUID), rsdc_ref_kg_c_ha = as.numeric(RSDC))]
for (dt_ref in list(r_yl, r_oc, r_nf, r_fc, r_rs)) {
  assert_contract(dt_ref, "prep_epic_grass/REF", req_cols = "simu_id", key_cols = "simu_id")
}

epic_simu_ref <- Reduce(
  function(a, b) merge(a, b, by = "simu_id", all = FALSE),
  list(aux_dt[, c("simu_id", "epic_managed_grass_ha", "epic_unmanaged_26_ha", "epic_total_grass_ha", x_cols), with = FALSE],
       r_yl, r_oc, r_nf, r_fc, r_rs)
)
n_nonfin_ocpd_ref <- sum(!is.finite(epic_simu_ref$ocpd_ref_t_c_ha))
n_na_docpd_ref <- sum(!is.finite(epic_simu_ref$docpd_ref_t_c_ha_yr))
if (n_nonfin_ocpd_ref > 0L) {
  message(sprintf("[prep_epic_grass] %d SimU rows have non-finite ocpd_ref_t_c_ha (preserved as NA_real_).", n_nonfin_ocpd_ref))
}
if (n_na_docpd_ref > 0L) {
  message(sprintf("[prep_epic_grass] Replacing %d non-finite docpd_ref_t_c_ha_yr values with 0.", n_na_docpd_ref))
}
epic_simu_ref[!is.finite(ocpd_ref_t_c_ha), ocpd_ref_t_c_ha := NA_real_]
epic_simu_ref[!is.finite(docpd_ref_t_c_ha_yr), docpd_ref_t_c_ha_yr := 0]
epic_simu_ref[, forage_dm_ref_t := epic_total_grass_ha * yldf_ref_t_dm_ha]
setorder(epic_simu_ref, simu_id)

assert_contract(
  epic_simu_ref, "prep_epic_grass/simu_ref_out",
  req_cols = c("simu_id", "epic_managed_grass_ha", "epic_unmanaged_26_ha", "epic_total_grass_ha",
               "yldf_ref_t_dm_ha", "forage_dm_ref_t", "ocpd_ref_t_c_ha", "docpd_ref_t_c_ha_yr",
               "nfert_ref_kg_ha", "fco_ref_kg_c_ha", "rsdc_ref_kg_c_ha"),
  key_cols = "simu_id",
  non_neg_cols = c("epic_managed_grass_ha", "epic_unmanaged_26_ha", "epic_total_grass_ha", "yldf_ref_t_dm_ha", "forage_dm_ref_t")
)

save_parquet_atomic(epic_simu_ref, epic_grass_ref_pq_path)
write_output_sidecar(
  data_path    = epic_grass_ref_pq_path,
  product_name = "epic_grass_simu_ref",
  run_id       = "raw_ingest",
  domain       = "pasture",
  spatial_meta = list(crs_epsg = "EPSG:3035", unit_id = "simu_id", nodata = NULL),
  legend_file  = lum_grass_classes_csv,
  validation_summary = list(n_simuid = nrow(epic_simu_ref), max_grs_area_sum_diff_ha = aux_sum_err)
)

message(sprintf("  [prep_epic_grass] Saved %d simu_id x lum_class rows (%s) and %d simu_id REF benchmark rows (%s)",
                nrow(epic_grass), epic_grass_pq_path, nrow(epic_simu_ref), epic_grass_ref_pq_path))
