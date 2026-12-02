##### PASTURE p07: join EPIC Grassland yield and soil/fertilizer parameters by simu_id x lum_class

n_before <- nrow(temp_pasture)
temp_pasture <- merge(
  temp_pasture,
  EPIC_grass_params,
  by = c("simu_id", "lum_class"),
  all.x = TRUE
)
if (nrow(temp_pasture) != n_before) {
  stop(sprintf("[p07] Cardinality violation joining EPIC_grass_params (%d -> %d rows).",
               n_before, nrow(temp_pasture)))
}

req_epic_cols <- c(
  "yldf_t_dm_ha", "ocpd_t_c_ha", "docpd_t_c_ha_yr", "nfert_kg_ha",
  "fco_kg_c_ha", "rsdc_kg_c_ha", "nfert_org_est_kg_ha", "nfert_synth_est_kg_ha"
)
temp_pasture[, epic_imputed := Reduce(`|`, lapply(.SD, is.na)), .SDcols = req_epic_cols]
n_imp       <- sum(temp_pasture$epic_imputed)
imp_area_ha <- sum(temp_pasture$area_ha[temp_pasture$epic_imputed])
imp_share   <- imp_area_ha / sum(temp_pasture$area_ha)

if (n_imp > 0L) {
  ctry_means <- temp_pasture[, .(
    yldf_c                  = wm_safe(yldf_t_dm_ha, area_ha),
    ocpd_c                  = wm_safe(ocpd_t_c_ha, area_ha),
    docpd_c                 = wm_safe(docpd_t_c_ha_yr, area_ha),
    nfert_c                 = wm_safe(nfert_kg_ha, area_ha),
    fco_c                   = wm_safe(fco_kg_c_ha, area_ha),
    rsdc_c                  = wm_safe(rsdc_kg_c_ha, area_ha),
    nfert_org_est_kg_ha_c   = wm_safe(nfert_org_est_kg_ha, area_ha),
    nfert_synth_est_kg_ha_c = wm_safe(nfert_synth_est_kg_ha, area_ha),
    grazing_mode_c          = { gm <- grazing_mode[!is.na(grazing_mode)]; if (length(gm) > 0L) gm[1L] else NA_character_ }
  ), by = lum_class]

  temp_pasture <- merge(temp_pasture, ctry_means, by = "lum_class", all.x = TRUE)
  temp_pasture <- merge(temp_pasture, epic_eu_means, by = "lum_class", all.x = TRUE)
  temp_pasture <- merge(temp_pasture, lum_grass_legend[, .(lum_class = as.integer(lum_class), grazing_mode_leg = grazing_mode)], by = "lum_class", all.x = TRUE)

  temp_pasture[epic_imputed == TRUE, `:=`(
    yldf_t_dm_ha          = data.table::fcoalesce(yldf_t_dm_ha, yldf_c, yldf_eu),
    ocpd_t_c_ha           = data.table::fcoalesce(ocpd_t_c_ha, ocpd_c, ocpd_eu),
    docpd_t_c_ha_yr       = data.table::fcoalesce(docpd_t_c_ha_yr, docpd_c, docpd_eu),
    nfert_kg_ha           = data.table::fcoalesce(nfert_kg_ha, nfert_c, nfert_eu),
    fco_kg_c_ha           = data.table::fcoalesce(fco_kg_c_ha, fco_c, fco_eu),
    rsdc_kg_c_ha          = data.table::fcoalesce(rsdc_kg_c_ha, rsdc_c, rsdc_eu),
    nfert_org_est_kg_ha   = data.table::fcoalesce(nfert_org_est_kg_ha, nfert_org_est_kg_ha_c, nfert_org_est_kg_ha_eu),
    nfert_synth_est_kg_ha = data.table::fcoalesce(nfert_synth_est_kg_ha, nfert_synth_est_kg_ha_c, nfert_synth_est_kg_ha_eu),
    grazing_mode          = data.table::fcoalesce(grazing_mode, grazing_mode_c, grazing_mode_leg)
  )]

  drop_tmp <- grep("_(c|eu|leg)$", names(temp_pasture), value = TRUE)
  temp_pasture[, (drop_tmp) := NULL]

  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "p07_load_epic", nuts0_id = curr_nuts0, year = curr_year,
    kind = "epic_missing_simuid",
    requested = "exact (simu_id, lum_class) EPIC parameters",
    used = if (nrow(ctry_means) > 0L) "country_lum_mean (with EU fallback)" else "eu_lum_mean",
    affected_share = imp_share,
    reason = sprintf("%d of %d rows (%.1f ha) missing simu_id in EPIC Grassland tables", n_imp, n_before, imp_area_ha)
  )
}

temp_pasture[, forage_dm_t := area_ha * yldf_t_dm_ha]

assert_contract(
  temp_pasture, sprintf("p07/%s_%s/temp_pasture", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "lum_class", "area_ha", "yldf_t_dm_ha", "forage_dm_t", "docpd_t_c_ha_yr", "nfert_synth_est_kg_ha"),
  key_cols     = c("grid_id", "lum_class"),
  non_neg_cols = c("area_ha", "yldf_t_dm_ha", "forage_dm_t", "nfert_synth_est_kg_ha")
)

curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
  "p07_epic_grass", curr_nuts0, curr_year, "pasture_area_ha", "ha",
  sum(temp_pasture$area_ha), start_area_ha,
  sprintf("EPIC imputed area share = %.3f%%", 100 * imp_share)
)
curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
  "p07_epic_grass", curr_nuts0, curr_year, "forage_dm_t", "t DM",
  sum(temp_pasture$forage_dm_t), sum(temp_pasture$forage_dm_t),
  sprintf("Mean yldf_t_dm_ha = %.2f t DM/ha", sum(temp_pasture$forage_dm_t) / sum(temp_pasture$area_ha))
)
message(sprintf("  [p07] Forage DM = %.0f t (mean %.2f t DM/ha; EPIC imputed %.2f%% area).",
                sum(temp_pasture$forage_dm_t),
                sum(temp_pasture$forage_dm_t) / sum(temp_pasture$area_ha),
                100 * imp_share))
