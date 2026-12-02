##### PASTURE p11: full livestock & pasture GHG emissions + N excretion accounting
##### - Livestock emissions & N flows per head from FAOSTAT GLE + EMN
##### - Land-level pasture SOC CO2 (-docpd) and synthetic N2O kept strictly at (grid_id, lum_class) level

coef_cols <- c(
  "species",
  "ch4_enteric_t_head", "ch4_manure_mgt_t_head",
  "n2o_manure_mgt_dir_t_head", "n2o_manure_mgt_ind_t_head",
  "n2o_pasture_prp_dir_t_head", "n2o_pasture_prp_ind_t_head",
  "n2o_manure_apl_dir_t_head", "n2o_manure_apl_ind_t_head",
  "n_excreted_kg_head", "n_left_on_pasture_kg_head",
  "n_treated_mms_kg_head", "n_applied_soils_kg_head",
  "ch4_enteric_unfccc_t_head", "ch4_manure_mgt_unfccc_t_head",
  "n2o_manure_mgt_dir_unfccc_t_head"
)
alloc_sp <- merge(alloc_sp, curr_accounts[, ..coef_cols], by = "species", all.x = TRUE)

use_unfccc <- identical(toupper(FAOSTAT_EMISSION_SOURCE), "UNFCCC")
if (use_unfccc) {
  unf_cols <- c("ch4_enteric_unfccc_t_head", "ch4_manure_mgt_unfccc_t_head", "n2o_manure_mgt_dir_unfccc_t_head")
  active_acc <- curr_accounts[heads > 0]
  miss_pairs <- character()
  for (uc in unf_cols) {
    bad_sp <- active_acc$species[is.na(active_acc[[uc]])]
    if (length(bad_sp) > 0L) miss_pairs <- c(miss_pairs, paste0(bad_sp, ":", uc))
  }
  if (length(miss_pairs) > 0L) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "p11_emissions", nuts0_id = curr_nuts0, year = curr_year,
      kind = "unfccc_missing_species", requested = "UNFCCC GLE", used = "FAO TIER 1 fallback",
      affected_share = min(1.0, length(miss_pairs) / max(1L, nrow(active_acc) * length(unf_cols))),
      reason = sprintf("Missing UNFCCC columns: %s", paste(miss_pairs, collapse = ", "))
    )
  }
}

tier1_cols <- c(
  "ch4_enteric_t_head", "ch4_manure_mgt_t_head",
  "n2o_manure_mgt_dir_t_head", "n2o_manure_mgt_ind_t_head",
  "n2o_pasture_prp_dir_t_head", "n2o_pasture_prp_ind_t_head",
  "n2o_manure_apl_dir_t_head", "n2o_manure_apl_ind_t_head",
  "n_excreted_kg_head", "n_left_on_pasture_kg_head",
  "n_treated_mms_kg_head", "n_applied_soils_kg_head"
)
active_acc_t1 <- curr_accounts[heads > 0]
t1_miss <- character()
for (tc in tier1_cols) {
  bad_sp <- active_acc_t1$species[is.na(active_acc_t1[[tc]])]
  if (length(bad_sp) > 0L) t1_miss <- c(t1_miss, paste0(bad_sp, ":", tc))
}
if (length(t1_miss) > 0L && exists("curr_fallbacks", inherits = TRUE)) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "p11_emissions", nuts0_id = curr_nuts0, year = curr_year,
    kind = "faostat_emission_coef_missing_zeroed",
    requested = "complete FAOSTAT GLE/EMN per-head emission & N coefficients",
    used = sprintf("%d missing active coefficient(s) coerced to 0", length(t1_miss)),
    affected_share = min(1.0, length(t1_miss) / max(1L, nrow(active_acc_t1) * length(tier1_cols))),
    reason = paste(t1_miss, collapse = ", ")
  )
  warning(sprintf("[p11] Missing FAOSTAT emission/N coefficient(s) zeroed for %s (%s): %s",
                  curr_nuts0, curr_year, paste(t1_miss, collapse = ", ")))
}

alloc_sp[, `:=`(
  ch4_enteric_fao_t           = heads * fifelse(is.na(ch4_enteric_t_head), 0, ch4_enteric_t_head),
  ch4_manure_mgt_fao_t        = heads * fifelse(is.na(ch4_manure_mgt_t_head), 0, ch4_manure_mgt_t_head),
  ch4_enteric_unfccc_t        = heads * ch4_enteric_unfccc_t_head,
  ch4_manure_mgt_unfccc_t     = heads * ch4_manure_mgt_unfccc_t_head,
  n2o_manure_mgt_dir_unfccc_t = heads * n2o_manure_mgt_dir_unfccc_t_head,

  ch4_enteric_t = heads * fifelse(
    rep(use_unfccc, .N) & !is.na(ch4_enteric_unfccc_t_head),
    ch4_enteric_unfccc_t_head,
    fifelse(is.na(ch4_enteric_t_head), 0, ch4_enteric_t_head)
  ),
  ch4_manure_mgt_t = heads * fifelse(
    rep(use_unfccc, .N) & !is.na(ch4_manure_mgt_unfccc_t_head),
    ch4_manure_mgt_unfccc_t_head,
    fifelse(is.na(ch4_manure_mgt_t_head), 0, ch4_manure_mgt_t_head)
  ),
  n2o_manure_mgt_direct_t = heads * fifelse(
    rep(use_unfccc, .N) & !is.na(n2o_manure_mgt_dir_unfccc_t_head),
    n2o_manure_mgt_dir_unfccc_t_head,
    fifelse(is.na(n2o_manure_mgt_dir_t_head), 0, n2o_manure_mgt_dir_t_head)
  ),
  n2o_manure_mgt_indirect_t     = heads * fifelse(is.na(n2o_manure_mgt_ind_t_head), 0, n2o_manure_mgt_ind_t_head),
  n2o_pasture_prp_direct_t      = heads * fifelse(is.na(n2o_pasture_prp_dir_t_head), 0, n2o_pasture_prp_dir_t_head),
  n2o_pasture_prp_indirect_t    = heads * fifelse(is.na(n2o_pasture_prp_ind_t_head), 0, n2o_pasture_prp_ind_t_head),
  n2o_manure_applied_direct_t   = heads * fifelse(is.na(n2o_manure_apl_dir_t_head), 0, n2o_manure_apl_dir_t_head),
  n2o_manure_applied_indirect_t = heads * fifelse(is.na(n2o_manure_apl_ind_t_head), 0, n2o_manure_apl_ind_t_head),
  n_excreted_total_kg           = heads * fifelse(is.na(n_excreted_kg_head), 0, n_excreted_kg_head),
  n_left_on_pasture_kg          = heads * fifelse(is.na(n_left_on_pasture_kg_head), 0, n_left_on_pasture_kg_head),
  n_treated_mms_kg              = heads * fifelse(is.na(n_treated_mms_kg_head), 0, n_treated_mms_kg_head),
  n_applied_soils_kg            = heads * fifelse(is.na(n_applied_soils_kg_head), 0, n_applied_soils_kg_head)
)]

alloc_sp[, `:=`(
  n2o_manure_mgt_total_t     = n2o_manure_mgt_direct_t + n2o_manure_mgt_indirect_t,
  n2o_pasture_prp_total_t    = n2o_pasture_prp_direct_t + n2o_pasture_prp_indirect_t,
  n2o_manure_applied_total_t = n2o_manure_applied_direct_t + n2o_manure_applied_indirect_t
)]
alloc_sp[, `:=`(
  ghg_livestock_co2e_t = gwp_pair[["ch4"]] * (ch4_enteric_t + ch4_manure_mgt_t) +
    gwp_pair[["n2o"]] * (n2o_manure_mgt_total_t + n2o_pasture_prp_total_t + n2o_manure_applied_total_t)
)]

drop_coefs <- setdiff(coef_cols, "species")
alloc_sp[, (drop_coefs) := NULL]

c_co2   <- pasture_constants[["C_to_CO2"]]
n_n2o   <- pasture_constants[["N2O_N_to_N2O"]]
ef1     <- pasture_constants[["EF1_synth_ipcc2019"]]
f_gasf  <- pasture_constants[["Frac_GASF_ipcc2019"]]
ef4     <- pasture_constants[["EF4_volat_ipcc2019"]]
f_leach <- pasture_constants[["Frac_LEACH_ipcc2019"]]
ef5     <- pasture_constants[["EF5_leach_ipcc2019"]]
ind_f   <- f_gasf * ef4 + f_leach * ef5

temp_pasture[, `:=`(
  co2_soc_t                 = -docpd_t_c_ha_yr * area_ha * c_co2,
  n_synth_applied_kg        = nfert_synth_est_kg_ha * area_ha,
  n2o_synth_fert_direct_t   = (nfert_synth_est_kg_ha * area_ha / 1000) * ef1 * n_n2o,
  n2o_synth_fert_indirect_t = (nfert_synth_est_kg_ha * area_ha / 1000) * ind_f * n_n2o,
  n2o_epic_raw_nfert_diag_t = (nfert_kg_ha * area_ha / 1000) * (ef1 + ind_f) * n_n2o
)]
temp_pasture[, `:=`(
  n2o_synth_fert_total_t  = n2o_synth_fert_direct_t + n2o_synth_fert_indirect_t,
  ghg_pasture_soil_co2e_t = co2_soc_t + gwp_pair[["n2o"]] * (n2o_synth_fert_direct_t + n2o_synth_fert_indirect_t)
)]

lsk_lum <- alloc_sp[, .(
  lsu_allocated              = sum(lsu),
  heads_total                = sum(heads),
  milk_t                     = sum(milk_t),
  meat_t                     = sum(meat_t),
  ch4_enteric_t              = sum(ch4_enteric_t),
  ch4_manure_mgt_t           = sum(ch4_manure_mgt_t),
  n2o_manure_mgt_total_t     = sum(n2o_manure_mgt_total_t),
  n2o_pasture_prp_total_t    = sum(n2o_pasture_prp_total_t),
  n2o_manure_applied_total_t = sum(n2o_manure_applied_total_t),
  n_excreted_total_kg        = sum(n_excreted_total_kg),
  n_left_on_pasture_kg       = sum(n_left_on_pasture_kg),
  n_applied_soils_kg         = sum(n_applied_soils_kg),
  ghg_livestock_co2e_t       = sum(ghg_livestock_co2e_t)
), by = .(grid_id, lum_class)]

sp_wide <- dcast(alloc_sp, grid_id + lum_class ~ species, value.var = c("heads", "lsu"), fill = 0)
setnames(sp_wide,
         c("heads_dairy_cattle", "heads_non_dairy_cattle", "heads_sheep", "heads_goats",
           "lsu_dairy_cattle", "lsu_non_dairy_cattle", "lsu_sheep", "lsu_goats"),
         c("dairy_cattle_heads", "non_dairy_cattle_heads", "sheep_heads", "goats_heads",
           "dairy_cattle_lsu", "non_dairy_cattle_lsu", "sheep_lsu", "goats_lsu"))

lum_summary <- merge(temp_pasture, lsk_lum, by = c("grid_id", "lum_class"), all.x = TRUE)
lum_summary <- merge(lum_summary, sp_wide, by = c("grid_id", "lum_class"), all.x = TRUE)
if (nrow(lum_summary) != nrow(temp_pasture)) {
  stop(sprintf("[p11] 1:1 join cardinality failed on lum_summary (%d vs %d).",
               nrow(lum_summary), nrow(temp_pasture)))
}

lum_summary[, ghg_total_co2e_t := ghg_livestock_co2e_t + ghg_pasture_soil_co2e_t]
assert_contract(
  lum_summary, sprintf("p11/%s_%s/lum_summary", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "lum_class", "area_ha", "forage_dm_t", "lsu_allocated",
                   "co2_soc_t", "n2o_synth_fert_total_t", "ghg_livestock_co2e_t", "ghg_pasture_soil_co2e_t", "ghg_total_co2e_t"),
  key_cols     = c("grid_id", "lum_class"),
  non_neg_cols = c("area_ha", "forage_dm_t", "lsu_allocated", "n2o_synth_fert_total_t", "ghg_livestock_co2e_t")
)

## Cell summary band names match codes/support/dictionaries/pasture_band_catalogue.csv verbatim
lum_summary[, `:=`(
  n_ocpd__  = fifelse(!is.na(ocpd_t_c_ha), ocpd_t_c_ha * area_ha, 0),
  d_ocpd__  = fifelse(!is.na(ocpd_t_c_ha), area_ha, 0),
  n_docpd__ = fifelse(!is.na(docpd_t_c_ha_yr), docpd_t_c_ha_yr * area_ha, 0),
  d_docpd__ = fifelse(!is.na(docpd_t_c_ha_yr), area_ha, 0),
  n_nf__    = fifelse(!is.na(nfert_kg_ha), nfert_kg_ha * area_ha, 0),
  d_nf__    = fifelse(!is.na(nfert_kg_ha), area_ha, 0),
  n_nfs__   = fifelse(!is.na(nfert_synth_est_kg_ha), nfert_synth_est_kg_ha * area_ha, 0),
  d_nfs__   = fifelse(!is.na(nfert_synth_est_kg_ha), area_ha, 0)
)]
cell_summary <- lum_summary[, .(
  x_laea_m                   = x_laea_m[1L],
  y_laea_m                   = y_laea_m[1L],
  simu_id                    = simu_id[1L],
  nuts2_id                   = nuts2_id[1L],
  area_ha                    = sum(area_ha),
  area_km2                   = sum(area_km2),
  forage_dm_t                = sum(forage_dm_t),
  n_ocpd__                   = sum(n_ocpd__),  d_ocpd__  = sum(d_ocpd__),
  n_docpd__                  = sum(n_docpd__), d_docpd__ = sum(d_docpd__),
  n_nf__                     = sum(n_nf__),    d_nf__    = sum(d_nf__),
  n_nfs__                    = sum(n_nfs__),   d_nfs__   = sum(d_nfs__),
  lsu_total                  = sum(lsu_allocated),
  dairy_cattle_lsu           = sum(dairy_cattle_lsu),
  non_dairy_cattle_lsu       = sum(non_dairy_cattle_lsu),
  sheep_lsu                  = sum(sheep_lsu),
  goats_lsu                  = sum(goats_lsu),
  heads_total                = sum(heads_total),
  dairy_cattle_heads         = sum(dairy_cattle_heads),
  non_dairy_cattle_heads     = sum(non_dairy_cattle_heads),
  sheep_heads                = sum(sheep_heads),
  goats_heads                = sum(goats_heads),
  milk_t                     = sum(milk_t),
  meat_t                     = sum(meat_t),
  ch4_enteric_t              = sum(ch4_enteric_t),
  ch4_manure_mgt_t           = sum(ch4_manure_mgt_t),
  n2o_manure_mgt_total_t     = sum(n2o_manure_mgt_total_t),
  n2o_pasture_prp_total_t    = sum(n2o_pasture_prp_total_t),
  n2o_manure_applied_total_t = sum(n2o_manure_applied_total_t),
  n2o_synth_fert_total_t     = sum(n2o_synth_fert_total_t),
  co2_soc_t                  = sum(co2_soc_t),
  n_excreted_total_kg        = sum(n_excreted_total_kg),
  n_left_on_pasture_kg       = sum(n_left_on_pasture_kg),
  n_applied_soils_kg         = sum(n_applied_soils_kg),
  ghg_livestock_co2e_t       = sum(ghg_livestock_co2e_t),
  ghg_pasture_soil_co2e_t    = sum(ghg_pasture_soil_co2e_t),
  ghg_total_co2e_t           = sum(ghg_total_co2e_t)
), by = grid_id]
lum_summary[, c("n_ocpd__", "d_ocpd__", "n_docpd__", "d_docpd__", "n_nf__", "d_nf__", "n_nfs__", "d_nfs__") := NULL]
cell_summary[, `:=`(
  yldf_t_dm_ha     = forage_dm_t / area_ha,
  ocpd_t_c_ha      = fifelse(d_ocpd__ > 0, n_ocpd__ / d_ocpd__, NA_real_),
  docpd_t_c_ha_yr  = fifelse(d_docpd__ > 0, n_docpd__ / d_docpd__, NA_real_),
  nfert_kg_ha      = fifelse(d_nf__ > 0, n_nf__ / d_nf__, NA_real_),
  nfert_synth_mean = fifelse(d_nfs__ > 0, n_nfs__ / d_nfs__, NA_real_)
)]
cell_summary[, c("n_ocpd__", "d_ocpd__", "n_docpd__", "d_docpd__", "n_nf__", "d_nf__", "n_nfs__", "d_nfs__") := NULL]

assert_contract(
  cell_summary, sprintf("p11/%s_%s/cell_summary", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "x_laea_m", "y_laea_m", "area_ha", "forage_dm_t", "lsu_total", "ghg_total_co2e_t"),
  key_cols     = "grid_id",
  non_neg_cols = c("area_ha", "forage_dm_t", "lsu_total", "ghg_livestock_co2e_t")
)

chk_ghg <- merge(
  alloc_sp[, .(
    ch4_ent = sum(ch4_enteric_fao_t),
    ch4_mms = sum(ch4_manure_mgt_fao_t),
    n2o_prp = sum(n2o_pasture_prp_total_t),
    nex_kg  = sum(n_excreted_total_kg)
  ), by = species],
  curr_accounts[, .(
    species,
    ch4_ent_tgt = ch4_enteric_t,
    ch4_mms_tgt = ch4_manure_mgt_t,
    n2o_prp_tgt = n2o_pasture_prp_total_t,
    nex_kg_tgt  = n_excreted_total_kg
  )],
  by = "species"
)
chk_pairs <- list(
  c("ch4_ent", "ch4_ent_tgt", "CH4 enteric"),
  c("ch4_mms", "ch4_mms_tgt", "CH4 manure management"),
  c("n2o_prp", "n2o_prp_tgt", "N2O pasture PRP"),
  c("nex_kg",  "nex_kg_tgt",  "N excreted")
)
for (i in seq_len(nrow(chk_ghg))) {
  r <- chk_ghg[i]
  for (pr_chk in chk_pairs) {
    v_alloc <- as.numeric(r[[pr_chk[1L]]])
    v_tgt   <- as.numeric(r[[pr_chk[2L]]])
    if (!is.na(v_tgt) && v_tgt > 0) {
      rel <- abs(v_alloc - v_tgt) / v_tgt
      if (rel > 1e-4) {
        stop(sprintf("[p11] %s conservation failed for %s (%s): alloc=%.4f vs tgt=%.4f (rel=%.3e)",
                     pr_chk[3L], curr_nuts0, r$species, v_alloc, v_tgt, rel))
      }
    }
  }
}

curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
  "p11_emissions", curr_nuts0, curr_year, "ch4_enteric_fao_t", "t CH4",
  sum(alloc_sp$ch4_enteric_fao_t), sum(curr_accounts$ch4_enteric_t, na.rm = TRUE)
)
curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
  "p11_emissions", curr_nuts0, curr_year, "co2_soc_t", "t CO2",
  sum(cell_summary$co2_soc_t), sum(temp_pasture$co2_soc_t),
  "Checked cell_summary == lum_summary (zero species multiplication)"
)
curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
  "p11_emissions", curr_nuts0, curr_year, "n2o_synth_fert_total_t", "t N2O",
  sum(cell_summary$n2o_synth_fert_total_t), sum(temp_pasture$n2o_synth_fert_total_t),
  "Checked cell_summary == lum_summary (zero species multiplication)"
)

message(sprintf("  [p11] GHG total = %.2f Mt CO2e (Livestock %.2f Mt + Soil %.2f Mt, GWP=%s).",
                sum(cell_summary$ghg_total_co2e_t) / 1e6,
                sum(cell_summary$ghg_livestock_co2e_t) / 1e6,
                sum(cell_summary$ghg_pasture_soil_co2e_t) / 1e6,
                GWP_VERSION))
