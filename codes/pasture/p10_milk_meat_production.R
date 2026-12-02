##### PASTURE p10: milk & meat production reconciled 100% to FAOSTAT QCL targets
##### Optional Eurostat NUTS2 cow milk yield prior (agr_r_milkpr / ef_lsk_bovine)

alloc_sp <- merge(
  alloc_sp,
  curr_accounts[, .(species, milk_t_target = milk_t, meat_t_target = meat_t, milk_t_head, meat_t_head)],
  by = "species",
  all.x = TRUE
)

alloc_sp[, meat_t := fifelse(!is.na(meat_t_head), heads * meat_t_head, 0)]
alloc_sp[, milk_yield_idx := 1.0]

tot_dc_heads <- sum(alloc_sp[species == "dairy_cattle"]$heads, na.rm = TRUE)
matched_dc_share <- 0
if (isTRUE(USE_EUROSTAT_PRIORS) && tot_dc_heads > 0) {
  xwalk_leg_p10 <- if (exists("nuts2_legacy_crosswalk_csv", inherits = TRUE)) {
    nuts2_legacy_crosswalk_csv
  } else {
    "codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv"
  }
  target_dc_n2 <- unique(alloc_sp[species == "dairy_cattle"]$nuts2_id)
  if (nrow(curr_eurostat_milk) > 0L && nrow(curr_eurostat_lsk) > 0L) {
    dc_lsk <- curr_eurostat_lsk[species == "dairy_cattle" & substr(nuts2_id, 1L, 2L) == curr_nuts0]
    dc_lsk <- harmonize_legacy_nuts2_to_2016(
      dc_lsk,
      target_nuts2_ids = target_dc_n2,
      xwalk_path       = xwalk_leg_p10,
      val_col          = "heads_fss",
      group_cols       = intersect(c("nuts0_id", "year", "species"), names(dc_lsk))
    )[, .(nuts2_id, heads_fss)]

    dc_mk <- curr_eurostat_milk[substr(nuts2_id, 1L, 2L) == curr_nuts0]
    dc_mk <- harmonize_legacy_nuts2_to_2016(
      dc_mk,
      target_nuts2_ids = target_dc_n2,
      xwalk_path       = xwalk_leg_p10,
      val_col          = "milk_cow_t_eurostat",
      group_cols       = intersect(c("nuts0_id", "year"), names(dc_mk))
    )[, .(nuts2_id, milk_cow_t_eurostat)]

    dc_reg <- merge(dc_lsk, dc_mk, by = "nuts2_id", all = FALSE)
    dc_reg <- dc_reg[!is.na(heads_fss) & heads_fss > 0 & !is.na(milk_cow_t_eurostat) & milk_cow_t_eurostat > 0]

    if (nrow(dc_reg) > 0L) {
      dc_reg[, yld_raw := milk_cow_t_eurostat / heads_fss]
      mean_yld <- stats::weighted.mean(dc_reg$yld_raw, dc_reg$heads_fss)
      if (!is.na(mean_yld) && mean_yld > 0) {
        dc_reg[, idx := yld_raw / mean_yld]
        alloc_sp[dc_reg, on = "nuts2_id", idx := i.idx]
        alloc_sp[species == "dairy_cattle" & !is.na(idx), milk_yield_idx := idx]
        matched_dc_share <- sum(alloc_sp[species == "dairy_cattle" & !is.na(idx)]$heads, na.rm = TRUE) / tot_dc_heads
        alloc_sp[, idx := NULL]
      }
    }
  }
  if (matched_dc_share <= 0) {
    if (exists("curr_fallbacks", inherits = TRUE)) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "p10_production", nuts0_id = curr_nuts0, year = curr_year,
        kind = "eurostat_nuts2_milk_prior_absent",
        requested = "Eurostat NUTS2 dairy milk yield prior (agr_r_milkpr x ef_lsk_bovine)",
        used = "uniform national dairy milk yield (milk_yield_idx = 1.0)",
        affected_share = 1.0,
        reason = "No matching Eurostat NUTS2 milk & dairy cow head records"
      )
    }
  } else if (matched_dc_share < 1 - 1e-6) {
    if (exists("curr_fallbacks", inherits = TRUE)) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "p10_production", nuts0_id = curr_nuts0, year = curr_year,
        kind = "eurostat_nuts2_milk_prior_partial",
        requested = "100% dairy head coverage of Eurostat NUTS2 milk yield prior",
        used = sprintf("%.2f%% matched; remainder uses national yield (milk_yield_idx = 1.0)", 100 * matched_dc_share),
        affected_share = 1 - matched_dc_share,
        reason = "Unmapped/missing NUTS2 dairy milk yield records"
      )
    }
  }
}

alloc_sp[, milk_t_unscaled := fifelse(!is.na(milk_t_head), heads * milk_t_head * milk_yield_idx, 0)]

milk_scale_dt <- alloc_sp[, .(
  milk_raw = sum(milk_t_unscaled),
  milk_tgt = milk_t_target[1L]
), by = species]
milk_scale_dt[, milk_shifter := fifelse(!is.na(milk_tgt) & milk_raw > 0, milk_tgt / milk_raw, 1.0)]

alloc_sp <- merge(alloc_sp, milk_scale_dt[, .(species, milk_shifter)], by = "species", all.x = TRUE)
alloc_sp[, milk_t := milk_t_unscaled * milk_shifter]
alloc_sp[, c("milk_t_unscaled", "milk_shifter", "milk_yield_idx", "milk_t_target", "meat_t_target", "milk_t_head", "meat_t_head") := NULL]

assert_contract(
  alloc_sp, sprintf("p10/%s_%s/alloc_sp", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "lum_class", "species", "lsu", "heads", "milk_t", "meat_t"),
  key_cols     = c("grid_id", "lum_class", "species"),
  non_neg_cols = c("lsu", "heads", "milk_t", "meat_t")
)

prod_chk <- merge(
  alloc_sp[, .(milk_alloc = sum(milk_t), meat_alloc = sum(meat_t)), by = species],
  curr_accounts[, .(species, milk_target = milk_t, meat_target = meat_t)],
  by = "species"
)
for (i in seq_len(nrow(prod_chk))) {
  r <- prod_chk[i]
  if (!is.na(r$milk_target) && r$milk_target > 0) {
    rel <- abs(r$milk_alloc - r$milk_target) / r$milk_target
    if (rel > 1e-4) stop(sprintf("[p10] Milk conservation failed for %s (%s): rel=%.3e", curr_nuts0, r$species, rel))
    curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
      "p10_production", curr_nuts0, curr_year, paste0("milk_t_", r$species), "t", r$milk_alloc, r$milk_target
    )
  }
  if (!is.na(r$meat_target) && r$meat_target > 0) {
    rel <- abs(r$meat_alloc - r$meat_target) / r$meat_target
    if (rel > 1e-4) stop(sprintf("[p10] Meat conservation failed for %s (%s): rel=%.3e", curr_nuts0, r$species, rel))
    curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
      "p10_production", curr_nuts0, curr_year, paste0("meat_t_", r$species), "t", r$meat_alloc, r$meat_target
    )
  }
}

message(sprintf("  [p10] Reconciled milk = %.0f t, meat = %.0f t.", sum(alloc_sp$milk_t), sum(alloc_sp$meat_t)))
