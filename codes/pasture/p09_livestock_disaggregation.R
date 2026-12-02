##### PASTURE p09: endogenous spatial carrying-capacity proxy & 2D IPF livestock disaggregation
##### - Default GAMMA_LEVEL="nuts0": gamma_c = sum(forage_dm_t) / sum(FAOSTAT_LSU_c) [t DM / LSU / yr]
#####   acts strictly as a national spatial carrying-capacity proxy (how many LSU a pixel can sustain
#####   proportionally to EPIC pasture forage), NOT a comprehensive physiological feed parameter.
##### - Optional GAMMA_LEVEL="nuts2" (Part A): sub-national NUTS2 gamma_r from Eurostat FSS harmonized
#####   to FAOSTAT EK LSU with clamping [0.25, 4.0] * gamma_c, minimum 1e-4 forage share, and unmatched
#####   fallback to gamma_c, renormalized to preserve exact national FAOSTAT totals.
##### - Part B (maize silage / fodder / concentrate feed balancing) remains shelved in
#####   docs/future_dev_subnational_feed_balance.md.
##### - Species disaggregation via 2D IPF with Eurostat NUTS2 species priors (ef_lsk_*)

GAMMA_NUTS2_MIN_RATIO <- 0.25
GAMMA_NUTS2_MAX_RATIO <- 4.0
GAMMA_NUTS2_MIN_FORAGE_SHARE <- 1e-4

gamma_level <- if (exists("GAMMA_LEVEL", inherits = TRUE) && !is.null(GAMMA_LEVEL) && nzchar(GAMMA_LEVEL)) {
  tolower(trimws(as.character(GAMMA_LEVEL)[1L]))
} else {
  "nuts0"
}
if (!gamma_level %in% c("nuts0", "nuts2")) {
  stop(sprintf("[p09] Unsupported GAMMA_LEVEL '%s'; allowed: 'nuts0', 'nuts2'.", gamma_level))
}

use_euro_priors <- exists("USE_EUROSTAT_PRIORS", inherits = TRUE) && isTRUE(USE_EUROSTAT_PRIORS)
euro_lsk_tbl <- if (exists("curr_eurostat_lsk", inherits = TRUE) && !is.null(curr_eurostat_lsk)) {
  curr_eurostat_lsk
} else {
  data.table()
}

sp_order <- c("dairy_cattle", "non_dairy_cattle", "sheep", "goats")
acc_ord  <- curr_accounts[match(sp_order, species)]
if (any(is.na(acc_ord$species))) {
  stop(sprintf("[p09] Missing species in curr_accounts for %s %s.", curr_nuts0, curr_year))
}

na_sp <- acc_ord[is.na(heads) | is.na(lsu), species]
if (length(na_sp) > 0L) {
  for (sp in na_sp) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "p09_disaggregation", nuts0_id = curr_nuts0, year = curr_year,
      kind = "faostat_species_unreported_zero",
      requested = sprintf("FAOSTAT 5-yr average heads/LSU for %s", sp),
      used = "0 heads / 0 LSU",
      affected_share = 0,
      reason = "Species has 0 reported observations in FAOSTAT 5-year window"
    )
  }
  acc_ord[is.na(heads), heads := 0]
  acc_ord[is.na(lsu),   lsu   := 0]
}

bad_coh <- acc_ord[!is.na(heads) & heads > 0 & (is.na(lsu) | lsu <= 0 | is.na(lsu_per_head) | lsu_per_head <= 0)]
if (nrow(bad_coh) > 0L) {
  stop(sprintf("[p09] Positive heads with missing/non-positive LSU or lsu_per_head in %s %s (%s); regenerate faostat_national_accounts via codes/support/prep_faostat_accounts.R.",
               curr_nuts0, curr_year, paste(bad_coh$species, collapse = ", ")))
}

total_forage_dm_t <- sum(temp_pasture$forage_dm_t)
total_lsu_target  <- sum(acc_ord$lsu)
if (total_forage_dm_t <= 0 || total_lsu_target <= 0) {
  stop(sprintf("[p09] Non-positive forage (%.2f) or LSU target (%.2f) in %s %s.",
               total_forage_dm_t, total_lsu_target, curr_nuts0, curr_year))
}

grazing_feed_coef_t_dm_lsu <- total_forage_dm_t / total_lsu_target

nat_lsu_shares <- acc_ord$lsu / total_lsu_target
names(nat_lsu_shares) <- sp_order

seed_mat <- matrix(
  rep(nat_lsu_shares, each = nrow(temp_pasture)),
  nrow = nrow(temp_pasture), ncol = length(sp_order),
  dimnames = list(NULL, sp_order)
)

pr_w <- NULL
eurostat_lsk_cov_share <- 0
prior_applied <- FALSE
if (use_euro_priors && nrow(euro_lsk_tbl) > 0L) {
  sub_lsk <- euro_lsk_tbl[substr(nuts2_id, 1L, 2L) == curr_nuts0]
  xwalk_leg <- if (exists("nuts2_legacy_crosswalk_csv", inherits = TRUE)) {
    nuts2_legacy_crosswalk_csv
  } else {
    "codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv"
  }
  sub_lsk <- harmonize_legacy_nuts2_to_2016(
    sub_lsk,
    target_nuts2_ids = unique(temp_pasture$nuts2_id),
    xwalk_path       = xwalk_leg,
    val_col          = "heads_fss",
    group_cols       = intersect(c("nuts0_id", "year", "species"), names(sub_lsk))
  )
  if (nrow(sub_lsk) > 0L) {
    pr <- merge(
      sub_lsk,
      acc_ord[, .(species, lsu_per_head)],
      by = "species", all.x = TRUE
    )
    pr[, prior_lsu := heads_fss * lsu_per_head]
    pr_w <- dcast(pr, nuts2_id ~ species, value.var = "prior_lsu", fun.aggregate = sum, na.rm = TRUE)
    for (sp in sp_order) {
      if (!sp %in% names(pr_w)) pr_w[, (sp) := 0]
    }
    pr_w[, tot_pr := rowSums(.SD), .SDcols = sp_order]
    pr_w <- pr_w[tot_pr > 0]

    if (nrow(pr_w) > 0L) {
      for (sp in sp_order) {
        pr_w[, (sp) := get(sp) / tot_pr]
      }
      row_nuts <- data.table(row_id = seq_len(nrow(temp_pasture)), nuts2_id = temp_pasture$nuts2_id)
      row_pr <- merge(row_nuts, pr_w[, c("nuts2_id", sp_order), with = FALSE], by = "nuts2_id", all.x = TRUE, sort = FALSE)
      setorder(row_pr, row_id)

      matched_rows <- !is.na(row_pr[[sp_order[1L]]])
      eurostat_lsk_cov_share <- sum(temp_pasture$forage_dm_t[matched_rows]) / total_forage_dm_t

      if (any(matched_rows)) {
        prior_applied <- TRUE
        for (sp in sp_order) {
          vals <- row_pr[[sp]]
          seed_mat[matched_rows, sp] <- vals[matched_rows]
        }
      }
      if (eurostat_lsk_cov_share < 1 - 1e-6 && prior_applied) {
        curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
          stage = "p09_disaggregation", nuts0_id = curr_nuts0, year = curr_year,
          kind = "eurostat_nuts2_prior_partial",
          requested = "100% forage coverage of Eurostat NUTS2 livestock prior",
          used = sprintf("%.2f%% matched; remainder uses national FAOSTAT species shares", 100 * eurostat_lsk_cov_share),
          affected_share = 1 - eurostat_lsk_cov_share,
          reason = "Border or unmapped NUTS2 cells absent from Eurostat FSS NUTS2 table"
        )
      }
    }
  }
}
if (!prior_applied) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "p09_disaggregation", nuts0_id = curr_nuts0, year = curr_year,
    kind = "eurostat_nuts2_prior_absent",
    requested = "Eurostat NUTS2 ef_lsk_* prior",
    used = "national FAOSTAT species shares across all pixels",
    affected_share = 1.0,
    reason = ifelse(use_euro_priors, "No matching Eurostat NUTS2 rows available", "USE_EUROSTAT_PRIORS = FALSE")
  )
}

nuts2_forage <- temp_pasture[, .(
  forage_dm_t = sum(forage_dm_t),
  area_ha     = sum(area_ha)
), by = nuts2_id]
if (!is.null(pr_w) && nrow(pr_w) > 0L) {
  nuts2_forage <- merge(nuts2_forage, pr_w[, .(nuts2_id, lsu_fss_ek = tot_pr)], by = "nuts2_id", all.x = TRUE)
} else {
  nuts2_forage[, lsu_fss_ek := NA_real_]
}
nuts2_forage[, `:=`(nuts0_id = curr_nuts0, year = curr_year, gamma_c_nat = grazing_feed_coef_t_dm_lsu)]

if (gamma_level == "nuts2") {
  nuts2_forage[, is_matched := !is.na(nuts2_id) &
                 substr(nuts2_id, 1L, 2L) == curr_nuts0 &
                 !is.na(lsu_fss_ek) & lsu_fss_ek > 0 &
                 forage_dm_t > 0 &
                 (forage_dm_t / total_forage_dm_t) >= GAMMA_NUTS2_MIN_FORAGE_SHARE]
  n_same_ctry_n2 <- nrow(nuts2_forage[!is.na(nuts2_id) & substr(nuts2_id, 1L, 2L) == curr_nuts0])

  if (!use_euro_priors || sum(nuts2_forage$is_matched) < 2L) {
    nuts2_forage[, `:=`(
      gamma_r_raw        = grazing_feed_coef_t_dm_lsu,
      gamma_r_eff        = grazing_feed_coef_t_dm_lsu,
      gamma_ratio_to_nat = 1.0,
      gamma_source       = "nuts0_fallback",
      lsu_total          = forage_dm_t / grazing_feed_coef_t_dm_lsu
    )]
    if (n_same_ctry_n2 >= 2L) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "p09_disaggregation", nuts0_id = curr_nuts0, year = curr_year,
        kind = "gamma_nuts2_fallback_to_nuts0",
        requested = "GAMMA_LEVEL='nuts2' across >=2 matched NUTS2 regions",
        used = "national gamma_c across all pixels",
        affected_share = 1.0,
        reason = ifelse(!use_euro_priors, "USE_EUROSTAT_PRIORS = FALSE",
                        sprintf("Fewer than 2 NUTS2 regions matched Eurostat FSS (matched=%d)", sum(nuts2_forage$is_matched)))
      )
    }
  } else {
    B_matched   <- sum(nuts2_forage[is_matched == TRUE]$forage_dm_t)
    L_matched   <- total_lsu_target * (B_matched / total_forage_dm_t)
    fss_sum_m   <- sum(nuts2_forage[is_matched == TRUE]$lsu_fss_ek)
    min_gamma_r <- GAMMA_NUTS2_MIN_RATIO * grazing_feed_coef_t_dm_lsu
    max_gamma_r <- GAMMA_NUTS2_MAX_RATIO * grazing_feed_coef_t_dm_lsu

    nuts2_forage[is_matched == TRUE, `:=`(
      lsu_r_raw   = L_matched * (lsu_fss_ek / fss_sum_m),
      gamma_r_raw = forage_dm_t / (L_matched * (lsu_fss_ek / fss_sum_m))
    )]
    nuts2_forage[is_matched == TRUE, `:=`(
      gamma_clamped = pmin(max_gamma_r, pmax(min_gamma_r, gamma_r_raw)),
      gamma_source  = fifelse(gamma_r_raw < min_gamma_r - 1e-12 | gamma_r_raw > max_gamma_r + 1e-12,
                              "nuts2_clamped", "nuts2_fss")
    )]
    nuts2_forage[is_matched == FALSE, `:=`(
      lsu_r_raw     = NA_real_,
      gamma_r_raw   = NA_real_,
      gamma_clamped = grazing_feed_coef_t_dm_lsu,
      gamma_source  = "nuts0_fallback"
    )]
    nuts2_forage[, lsu_unnorm := fifelse(forage_dm_t > 0, forage_dm_t / gamma_clamped, 0)]
    renorm_scale <- total_lsu_target / sum(nuts2_forage$lsu_unnorm)
    nuts2_forage[, `:=`(
      gamma_r_eff        = gamma_clamped / renorm_scale,
      lsu_total          = lsu_unnorm * renorm_scale,
      gamma_ratio_to_nat = (gamma_clamped / renorm_scale) / grazing_feed_coef_t_dm_lsu
    )]

    clamped_n2 <- nuts2_forage[gamma_source == "nuts2_clamped"]
    if (nrow(clamped_n2) > 0L) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "p09_disaggregation", nuts0_id = curr_nuts0, year = curr_year,
        kind = "gamma_nuts2_clamped",
        requested = sprintf("Uncapped NUTS2 gamma_r within [%.2f, %.2f] x gamma_c", GAMMA_NUTS2_MIN_RATIO, GAMMA_NUTS2_MAX_RATIO),
        used = paste(clamped_n2$nuts2_id, collapse = ", "),
        affected_share = sum(clamped_n2$forage_dm_t) / total_forage_dm_t,
        reason = "Clamped outlier/urban NUTS2 regions before exact national LSU renormalization"
      )
    }
    fb_n2 <- nuts2_forage[gamma_source == "nuts0_fallback" & (is.na(nuts2_id) | substr(nuts2_id, 1L, 2L) == curr_nuts0)]
    if (nrow(fb_n2) > 0L) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "p09_disaggregation", nuts0_id = curr_nuts0, year = curr_year,
        kind = "gamma_nuts2_unmatched_fallback",
        requested = "NUTS2 FSS prior coverage for every same-country NUTS2",
        used = paste(fb_n2$nuts2_id, collapse = ", "),
        affected_share = sum(fb_n2$forage_dm_t) / total_forage_dm_t,
        reason = "Unmatched or <0.01% forage-share NUTS2 region fell back to national gamma_c"
      )
    }
  }

  row_g <- merge(
    data.table(row_id = seq_len(nrow(temp_pasture)), nuts2_id = temp_pasture$nuts2_id),
    nuts2_forage[, .(nuts2_id, gamma_r_eff)],
    by = "nuts2_id", all.x = TRUE, sort = FALSE
  )
  setorder(row_g, row_id)
  gamma_row_vec <- fifelse(is.na(row_g$gamma_r_eff), grazing_feed_coef_t_dm_lsu, row_g$gamma_r_eff)
  temp_pasture[, `:=`(
    grazing_feed_coef_t_dm_lsu = gamma_row_vec,
    lsu_total                  = forage_dm_t / gamma_row_vec
  )]
  if (abs(sum(temp_pasture$lsu_total) - total_lsu_target) > 1e-6 * total_lsu_target) {
    stop(sprintf("[p09] NUTS2 gamma_r LSU renormalization failed in %s %s: %.6f vs %.6f",
                 curr_nuts0, curr_year, sum(temp_pasture$lsu_total), total_lsu_target))
  }
} else {
  nuts2_forage[, `:=`(
    gamma_r_raw        = grazing_feed_coef_t_dm_lsu,
    gamma_r_eff        = grazing_feed_coef_t_dm_lsu,
    gamma_ratio_to_nat = 1.0,
    gamma_source       = "nuts0",
    lsu_total          = forage_dm_t / grazing_feed_coef_t_dm_lsu
  )]
  temp_pasture[, `:=`(
    grazing_feed_coef_t_dm_lsu = grazing_feed_coef_t_dm_lsu,
    lsu_total                  = forage_dm_t / grazing_feed_coef_t_dm_lsu
  )]
}

nuts2_gamma_summary <- nuts2_forage[, .(
  nuts0_id, year, nuts2_id, area_ha, forage_dm_t, lsu_total, lsu_fss_ek,
  gamma_c_nat, gamma_r_raw, gamma_r_eff, gamma_ratio_to_nat, gamma_source
)]

ipf_res <- solve_ipf_2d(
  seed_mat    = seed_mat,
  row_targets = temp_pasture$lsu_total,
  col_targets = acc_ord$lsu,
  rel_tol     = 1e-9,
  max_iter    = 500L
)
prior_kl_div <- compute_kl_divergence(ipf_res$alloc, seed_mat, temp_pasture$forage_dm_t)

alloc_list <- vector("list", length(sp_order))
for (j in seq_along(sp_order)) {
  sp <- sp_order[j]
  w_lsu <- acc_ord$lsu_per_head[j]
  lsu_vec <- ipf_res$alloc[, j]
  heads_vec <- if (!is.na(w_lsu) && w_lsu > 0) lsu_vec / w_lsu else rep(0, length(lsu_vec))
  alloc_list[[j]] <- data.table(
    grid_id   = temp_pasture$grid_id,
    x_laea_m  = temp_pasture$x_laea_m,
    y_laea_m  = temp_pasture$y_laea_m,
    simu_id   = temp_pasture$simu_id,
    nuts2_id  = temp_pasture$nuts2_id,
    lum_class = temp_pasture$lum_class,
    species   = sp,
    lsu       = lsu_vec,
    heads     = heads_vec
  )
}
alloc_sp <- rbindlist(alloc_list, use.names = TRUE, fill = TRUE)

assert_contract(
  alloc_sp, sprintf("p09/%s_%s/alloc_sp", curr_nuts0, curr_year),
  req_cols     = c("grid_id", "lum_class", "species", "lsu", "heads"),
  key_cols     = c("grid_id", "lum_class", "species"),
  non_neg_cols = c("lsu", "heads")
)

for (j in seq_along(sp_order)) {
  sp <- sp_order[j]
  sub_sp <- alloc_sp[species == sp]
  curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
    "p09_disaggregation", curr_nuts0, curr_year,
    paste0("lsu_", sp), "LSU", sum(sub_sp$lsu), acc_ord$lsu[j],
    sprintf("IPF %s (%d iters)", ipf_res$stop_reason, ipf_res$iterations)
  )
  curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
    "p09_disaggregation", curr_nuts0, curr_year,
    paste0("heads_", sp), "heads", sum(sub_sp$heads), acc_ord$heads[j],
    "Converted via FAOSTAT EK lsu_per_head"
  )
  rel_h <- if (!is.na(acc_ord$heads[j]) && acc_ord$heads[j] > 0) abs(sum(sub_sp$heads) - acc_ord$heads[j]) / acc_ord$heads[j] else 0
  if (rel_h > 1e-4) {
    stop(sprintf("[p09] Head conservation failed for %s %s (%s): rel diff = %.4e",
                 curr_nuts0, curr_year, sp, rel_h))
  }
}

message(sprintf("  [p09] gamma_level=%s | National gamma_c = %.3f t DM/LSU/yr | IPF %s (%d iters) | NUTS2 prior cov = %.1f%%",
                gamma_level, grazing_feed_coef_t_dm_lsu, ipf_res$stop_reason, ipf_res$iterations,
                100 * eurostat_lsk_cov_share))
