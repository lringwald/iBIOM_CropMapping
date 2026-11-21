##### PASTURE p13b: non-self-contained external & sub-national performance evaluation

library(data.table)
library(dplyr)

if (!exists("PASTURE_RESULT_TAG")) {
  if (!file.exists("user_config.R")) stop("user_config.R not found.")
  source("user_config.R")
  source("codes/support/fun_contracts.R")
  source("codes/01_settings.R")
  source("codes/support/fun_pasture_contracts.R")
}

rep_dir <- file.path("output", PASTURE_RESULT_TAG, "report")
dir.create(rep_dir, recursive = TRUE, showWarnings = FALSE)
manifest_rel <- file.path("output", PASTURE_RESULT_TAG, "pasture_run_manifest.json")

agg_path  <- file.path("output", PASTURE_RESULT_TAG, "aggregated", sprintf("%s_pasture_aggregated.rds", PASTURE_RESULT_TAG))
simu_path <- file.path("output", PASTURE_RESULT_TAG, "simu_res", sprintf("%s_pasture_simu_res.rds", PASTURE_RESULT_TAG))
agg  <- readRDS(agg_path)
simu <- readRDS(simu_path)
if (!identical(agg$run_id, PASTURE_RESULT_TAG) || !identical(simu$run_id, PASTURE_RESULT_TAG)) {
  stop("[p13b] Run ID mismatch between aggregated and SimU bundles.")
}

ep_lsk   <- standardize_spatial_keys(arrow::read_parquet(eurostat_priors_lsk_pq_path))
ep_milk  <- standardize_spatial_keys(arrow::read_parquet(eurostat_priors_milk_pq_path))
ep_mfa   <- standardize_spatial_keys(arrow::read_parquet(eurostat_priors_mfa_pq_path))
epic_ref <- standardize_spatial_keys(arrow::read_parquet(epic_grass_ref_pq_path))

safe_cor <- function(x, y, method = "pearson") {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 2L || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  stats::cor(x[ok], y[ok], method = method)
}
pontius_alloc_pp <- function(s_mod, s_obs) {
  100 * 0.5 * sum(abs(s_mod - s_obs), na.rm = TRUE)
}

cell_all    <- as.data.table(agg$cell_all)
nuts2_all   <- as.data.table(agg$nuts2_all)[substr(nuts2_id, 1L, 2L) == nuts0_id]
species_all <- as.data.table(agg$species_all)
country_all <- as.data.table(agg$country_all)
reg_years   <- unique(country_all[, .(nuts0_id, year)])

n2_space <- cell_all[substr(nuts2_id, 1L, 2L) == nuts0_id, .(
  area_ha     = sum(area_ha),
  forage_dm_t = sum(forage_dm_t),
  lsu_biophys = sum(lsu_total)
), by = .(nuts0_id, year, nuts2_id)]
n2_space[, `:=`(
  area_share_nat   = area_ha / sum(area_ha),
  forage_share_nat = forage_dm_t / sum(forage_dm_t)
), by = .(nuts0_id, year)]

sp_nat <- species_all[, .(
  nuts0_id, year, species, heads_nat = heads_alloc, lsu_nat = lsu_alloc,
  lsu_per_head = fifelse(heads_alloc > 0, lsu_alloc / heads_alloc, NA_real_)
)]
n2_base <- merge(n2_space, sp_nat, by = c("nuts0_id", "year"), allow.cartesian = TRUE)
n2_base[, `:=`(
  heads_base_area   = heads_nat * area_share_nat,
  heads_base_forage = heads_nat * forage_share_nat
)]

ep_lsk_sub <- merge(ep_lsk, reg_years, by = c("nuts0_id", "year"), all = FALSE)[!is.na(heads_fss)]

cmp_lsk <- merge(
  ep_lsk_sub[, .(nuts0_id, year, nuts2_id, species, fss_wave, year_gap, heads_fss)],
  nuts2_all[, .(nuts0_id, year, nuts2_id, species, heads_ipf = heads, lsu_ipf = lsu)],
  by = c("nuts0_id", "year", "nuts2_id", "species"), all.x = TRUE
)
cmp_lsk <- merge(
  cmp_lsk,
  n2_base[, .(nuts0_id, year, nuts2_id, species, heads_base_area, heads_base_forage, lsu_per_head)],
  by = c("nuts0_id", "year", "nuts2_id", "species"), all.x = TRUE
)
for (col in c("heads_ipf", "lsu_ipf", "heads_base_area", "heads_base_forage")) {
  cmp_lsk[is.na(get(col)), (col) := 0]
}
cmp_lsk[, `:=`(
  obs_share         = if (sum(heads_fss) > 0) heads_fss / sum(heads_fss) else rep(0, .N),
  ipf_share         = if (sum(heads_ipf) > 0) heads_ipf / sum(heads_ipf) else rep(0, .N),
  base_area_share   = if (sum(heads_base_area) > 0) heads_base_area / sum(heads_base_area) else rep(0, .N),
  base_forage_share = if (sum(heads_base_forage) > 0) heads_base_forage / sum(heads_base_forage) else rep(0, .N)
), by = .(nuts0_id, year, species)]

perf_lsk_ctry_sp <- cmp_lsk[, .(
  n_nuts2                = .N,
  fss_wave               = fss_wave[1L],
  r_heads_ipf            = safe_cor(heads_ipf, heads_fss),
  r2_heads_ipf           = safe_cor(heads_ipf, heads_fss)^2,
  r_heads_base_area      = safe_cor(heads_base_area, heads_fss),
  r_heads_base_forage    = safe_cor(heads_base_forage, heads_fss),
  rmse_k_ipf             = sqrt(mean((heads_ipf - heads_fss)^2)) / 1e3,
  rmse_k_base_area       = sqrt(mean((heads_base_area - heads_fss)^2)) / 1e3,
  rmse_k_base_forage     = sqrt(mean((heads_base_forage - heads_fss)^2)) / 1e3,
  alloc_disagr_pp_ipf    = pontius_alloc_pp(ipf_share, obs_share),
  alloc_disagr_pp_area   = pontius_alloc_pp(base_area_share, obs_share),
  alloc_disagr_pp_forage = pontius_alloc_pp(base_forage_share, obs_share)
), by = .(nuts0_id, year, species)]

perf_lsk_sp <- cmp_lsk[, .(
  n_nuts2                     = .N,
  n_countries                 = uniqueN(nuts0_id),
  r_heads_ipf                 = safe_cor(heads_ipf, heads_fss),
  r2_heads_ipf                = safe_cor(heads_ipf, heads_fss)^2,
  r2_heads_base_area          = safe_cor(heads_base_area, heads_fss)^2,
  r2_heads_base_forage        = safe_cor(heads_base_forage, heads_fss)^2,
  r2_share_ipf                = safe_cor(ipf_share, obs_share)^2,
  r2_share_base_area          = safe_cor(base_area_share, obs_share)^2,
  r2_share_base_forage        = safe_cor(base_forage_share, obs_share)^2,
  spearman_share_ipf          = safe_cor(ipf_share, obs_share, method = "spearman"),
  rmse_k_ipf                  = sqrt(mean((heads_ipf - heads_fss)^2)) / 1e3,
  rmse_k_base_area            = sqrt(mean((heads_base_area - heads_fss)^2)) / 1e3,
  rmse_k_base_forage          = sqrt(mean((heads_base_forage - heads_fss)^2)) / 1e3,
  mae_share_pp_ipf            = 100 * mean(abs(ipf_share - obs_share)),
  mae_share_pp_forage         = 100 * mean(abs(base_forage_share - obs_share)),
  mean_alloc_disagr_pp_ipf    = mean(perf_lsk_ctry_sp[species == .BY$species]$alloc_disagr_pp_ipf, na.rm = TRUE),
  mean_alloc_disagr_pp_area   = mean(perf_lsk_ctry_sp[species == .BY$species]$alloc_disagr_pp_area, na.rm = TRUE),
  mean_alloc_disagr_pp_forage = mean(perf_lsk_ctry_sp[species == .BY$species]$alloc_disagr_pp_forage, na.rm = TRUE)
), by = species]

n2_comp <- cmp_lsk[, .(
  obs_lsu_tot = sum(heads_fss * lsu_per_head, na.rm = TRUE),
  ipf_lsu_tot = sum(lsu_ipf, na.rm = TRUE),
  soft_comp_agree_ipf = {
    s_o <- (heads_fss * lsu_per_head) / max(1e-12, sum(heads_fss * lsu_per_head, na.rm = TRUE))
    s_m <- lsu_ipf / max(1e-12, sum(lsu_ipf, na.rm = TRUE))
    sum(pmin(s_o, s_m))
  }
), by = .(nuts0_id, year, nuts2_id)]

n2_cap <- merge(n2_comp, n2_space[, .(nuts0_id, year, nuts2_id, area_ha)], by = c("nuts0_id", "year", "nuts2_id"), all.x = TRUE)
n2_cap[is.na(area_ha), area_ha := 0]
n2_cap[, `:=`(
  obs_lsu_share  = { s <- sum(obs_lsu_tot, na.rm = TRUE); if (is.finite(s) && s > 0) obs_lsu_tot / s else rep(0, .N) },
  epic_lsu_share = { s <- sum(ipf_lsu_tot, na.rm = TRUE); if (is.finite(s) && s > 0) ipf_lsu_tot / s else rep(0, .N) },
  area_lsu_share = { s <- sum(area_ha, na.rm = TRUE);     if (is.finite(s) && s > 0) area_ha / s else rep(0, .N) }
), by = .(nuts0_id, year)]

perf_nuts2_lsu <- n2_cap[, .(
  n_nuts2              = .N,
  pearson_r_lsu        = safe_cor(ipf_lsu_tot, obs_lsu_tot),
  r2_lsu               = safe_cor(ipf_lsu_tot, obs_lsu_tot)^2,
  spearman_rho_lsu     = safe_cor(ipf_lsu_tot, obs_lsu_tot, method = "spearman"),
  mae_share_pp_epic    = 100 * mean(abs(epic_lsu_share - obs_lsu_share)),
  mae_share_pp_area    = 100 * mean(abs(area_lsu_share - obs_lsu_share)),
  alloc_disagr_pp_epic = pontius_alloc_pp(epic_lsu_share, obs_lsu_share),
  alloc_disagr_pp_area = pontius_alloc_pp(area_lsu_share, obs_lsu_share),
  mean_soft_comp_agree = mean(soft_comp_agree_ipf, na.rm = TRUE),
  mod_to_fss_lsu_ratio = sum(ipf_lsu_tot) / sum(obs_lsu_tot)
), by = .(nuts0_id, year)]
perf_nuts2_lsu <- merge(
  perf_nuts2_lsu,
  country_all[, .(nuts0_id, year, prior_kl_div)],
  by = c("nuts0_id", "year"), all.x = TRUE
)

ep_milk_sub <- merge(ep_milk[!is.na(milk_cow_t_eurostat)], reg_years, by = c("nuts0_id", "year"), all = FALSE)
dairy_nat   <- species_all[species == "dairy_cattle", .(nuts0_id, year, milk_nat_t = milk_t_alloc)]
milk_mod    <- nuts2_all[species == "dairy_cattle", .(nuts0_id, year, nuts2_id, milk_mod_t = milk_t)]
cmp_milk    <- merge(ep_milk_sub[, .(nuts0_id, year, nuts2_id, milk_cow_t_eurostat)], milk_mod, by = c("nuts0_id", "year", "nuts2_id"), all.x = TRUE)
cmp_milk    <- merge(cmp_milk, n2_space[, .(nuts0_id, year, nuts2_id, area_share_nat, forage_share_nat)], by = c("nuts0_id", "year", "nuts2_id"), all.x = TRUE)
cmp_milk    <- merge(cmp_milk, dairy_nat, by = c("nuts0_id", "year"), all.x = TRUE)
cmp_milk[is.na(milk_mod_t), milk_mod_t := 0]
cmp_milk[, `:=`(
  milk_base_area_t   = fifelse(is.na(milk_nat_t) | is.na(area_share_nat), 0, milk_nat_t * area_share_nat),
  milk_base_forage_t = fifelse(is.na(milk_nat_t) | is.na(forage_share_nat), 0, milk_nat_t * forage_share_nat)
)]
cmp_milk[, `:=`(
  obs_share         = { s <- sum(milk_cow_t_eurostat, na.rm = TRUE); if (is.finite(s) && s > 0) milk_cow_t_eurostat / s else rep(0, .N) },
  mod_share         = { s <- sum(milk_mod_t, na.rm = TRUE);          if (is.finite(s) && s > 0) milk_mod_t / s else rep(0, .N) },
  base_forage_share = { s <- sum(milk_base_forage_t, na.rm = TRUE);  if (is.finite(s) && s > 0) milk_base_forage_t / s else rep(0, .N) }
), by = .(nuts0_id, year)]

perf_milk <- cmp_milk[, .(
  n_nuts2                = .N,
  pearson_r              = safe_cor(milk_mod_t, milk_cow_t_eurostat),
  r2                     = safe_cor(milk_mod_t, milk_cow_t_eurostat)^2,
  spearman_rho           = safe_cor(milk_mod_t, milk_cow_t_eurostat, method = "spearman"),
  rmse_kt                = sqrt(mean((milk_mod_t - milk_cow_t_eurostat)^2)) / 1e3,
  mae_kt                 = mean(abs(milk_mod_t - milk_cow_t_eurostat)) / 1e3,
  mae_share_pp           = 100 * mean(abs(mod_share - obs_share)),
  alloc_disagr_pp        = pontius_alloc_pp(mod_share, obs_share),
  r2_base_forage         = safe_cor(milk_base_forage_t, milk_cow_t_eurostat)^2,
  rmse_kt_base_forage    = sqrt(mean((milk_base_forage_t - milk_cow_t_eurostat)^2)) / 1e3,
  alloc_disagr_pp_forage = pontius_alloc_pp(base_forage_share, obs_share),
  mod_to_eurostat_ratio  = sum(milk_mod_t) / sum(milk_cow_t_eurostat)
), by = .(nuts0_id, year)]

simu_tot <- as.data.table(simu$simu_total)
cmp_simu <- merge(
  simu_tot[, .(nuts0_id, year, simu_id, lum_area_ha = area_ha, lum_forage_t = forage_dm_t, lum_yldf = yldf_t_dm_ha)],
  epic_ref[, .(simu_id, epic_managed_grass_ha, epic_total_grass_ha, yldf_ref_t_dm_ha, forage_dm_ref_t)],
  by = "simu_id", all.x = TRUE
)
perf_simu <- cmp_simu[, .(
  n_simuid               = .N,
  n_matched_epic_ref     = sum(!is.na(epic_managed_grass_ha)),
  r_area_vs_epic_mgt     = safe_cor(lum_area_ha, epic_managed_grass_ha),
  r2_area_vs_epic_mgt    = safe_cor(lum_area_ha, epic_managed_grass_ha)^2,
  mae_area_ha            = mean(abs(lum_area_ha - epic_managed_grass_ha), na.rm = TRUE),
  area_ratio_vs_epic_mgt = sum(lum_area_ha) / sum(epic_managed_grass_ha, na.rm = TRUE),
  r_forage_vs_epic_ref   = safe_cor(lum_forage_t, forage_dm_ref_t),
  r2_forage_vs_epic_ref  = safe_cor(lum_forage_t, forage_dm_ref_t)^2,
  r_yldf_vs_epic_ref     = safe_cor(lum_yldf, yldf_ref_t_dm_ha),
  r2_yldf_vs_epic_ref    = safe_cor(lum_yldf, yldf_ref_t_dm_ha)^2
), by = .(nuts0_id, year)]

perf_mfa <- country_all[, .(
  nuts0_id, country_label, year,
  gamma_total_t_dm_lsu  = grazing_feed_coef_t_dm_lsu,
  gamma_direct_t_dm_lsu = direct_grazing_coef_t_lsu,
  mfa_grazed_per_lsu    = mfa_grazed_per_lsu,
  direct_to_mfa_ratio   = fifelse(!is.na(mfa_grazed_per_lsu) & mfa_grazed_per_lsu > 0, direct_grazing_coef_t_lsu / mfa_grazed_per_lsu, NA_real_),
  total_to_mfa_ratio    = fifelse(!is.na(mfa_grazed_per_lsu) & mfa_grazed_per_lsu > 0, grazing_feed_coef_t_dm_lsu / mfa_grazed_per_lsu, NA_real_),
  direct_forage_share   = direct_pasture_forage_dm_t / forage_dm_t
)]

perf_unfccc_sp <- species_all[, .(
  nuts0_id, year, species,
  ch4_ent_tier1_kt  = ch4_enteric_fao_t / 1e3,
  ch4_ent_unfccc_kt = ch4_enteric_unfccc_t / 1e3,
  ent_rel_diff_pct  = 100 * (ch4_enteric_fao_t - ch4_enteric_unfccc_t) / ch4_enteric_unfccc_t,
  ch4_man_tier1_kt  = ch4_manure_mgt_fao_t / 1e3,
  ch4_man_unfccc_kt = ch4_manure_mgt_unfccc_t / 1e3,
  man_rel_diff_pct  = 100 * (ch4_manure_mgt_fao_t - ch4_manure_mgt_unfccc_t) / ch4_manure_mgt_unfccc_t
)]

perf_unfccc_ctry <- perf_unfccc_sp[, .(
  ch4_ent_tier1_kt   = sum(ch4_ent_tier1_kt, na.rm = TRUE),
  ch4_ent_unfccc_kt  = sum(ch4_ent_unfccc_kt, na.rm = TRUE),
  ent_rel_diff_pct   = 100 * (sum(ch4_ent_tier1_kt, na.rm = TRUE) - sum(ch4_ent_unfccc_kt, na.rm = TRUE)) / sum(ch4_ent_unfccc_kt, na.rm = TRUE),
  ch4_man_tier1_kt   = sum(ch4_man_tier1_kt, na.rm = TRUE),
  ch4_man_unfccc_kt  = sum(ch4_man_unfccc_kt, na.rm = TRUE),
  man_rel_diff_pct   = 100 * (sum(ch4_man_tier1_kt, na.rm = TRUE) - sum(ch4_man_unfccc_kt, na.rm = TRUE)) / sum(ch4_man_unfccc_kt, na.rm = TRUE),
  r_sp_ch4_ent       = safe_cor(ch4_ent_tier1_kt, ch4_ent_unfccc_kt),
  rmse_sp_ch4_ent_kt = sqrt(mean((ch4_ent_tier1_kt - ch4_ent_unfccc_kt)^2, na.rm = TRUE))
), by = .(nuts0_id, year)]

out_tables <- list(
  performance_nuts2_livestock_by_species = perf_lsk_sp,
  performance_nuts2_total_lsu            = perf_nuts2_lsu,
  performance_nuts2_milk                 = perf_milk,
  performance_simu_epic_benchmark        = perf_simu,
  performance_forage_mfa_benchmark       = perf_mfa,
  performance_ghg_unfccc_benchmark       = perf_unfccc_ctry
)
for (nm in names(out_tables)) {
  fwrite(out_tables[[nm]], file.path(rep_dir, paste0(nm, ".csv")))
  pq_p <- file.path(rep_dir, paste0(nm, ".parquet"))
  save_parquet_atomic(out_tables[[nm]], pq_p)
  write_output_sidecar(
    data_path     = pq_p,
    product_name  = nm,
    run_id        = PASTURE_RESULT_TAG,
    year          = paste(sort(unique(country_all$year)), collapse = ","),
    domain        = "pasture",
    manifest_path = manifest_rel
  )
}

perf_bundle <- list(
  run_id            = PASTURE_RESULT_TAG,
  lsk_by_species    = perf_lsk_sp,
  lsk_by_ctry_sp    = perf_lsk_ctry_sp,
  lsk_scatter_df    = cmp_lsk[, .(nuts0_id, year, nuts2_id, species, heads_fss, heads_ipf, heads_base_area, heads_base_forage)],
  nuts2_total_lsu   = perf_nuts2_lsu,
  nuts2_milk        = perf_milk,
  milk_scatter_df   = cmp_milk[, .(nuts0_id, year, nuts2_id, milk_cow_t_eurostat, milk_mod_t, milk_base_forage_t)],
  simu_benchmark    = perf_simu,
  simu_scatter_df   = cmp_simu[, .(nuts0_id, year, simu_id, lum_area_ha, epic_managed_grass_ha, lum_forage_t, forage_dm_ref_t)],
  mfa_benchmark     = perf_mfa,
  unfccc_by_species = perf_unfccc_sp,
  unfccc_by_country = perf_unfccc_ctry
)
save_rds_atomic(perf_bundle, file.path(rep_dir, "pasture_performance_summary.rds"))

message("  [p13b] Saved 5 non-self-contained external & sub-national performance benchmarks into ", rep_dir)
