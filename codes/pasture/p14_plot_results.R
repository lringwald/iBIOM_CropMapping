##### PASTURE p14: verification plots into output/<PASTURE_RESULT_TAG>/plot/

library(data.table)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

out_base_p14 <- file.path(get_output_dir(), PASTURE_RESULT_TAG)
agg_path  <- file.path(out_base_p14, "aggregated", sprintf("%s_pasture_aggregated.rds", PASTURE_RESULT_TAG))
perf_path <- file.path(out_base_p14, "report", "pasture_performance_summary.rds")
agg <- if (exists("agg_bundle", inherits = TRUE) && identical(agg_bundle$run_id, PASTURE_RESULT_TAG)) {
  agg_bundle
} else if (file.exists(agg_path)) {
  readRDS(agg_path)
} else {
  list(
    run_id = PASTURE_RESULT_TAG,
    country_all = data.table::as.data.table(arrow::read_parquet(file.path(out_base_p14, "aggregated", sprintf("%s_pasture_country_summary.parquet", PASTURE_RESULT_TAG))))
  )
}
if (!identical(agg$run_id, PASTURE_RESULT_TAG)) stop("[p14] Run ID mismatch.")

plot_dir <- file.path(out_base_p14, "plot")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

ctry <- as_tibble(agg$country_all)
lum_rng_p14 <- if (exists("lum_grass_map", inherits = TRUE) && length(lum_grass_map) > 0L) paste(range(lum_grass_map), collapse = "-") else "15-25"
lbl_tot_p14 <- sprintf("Total gamma_c (LUM %s / LSU)", lum_rng_p14)

coef_df <- ctry %>%
  select(
    nuts0_id, year,
    !!lbl_tot_p14                       := grazing_feed_coef_t_dm_lsu,
    `Direct Pasture gamma_c (grazed)`    = direct_grazing_coef_t_lsu,
    `Eurostat EW-MFA MF1222 / LSU`       = mfa_grazed_per_lsu
  ) %>%
  pivot_longer(-c(nuts0_id, year), names_to = "metric", values_to = "t_dm_lsu")

p_coef <- ggplot(coef_df, aes(x = nuts0_id, y = t_dm_lsu, fill = metric)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  labs(
    title = sprintf("Endogenous grazing feed coefficients vs Eurostat EW-MFA MF1222 (%s)", PASTURE_RESULT_TAG),
    subtitle = "National spatial carrying-capacity proxy (LSU a pixel can sustain), not a comprehensive feed parameter",
    x = "Country", y = "t DM / LSU / yr", fill = NULL
  ) +
  theme_bw() +
  theme(legend.position = "bottom")
if (dplyr::n_distinct(ctry$year) > 1L) {
  p_coef <- p_coef + facet_wrap(~ year, scales = "free_y")
}

ggsave_atomic(file.path(plot_dir, "grazing_feed_coef_and_mfa.png"), p_coef, width = 9.5, height = 5, dpi = 220, bg = "white")

perf <- if (exists("perf_bundle", inherits = TRUE) && identical(perf_bundle$run_id, PASTURE_RESULT_TAG)) {
  perf_bundle
} else if (file.exists(perf_path)) {
  readRDS(perf_path)
} else {
  warning(sprintf("[p14] Performance summary not found (%s); skipping pasture_independent_performance.png.", perf_path))
  NULL
}
if (!is.null(perf)) {
  if (!identical(perf$run_id, PASTURE_RESULT_TAG)) stop("[p14] Performance bundle run_id mismatch.")

  lsk_long <- perf$lsk_scatter_df %>%
    as_tibble() %>%
    filter(heads_fss > 0) %>%
    select(nuts0_id, species, heads_fss, `Downscaled (2D IPF + FSS Prior)` = heads_ipf, `Baseline (Biophysical Forage Only)` = heads_base_forage) %>%
    pivot_longer(-c(nuts0_id, species, heads_fss), names_to = "Model", values_to = "heads_pred") %>%
    filter(heads_pred > 0)

  pa <- ggplot(
    lsk_long,
    if (dplyr::n_distinct(lsk_long$nuts0_id) <= 6L) {
      aes(x = heads_fss / 1e3, y = heads_pred / 1e3, colour = Model, shape = nuts0_id)
    } else {
      aes(x = heads_fss / 1e3, y = heads_pred / 1e3, colour = Model)
    }
  ) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey35") +
    geom_point(alpha = 0.8, size = 2.2) +
    scale_x_log10(labels = scales::comma) +
    scale_y_log10(labels = scales::comma) +
    facet_wrap(~ species, scales = "free") +
    labs(title = "A. NUTS2 Heads vs Eurostat FSS (ef_lsk_*)", x = "Eurostat FSS (k heads)", y = "Predicted (k heads)", colour = NULL, shape = "Country") +
    theme_bw(base_size = 9.5) + theme(legend.position = "bottom")

  mk_df <- perf$milk_scatter_df %>% as_tibble() %>% filter(milk_cow_t_eurostat > 0, milk_mod_t > 0)
  pb <- ggplot(mk_df, aes(x = milk_cow_t_eurostat / 1e3, y = milk_mod_t / 1e3, colour = nuts0_id)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey35") +
    geom_point(size = 2.4, alpha = 0.85) +
    labs(title = "B. NUTS2 Cow Milk vs Eurostat (agr_r_milkpr)", x = "Eurostat agr_r_milkpr (kt)", y = "Downscaled Milk (kt)", colour = "Country") +
    theme_bw(base_size = 9.5) + theme(legend.position = "bottom")

  sm_df <- perf$simu_scatter_df %>% as_tibble() %>% filter(!is.na(epic_managed_grass_ha))
  if (nrow(sm_df) > 8000L) {
    set.seed(42)
    sm_df <- slice_sample(sm_df, n = 8000L)
  }
  pc <- ggplot(sm_df, aes(x = epic_managed_grass_ha + 1, y = lum_area_ha + 1, colour = nuts0_id)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey35") +
    geom_point(alpha = 0.25, size = 0.9) +
    scale_x_log10(labels = scales::comma) + scale_y_log10(labels = scales::comma) +
    labs(title = "C. simu_id Pasture Area vs EPIC Reference Table", x = "EPIC GRS_LUM_AreaHa X15..25 (ha + 1)", y = "Hosted LUM COG 15..25 (ha + 1)", colour = "Country") +
    theme_bw(base_size = 9.5) + theme(legend.position = "bottom")

  unf_df <- perf$unfccc_by_species %>% as_tibble() %>% filter(!is.na(ch4_ent_unfccc_kt))
  pd <- ggplot(
    unf_df,
    if (dplyr::n_distinct(unf_df$nuts0_id) <= 6L) {
      aes(x = ch4_ent_unfccc_kt, y = ch4_ent_tier1_kt, colour = species, shape = nuts0_id)
    } else {
      aes(x = ch4_ent_unfccc_kt, y = ch4_ent_tier1_kt, colour = species)
    }
  ) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey35") +
    geom_point(size = 2.8) +
    labs(title = "D. Enteric CH4: FAOSTAT Tier 1 vs UNFCCC NIR", x = "UNFCCC Inventory (kt CH4)", y = "Downscaled FAOSTAT Tier 1 (kt CH4)", colour = "Species", shape = "Country") +
    theme_bw(base_size = 9.5) + theme(legend.position = "bottom")

  p_perf <- (pa | pb) / (pc | pd) +
    plot_annotation(
      title = sprintf("Non-Self-Contained Performance Benchmarks — run %s", PASTURE_RESULT_TAG),
      theme = theme(plot.title = element_text(face = "bold", size = 12))
    )
  ggsave_atomic(file.path(plot_dir, "pasture_independent_performance.png"), p_perf, width = 13.5, height = 10, dpi = 220, bg = "white")
}

message("  [p14] Saved independent performance & benchmark plots to ", plot_dir)
