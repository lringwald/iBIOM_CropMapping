##### CODE 14: verification plots of area, production and irrigation vs targets

library(dplyr)
library(ggplot2)
library(patchwork)

out_base_14 <- file.path(get_output_dir(), RESULT_TAG)
agg_res <- if (exists("agg_res", inherits = TRUE) && is.list(agg_res) && identical(agg_res$run_id, RESULT_TAG)) {
  agg_res
} else {
  agg_path <- file.path(out_base_14, "aggregated", sprintf("%s_cropland_aggregated.rds", RESULT_TAG))
  if (file.exists(agg_path)) {
    readRDS(agg_path)
  } else {
    agg_dir_14 <- file.path(out_base_14, "aggregated")
    list(
      run_id       = RESULT_TAG,
      crop_summary = arrow::read_parquet(file.path(agg_dir_14, sprintf("%s_cropland_crop_summary.parquet", RESULT_TAG))),
      irri_summary = arrow::read_parquet(file.path(agg_dir_14, sprintf("%s_cropland_irri_summary.parquet", RESULT_TAG)))
    )
  }
}
if (!identical(agg_res$run_id, RESULT_TAG)) stop("[14_plot_results] Run ID mismatch in agg_res.")

cmp_df  <- dplyr::as_tibble(agg_res$crop_summary)
irri_df <- dplyr::as_tibble(agg_res$irri_summary) %>% dplyr::filter(crop_code != "OthAgr")

pct_ratio <- function(a, b) ifelse(b > 0, 100 * a / b, NA_real_)
multi_yr <- dplyr::n_distinct(cmp_df$year) > 1L

country_plot <- cmp_df %>%
  dplyr::group_by(nuts0_id, year) %>%
  dplyr::summarise(
    final_area  = sum(final_area_km2, na.rm = TRUE),
    target_area = sum(target_area_km2, na.rm = TRUE),
    pct         = pct_ratio(final_area, target_area),
    .groups     = "drop"
  ) %>%
  ggplot2::ggplot(ggplot2::aes(x = stats::reorder(nuts0_id, pct), y = pct)) +
  ggplot2::geom_col(fill = "steelblue") +
  ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
  ggplot2::labs(title = "Final area as % of target area by country", x = "Country", y = "% of target area") +
  ggplot2::theme_bw()
if (multi_yr) country_plot <- country_plot + ggplot2::facet_wrap(~ year)

crop_plot <- cmp_df %>%
  dplyr::group_by(crop_code, year) %>%
  dplyr::summarise(
    final_area  = sum(final_area_km2, na.rm = TRUE),
    target_area = sum(target_area_km2, na.rm = TRUE),
    pct         = pct_ratio(final_area, target_area),
    .groups     = "drop"
  ) %>%
  dplyr::filter(!is.na(pct)) %>%
  ggplot2::ggplot(ggplot2::aes(x = stats::reorder(crop_code, pct), y = pct)) +
  ggplot2::geom_col(fill = "darkgreen") +
  ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
  ggplot2::labs(title = "Final area as % of target area by crop", x = "Crop", y = "% of target area") +
  ggplot2::theme_bw() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
if (multi_yr) crop_plot <- crop_plot + ggplot2::facet_wrap(~ year)

country_plot_prod <- cmp_df %>%
  dplyr::group_by(nuts0_id, year) %>%
  dplyr::summarise(
    final_prod  = sum(final_prod_kt, na.rm = TRUE),
    target_prod = sum(target_prod_kt, na.rm = TRUE),
    pct         = pct_ratio(final_prod, target_prod),
    .groups     = "drop"
  ) %>%
  ggplot2::ggplot(ggplot2::aes(x = stats::reorder(nuts0_id, pct), y = pct)) +
  ggplot2::geom_col(fill = "steelblue") +
  ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
  ggplot2::labs(title = "Final production as % of target production by country", x = "Country", y = "% of target production") +
  ggplot2::theme_bw()
if (multi_yr) country_plot_prod <- country_plot_prod + ggplot2::facet_wrap(~ year)

crop_plot_prod <- cmp_df %>%
  dplyr::group_by(crop_code, year) %>%
  dplyr::summarise(
    final_prod  = sum(final_prod_kt, na.rm = TRUE),
    target_prod = sum(target_prod_kt, na.rm = TRUE),
    pct         = pct_ratio(final_prod, target_prod),
    .groups     = "drop"
  ) %>%
  dplyr::filter(!is.na(pct)) %>%
  ggplot2::ggplot(ggplot2::aes(x = stats::reorder(crop_code, pct), y = pct)) +
  ggplot2::geom_col(fill = "darkgreen") +
  ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
  ggplot2::labs(title = "Final production as % of target production by crop", x = "Crop", y = "% of target production") +
  ggplot2::theme_bw() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
if (multi_yr) crop_plot_prod <- crop_plot_prod + ggplot2::facet_wrap(~ year)

irri_pos <- irri_df %>% dplyr::filter(!is.na(target_irri_km2), target_irri_km2 > 0)
if (nrow(irri_pos) > 0L) {
  country_irri_target <- irri_pos %>%
    dplyr::group_by(nuts0_id, year) %>%
    dplyr::summarise(
      actual_irri = sum(actual_irri_km2, na.rm = TRUE),
      target_irri = sum(target_irri_km2, na.rm = TRUE),
      pct         = pct_ratio(actual_irri, target_irri),
      .groups     = "drop"
    ) %>%
    ggplot2::ggplot(ggplot2::aes(x = stats::reorder(nuts0_id, pct), y = pct)) +
    ggplot2::geom_col(fill = "steelblue") +
    ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
    ggplot2::labs(title = "Actual irrigation as % of target irrigation by country", x = "Country", y = "% of target irrigation") +
    ggplot2::theme_bw()
  if (multi_yr) country_irri_target <- country_irri_target + ggplot2::facet_wrap(~ year)

  crop_irri_target <- irri_pos %>%
    dplyr::group_by(crop_code, year) %>%
    dplyr::summarise(
      actual_irri = sum(actual_irri_km2, na.rm = TRUE),
      target_irri = sum(target_irri_km2, na.rm = TRUE),
      pct         = pct_ratio(actual_irri, target_irri),
      .groups     = "drop"
    ) %>%
    ggplot2::ggplot(ggplot2::aes(x = stats::reorder(crop_code, pct), y = pct)) +
    ggplot2::geom_col(fill = "darkgreen") +
    ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
    ggplot2::labs(title = "Actual irrigation as % of target irrigation by crop", x = "Crop", y = "% of target irrigation") +
    ggplot2::theme_bw() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
  if (multi_yr) crop_irri_target <- crop_irri_target + ggplot2::facet_wrap(~ year)

  combined_plot <- (country_plot | crop_plot) /
    (country_plot_prod | crop_plot_prod) /
    (country_irri_target | crop_irri_target)
} else {
  combined_plot <- (country_plot | crop_plot) /
    (country_plot_prod | crop_plot_prod)
}

plot_dir <- file.path(out_base_14, "plot")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
out_png <- file.path(plot_dir, "cropland_target_comparison.png")

ggsave_atomic(
  filename = out_png,
  plot     = combined_plot,
  width    = 3840,
  height   = 2160,
  units    = "px",
  dpi      = 300
)
message("  [14_plot_results] Saved target comparison plot to ", out_png)
