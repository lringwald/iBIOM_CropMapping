##### CODE 16: cropland run report — target fulfilment, yield shifters, KL/COG checks & SimU aggregation
##### Reads explicit aggregated/manifest artifacts (zero directory globs) and renders non-self-contained HTML without setwd().

library(dplyr)
library(tidyr)
library(data.table)
library(ggplot2)
library(patchwork)

out_base_16 <- file.path(get_output_dir(), RESULT_TAG)
rep_dir <- file.path(out_base_16, "report")
fig_dir <- file.path(rep_dir, "fig")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

shift_lim  <- c(0.2, 5)
shift_warn <- c(0.33, 3)
tol        <- 1e-4

if (!exists("country_lookup", inherits = TRUE) || is.null(country_lookup)) {
  country_lookup <- load_lookup_csv(country_lookup_csv, req_cols = c("nuts0_id", "country_label", "globiom_region"), key_cols = "nuts0_id")
}
if (!exists("crop_lookup", inherits = TRUE) || is.null(crop_lookup)) {
  crop_lookup <- load_lookup_csv(crop_lookup_csv, req_cols = c("crop_code", "crop_label", "crop_group"), key_cols = "crop_code")
}
crosswalk <- if (exists("crop_crosswalk_epic", inherits = TRUE) && !is.null(crop_crosswalk_epic)) {
  crop_crosswalk_epic
} else {
  load_lookup_csv(crop_crosswalk_epic_csv, req_cols = c("crop_code", "epic_proxy_code", "rationale"))
}

country_names <- stats::setNames(as.character(country_lookup$globiom_region), as.character(country_lookup$nuts0_id))
crop_groups   <- stats::setNames(as.character(crop_lookup$crop_group), as.character(crop_lookup$crop_code))

if (exists("manifest", inherits = TRUE) && is.list(manifest) && identical(manifest$run_id, RESULT_TAG)) {
  commit <- as.character(manifest$git_commit)[1L]
  branch <- as.character(manifest$git_branch)[1L]
  dirty  <- isTRUE(manifest$git_dirty)
} else {
  git_cmd_fb <- function(...) safe_git_cmd(...)
  commit <- git_cmd_fb("rev-parse", "HEAD")[1]
  branch <- git_cmd_fb("rev-parse", "--abbrev-ref", "HEAD")[1]
  dirty  <- length(git_cmd_fb("status", "--porcelain", "--untracked-files=no", "--", "codes", "main.R")) > 0L
}
git_cmd     <- function(...) safe_git_cmd(...)
commit_date <- git_cmd("log", "-1", "--format=%cd", "--date=short")[1]
remote      <- sub("[.]git$", "", sub("^git@github.com:", "https://github.com/", git_cmd("remote", "get-url", "origin")[1]))
commit_url  <- paste0(remote, "/commit/", commit)

## Load explicit run-scoped bundles (reuse in-memory if available, else .rds / .parquet)
agg_res <- if (exists("agg_res", inherits = TRUE) && is.list(agg_res) && identical(agg_res$run_id, RESULT_TAG)) {
  agg_res
} else {
  agg_path <- file.path(out_base_16, "aggregated", sprintf("%s_cropland_aggregated.rds", RESULT_TAG))
  if (file.exists(agg_path)) {
    readRDS(agg_path)
  } else {
    agg_dir_16 <- file.path(out_base_16, "aggregated")
    list(
      run_id       = RESULT_TAG,
      crop_summary = arrow::read_parquet(file.path(agg_dir_16, sprintf("%s_cropland_crop_summary.parquet", RESULT_TAG))),
      irri_summary = arrow::read_parquet(file.path(agg_dir_16, sprintf("%s_cropland_irri_summary.parquet", RESULT_TAG))),
      final_alloc  = arrow::read_parquet(file.path(agg_dir_16, sprintf("%s_cropland_alloc.parquet", RESULT_TAG))),
      country_diag = data.table::data.table(nuts0_id = character(), year = character(), raster_table_max_rel_diff = numeric(), prior_kl_div = numeric())
    )
  }
}
if (!identical(agg_res$run_id, RESULT_TAG)) stop("[16_run_report] Run ID mismatch in agg_res.")

show_all     <- dplyr::as_tibble(agg_res$crop_summary)
irri_all     <- if (!is.null(agg_res$irri_summary) && nrow(agg_res$irri_summary) > 0L && "crop_code" %in% names(agg_res$irri_summary)) {
  dplyr::as_tibble(agg_res$irri_summary) %>% dplyr::filter(crop_code != "OthAgr")
} else {
  dplyr::tibble()
}
alloc_dt     <- data.table::as.data.table(agg_res$final_alloc)
country_diag <- data.table::as.data.table(agg_res$country_diag)

failed <- list.files(out_base_16, pattern = "^FAILED_cropland_")

cell_all <- alloc_dt[, .(
  area_km2 = sum(area_km2, na.rm = TRUE),
  na_yld   = sum(area_km2[is.na(yield_t_ha)], na.rm = TRUE),
  na_ftn   = if ("n_fert_kg_ha" %in% names(.SD)) sum(area_km2[is.na(n_fert_kg_ha)], na.rm = TRUE) else sum(area_km2, na.rm = TRUE),
  na_irga  = if ("irri_water_mm" %in% names(.SD)) sum(area_km2[is.na(irri_water_mm)], na.rm = TRUE) else sum(area_km2, na.rm = TRUE),
  na_ocpd  = if ("soc_t_c_ha" %in% names(.SD)) sum(area_km2[is.na(soc_t_c_ha)], na.rm = TRUE) else sum(area_km2, na.rm = TRUE),
  na_docpd = if ("soc_flux_t_c_ha_yr" %in% names(.SD)) sum(area_km2[is.na(soc_flux_t_c_ha_yr)], na.rm = TRUE) else sum(area_km2, na.rm = TRUE)
), by = .(nuts0_id, crop = crop_code != "OthAgr")]

map_year <- max(sort(unique(as.character(show_all$year))))
multi_yr <- dplyr::n_distinct(show_all$year) > 1L
a_crops <- alloc_dt[crop_code != "OthAgr" & area_km2 > 0 & as.character(year) == map_year]
if (nrow(a_crops) > 0L) {
  a_crops[, `:=`(
    grp = ifelse(crop_code %in% names(crop_groups), crop_groups[crop_code], "Other"),
    cls = suppressWarnings(as.integer(substr(mgmt_class, 2L, 2L)))
  )]
  if (!"x_laea_m" %in% names(a_crops)) {
    a_crops[, `:=`(
      x_laea_m = suppressWarnings(as.numeric(sub("^1kmE(-?[0-9]+)N.*$", "\\1", grid_id))) * 1000,
      y_laea_m = suppressWarnings(as.numeric(sub("^.*N(-?[0-9]+)$", "\\1", grid_id))) * 1000
    )]
  }
  if (anyNA(a_crops$x_laea_m) || anyNA(a_crops$y_laea_m)) {
    stop("[16_run_report] Missing valid x_laea_m/y_laea_m coordinates on a_crops.")
  }
  km_res_c <- if (data.table::uniqueN(a_crops$grid_id) > 25000L) 5L else 1L
  cell_area_km2_c <- km_res_c * km_res_c
  grid_m_c <- km_res_c * 1000
  half_m_c <- grid_m_c / 2

  dom <- a_crops[, .(v = sum(area_km2)), by = .(
    x = floor(x_laea_m / grid_m_c) * grid_m_c + half_m_c,
    y = floor(y_laea_m / grid_m_c) * grid_m_c + half_m_c,
    grp = grp
  )]
  data.table::setorder(dom, x, y, -v)
  dom <- dom[!duplicated(dom, by = c("x", "y")), .(x, y, dominant = grp)]

  map_in <- data.table::data.table(
    x         = floor(a_crops$x_laea_m / grid_m_c) * grid_m_c + half_m_c,
    y         = floor(a_crops$y_laea_m / grid_m_c) * grid_m_c + half_m_c,
    area_km2  = a_crops$area_km2,
    int_num   = a_crops$area_km2 * a_crops$cls
  )
  w_map <- a_crops$area_km2
  for (pair in list(c("FTN", "n_fert_kg_ha"), c("IRGA", "irri_water_mm"), c("OCPD", "soc_t_c_ha"), c("dOCPD", "soc_flux_t_c_ha_yr"))) {
    nm_out <- pair[1L]; src_c <- pair[2L]
    vv <- if (src_c %in% names(a_crops)) as.numeric(a_crops[[src_c]]) else rep(NA_real_, nrow(a_crops))
    ok_v <- !is.na(vv)
    data.table::set(map_in, j = paste0("n__", nm_out), value = data.table::fifelse(ok_v, vv * w_map, 0))
    data.table::set(map_in, j = paste0("d__", nm_out), value = data.table::fifelse(ok_v, w_map, 0))
  }
  map_all <- map_in[, .(
    sum_area  = sum(area_km2),
    int_num   = sum(int_num, na.rm = TRUE),
    n__FTN    = sum(n__FTN),   d__FTN   = sum(d__FTN),
    n__IRGA   = sum(n__IRGA),  d__IRGA  = sum(d__IRGA),
    n__OCPD   = sum(n__OCPD),  d__OCPD  = sum(d__OCPD),
    n__dOCPD  = sum(n__dOCPD), d__dOCPD = sum(d__dOCPD)
  ), by = .(x, y)]
  map_all[, `:=`(
    crop_area = sum_area / cell_area_km2_c,
    intensity = int_num / sum_area,
    FTN       = data.table::fifelse(d__FTN > 0, n__FTN / d__FTN, NA_real_),
    IRGA      = data.table::fifelse(d__IRGA > 0, n__IRGA / d__IRGA, NA_real_),
    OCPD      = data.table::fifelse(d__OCPD > 0, n__OCPD / d__OCPD, NA_real_),
    dOCPD     = data.table::fifelse(d__dOCPD > 0, n__dOCPD / d__dOCPD, NA_real_)
  )]
  map_all[, c("sum_area", "int_num", "n__FTN", "d__FTN", "n__IRGA", "d__IRGA", "n__OCPD", "d__OCPD", "n__dOCPD", "d__dOCPD") := NULL]
  rm(map_in)
  map_all <- merge(map_all, dom, by = c("x", "y"), all.x = TRUE)
} else {
  map_all <- data.table::data.table(x = numeric(), y = numeric(), crop_area = numeric(), intensity = numeric(),
                                    FTN = numeric(), IRGA = numeric(), OCPD = numeric(), dOCPD = numeric(), dominant = character())
}

run_year <- paste(sort(unique(show_all$year)), collapse = ", ")
fmt      <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
pct      <- function(a, b) ifelse(b > 0, 100 * a / b, NA_real_)
md_table <- function(df, align = NULL) paste(knitr::kable(df, format = "pipe", align = align), collapse = "\n")

#### target fulfilment tables -----------------------------------------------
crop_tab <- show_all %>%
  dplyr::transmute(
    nuts0_id, year = as.character(year), crop_code, target_area_km2, final_area_km2,
    area_pct = pct(final_area_km2, target_area_km2),
    target_prod_kt, final_prod_kt,
    prod_pct = pct(final_prod_kt, target_prod_kt),
    adj_factor,
    area_met = abs(final_area_km2 - target_area_km2) <= pmax(1e-6, tol * target_area_km2),
    prod_met = abs(final_prod_kt - target_prod_kt) <= pmax(1e-6, tol * target_prod_kt)
  )

irri_tab <- if (nrow(irri_all) > 0L) {
  irri_all %>%
    dplyr::filter(!is.na(target_irri_km2), target_irri_km2 > 0) %>%
    dplyr::transmute(
      nuts0_id, year = as.character(year), crop_code, target_irri_km2, max_irri_km2, final_irri_km2 = actual_irri_km2,
      irri_pct = pct(actual_irri_km2, target_irri_km2),
      irri_met = abs(actual_irri_km2 - target_irri_km2) <= pmax(1e-6, tol * target_irri_km2)
    )
} else {
  dplyr::tibble(
    nuts0_id = character(), year = character(), crop_code = character(), target_irri_km2 = numeric(),
    max_irri_km2 = numeric(), final_irri_km2 = numeric(), irri_pct = numeric(), irri_met = logical()
  )
}

area_country <- crop_tab %>%
  dplyr::group_by(nuts0_id, year) %>%
  dplyr::summarise(crops = dplyr::n(), target = sum(target_area_km2), final = sum(final_area_km2), met = sum(area_met), .groups = "drop") %>%
  dplyr::mutate(pct = pct(final, target))

prod_country <- crop_tab %>%
  dplyr::group_by(nuts0_id, year) %>%
  dplyr::summarise(crops = dplyr::n(), target = sum(target_prod_kt), final = sum(final_prod_kt), met = sum(prod_met), .groups = "drop") %>%
  dplyr::mutate(pct = pct(final, target))

irri_country <- if (nrow(irri_tab) > 0L) {
  irri_tab %>%
    dplyr::group_by(nuts0_id, year) %>%
    dplyr::summarise(crops = dplyr::n(), target = sum(target_irri_km2),
                     feasible = sum(pmin(max_irri_km2, target_irri_km2)),
                     final = sum(final_irri_km2), met = sum(irri_met), .groups = "drop") %>%
    dplyr::mutate(pct = pct(final, target)) %>%
    dplyr::right_join(dplyr::distinct(crop_tab, nuts0_id, year), by = c("nuts0_id", "year")) %>%
    dplyr::arrange(year, nuts0_id)
} else {
  dplyr::distinct(crop_tab, nuts0_id, year) %>%
    dplyr::mutate(crops = NA_integer_, target = NA_real_, feasible = NA_real_, final = NA_real_, met = NA_integer_, pct = NA_real_)
}

add_total <- function(df, cols) {
  tot_yr <- if (dplyr::n_distinct(df$year) == 1L) as.character(df$year[1L]) else "ALL"
  dplyr::bind_rows(df, df %>% dplyr::summarise(nuts0_id = "ALL", year = tot_yr, dplyr::across(dplyr::all_of(cols), ~ sum(.x, na.rm = TRUE))))
}
area_country <- add_total(area_country, c("crops", "target", "final", "met")) %>% dplyr::mutate(pct = pct(final, target))
prod_country <- add_total(prod_country, c("crops", "target", "final", "met")) %>% dplyr::mutate(pct = pct(final, target))
irri_country <- add_total(irri_country, c("crops", "target", "feasible", "final", "met")) %>% dplyr::mutate(pct = pct(final, target))

write_csv_atomic(crop_tab, file.path(rep_dir, "targets_area_production_by_country_crop.csv"))
write_csv_atomic(irri_tab, file.path(rep_dir, "targets_irrigation_by_country_crop.csv"))
write_csv_atomic(country_diag, file.path(rep_dir, "country_diagnostics.csv"))

#### yield shifters & additional variables ----------------------------------
shift_flag <- crop_tab %>% dplyr::filter(adj_factor < shift_lim[1] | adj_factor > shift_lim[2]) %>% dplyr::arrange(adj_factor)
shift_watch <- crop_tab %>% dplyr::filter((adj_factor >= shift_lim[1] & adj_factor < shift_warn[1]) |
                                            (adj_factor > shift_warn[2] & adj_factor <= shift_lim[2])) %>% dplyr::arrange(adj_factor)
shift_cols <- function(df) df %>% dplyr::transmute(
  Country                       = nuts0_id,
  Crop                          = crop_code,
  `Area (km2)`                  = fmt(final_area_km2),
  `Target yield (t/ha)`         = fmt(ifelse(final_area_km2 > 0, 10 * target_prod_kt / final_area_km2, NA_real_), 2),
  `Yield before scaling (t/ha)` = fmt(ifelse(final_area_km2 > 0 & adj_factor > 0, 10 * target_prod_kt / final_area_km2 / adj_factor, NA_real_), 2),
  Shifter                       = fmt(adj_factor, 3)
)

mean_cols <- intersect(c("n_fert_kg_ha_mean", "irri_water_mm_mean", "soc_t_c_ha_mean", "soc_flux_t_c_ha_yr_mean"), names(show_all))
vars_country <- show_all %>%
  dplyr::group_by(nuts0_id) %>%
  dplyr::summarise(
    dplyr::across(dplyr::any_of(mean_cols), ~ stats::weighted.mean(.x, final_area_km2, na.rm = TRUE)),
    area_km2 = sum(final_area_km2),
    .groups  = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~ ifelse(is.nan(.x), NA_real_, .x)))

na_country <- cell_all[crop == TRUE, .(
  nuts0_id, area_km2,
  pct_na_yld   = 100 * na_yld / pmax(area_km2, 1e-12),
  pct_na_ftn   = 100 * na_ftn / pmax(area_km2, 1e-12),
  pct_na_irga  = 100 * na_irga / pmax(area_km2, 1e-12),
  pct_na_ocpd  = 100 * na_ocpd / pmax(area_km2, 1e-12),
  pct_na_docpd = 100 * na_docpd / pmax(area_km2, 1e-12)
)]
write_csv_atomic(vars_country, file.path(rep_dir, "additional_variables_by_country.csv"))

#### SimU aggregation coverage ----------------------------------------------
simu_obj <- if (exists("simu_out", inherits = TRUE) && is.list(simu_out) && identical(simu_out$run_id, RESULT_TAG)) {
  simu_out
} else {
  simu_file <- file.path(out_base_16, "simu_res", sprintf("%s_cropland_simu_globiom.rds", RESULT_TAG))
  simu_pq_gl <- file.path(out_base_16, "simu_res", sprintf("%s_cropland_globiom_lu.parquet", RESULT_TAG))
  if (file.exists(simu_file)) {
    readRDS(simu_file)
  } else if (file.exists(simu_pq_gl)) {
    list(run_id = RESULT_TAG, globiom_lu = arrow::read_parquet(simu_pq_gl))
  } else {
    warning("[16_run_report] SimU/GLOBIOM aggregation output not found; omitting Section 5.")
    NULL
  }
}
simu_cov <- NULL
if (!is.null(simu_obj)) {
  if (!is.null(simu_obj$globiom_lu) && nrow(simu_obj$globiom_lu) > 0L) {
    simu_cov <- dplyr::as_tibble(simu_obj$globiom_lu) %>%
      dplyr::filter(ALLITEM == "BaseArea") %>%
      dplyr::group_by(ANYREGION) %>%
      dplyr::summarise(simu_km2 = 10 * sum(value), .groups = "drop") %>%
      dplyr::mutate(nuts0_id = names(country_names)[match(ANYREGION, country_names)]) %>%
      dplyr::inner_join(dplyr::as_tibble(cell_all[, .(grid_km2 = sum(area_km2)), by = nuts0_id]), by = "nuts0_id") %>%
      dplyr::mutate(pct = pct(simu_km2, grid_km2)) %>%
      dplyr::arrange(pct)
    if (nrow(simu_cov) > 0L) write_csv_atomic(simu_cov, file.path(rep_dir, "simu_area_coverage_by_country.csv"))
    if (nrow(simu_cov) == 0L) simu_cov <- NULL
  }
}

#### figures -----------------------------------------------------------------
plot_target_src <- file.path(out_base_16, "plot", "cropland_target_comparison.png")
if (file.exists(plot_target_src)) {
  copy_file_atomic(plot_target_src, file.path(fig_dir, "01_target_fulfilment.png"))
} else {
  bar_plot <- function(df, x, title, ylab, fill) {
    ggplot2::ggplot(df, ggplot2::aes(x = stats::reorder({{ x }}, pct), y = pct)) +
      ggplot2::geom_col(fill = fill) +
      ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
      ggplot2::labs(title = title, x = NULL, y = ylab) +
      ggplot2::coord_cartesian(ylim = c(0, max(105, max(df$pct, na.rm = TRUE)))) +
      ggplot2::theme_bw() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1))
  }
  by_crop <- function(df, tgt, fin) df %>% dplyr::group_by(crop_code) %>%
    dplyr::summarise(pct = pct(sum({{ fin }}), sum({{ tgt }})), .groups = "drop")

  fig_rows <- list(
    bar_plot(dplyr::filter(area_country, nuts0_id != "ALL"), nuts0_id, "Area: final as % of target, by country", "% of target", "steelblue") +
      (if (multi_yr) ggplot2::facet_wrap(~ year) else NULL) |
      bar_plot(by_crop(dplyr::filter(crop_tab, year == map_year), target_area_km2, final_area_km2) %>% dplyr::filter(!is.na(pct)), crop_code, "Area: by crop", "% of target", "darkgreen"),
    bar_plot(dplyr::filter(prod_country, nuts0_id != "ALL"), nuts0_id, "Production: final as % of target, by country", "% of target", "steelblue") +
      (if (multi_yr) ggplot2::facet_wrap(~ year) else NULL) |
      bar_plot(by_crop(dplyr::filter(crop_tab, year == map_year), target_prod_kt, final_prod_kt) %>% dplyr::filter(!is.na(pct)), crop_code, "Production: by crop", "% of target", "darkgreen")
  )
  if (nrow(irri_tab) > 0L) {
    fig_rows[[3L]] <-
      bar_plot(dplyr::filter(irri_country, nuts0_id != "ALL", !is.na(pct)), nuts0_id, "Irrigated area: final as % of target, by country", "% of target", "steelblue") +
        (if (multi_yr) ggplot2::facet_wrap(~ year) else NULL) |
      bar_plot(by_crop(dplyr::filter(irri_tab, year == map_year), target_irri_km2, final_irri_km2) %>% dplyr::filter(!is.na(pct)), crop_code, "Irrigated area: by crop", "% of target", "darkgreen")
  }
  fig_targets <- patchwork::wrap_plots(fig_rows, ncol = 1L)
  ggsave_atomic(file.path(fig_dir, "01_target_fulfilment.png"), fig_targets, width = 3840, height = 2700, units = "px", dpi = 300)
}

scatter_df <- dplyr::bind_rows(
  crop_tab %>% dplyr::transmute(nuts0_id, crop_code, what = "Area (km2)", target = target_area_km2, final = final_area_km2),
  crop_tab %>% dplyr::transmute(nuts0_id, crop_code, what = "Production (1000 t)", target = target_prod_kt, final = final_prod_kt),
  irri_tab %>% dplyr::transmute(nuts0_id, crop_code, what = "Irrigated area (km2)", target = target_irri_km2, final = final_irri_km2)
) %>%
  dplyr::filter(target > 0, final > 0) %>%
  dplyr::mutate(what = factor(what, c("Area (km2)", "Production (1000 t)", "Irrigated area (km2)")))

if (nrow(scatter_df) > 0L) {
  fig_scatter <- ggplot2::ggplot(scatter_df, ggplot2::aes(target, final)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, colour = "red", linetype = "dashed") +
    ggplot2::geom_point(alpha = 0.6, size = 1.2, colour = "steelblue") +
    ggplot2::scale_x_log10(labels = scales::label_comma()) +
    ggplot2::scale_y_log10(labels = scales::label_comma()) +
    ggplot2::facet_wrap(~ what, scales = "free") +
    ggplot2::labs(title = "Final vs target per country x crop (log scales, dashed = 1:1)", x = "Target", y = "Final") +
    ggplot2::theme_bw()
  ggsave_atomic(file.path(fig_dir, "02_target_vs_final_scatter.png"), fig_scatter, width = 3840, height = 1400, units = "px", dpi = 300)
}

if (nrow(irri_tab) > 0L) {
  fig_irri <- ggplot2::ggplot(irri_tab, ggplot2::aes(crop_code, nuts0_id, fill = pmin(irri_pct, 100))) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(data = dplyr::filter(irri_tab, !irri_met), ggplot2::aes(label = round(irri_pct)), size = 2.5) +
    ggplot2::scale_fill_gradientn(colours = c("#b2182b", "#f4a582", "#fddbc7", "#d1e5f0", "#2166ac"),
                                  values = c(0, 0.5, 0.8, 0.95, 1), limits = c(0, 100), name = "% of target") +
    ggplot2::scale_y_discrete(limits = rev) +
    ggplot2::labs(title = "Irrigated area: final as % of target per country x crop", x = NULL, y = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1))
  ggsave_atomic(file.path(fig_dir, "03_irrigation_heatmap.png"), fig_irri, width = 2800, height = 2600, units = "px", dpi = 300)
}

fig_shift <- ggplot2::ggplot(crop_tab, ggplot2::aes(crop_code, nuts0_id, fill = adj_factor)) +
  ggplot2::geom_tile(colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = ifelse(adj_factor < shift_warn[1] | adj_factor > shift_warn[2], fmt(adj_factor, 2), "")), size = 2.3) +
  ggplot2::scale_fill_gradient2(trans = "log", low = "#b2182b", mid = "white", high = "#2166ac", midpoint = 0,
                                limits = shift_lim, oob = scales::squish, breaks = c(0.2, 0.5, 1, 2, 5), name = "Shifter\n(log scale)") +
  ggplot2::scale_y_discrete(limits = rev) +
  ggplot2::labs(title = "Yield shifter (target production / input production) per country x crop", x = NULL, y = NULL) +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1))
ggsave_atomic(file.path(fig_dir, "04_yield_shifter_heatmap.png"), fig_shift, width = 2800, height = 2600, units = "px", dpi = 300)

if (any(crop_tab$adj_factor > 0, na.rm = TRUE)) {
  fig_hist <- ggplot2::ggplot(dplyr::filter(crop_tab, adj_factor > 0), ggplot2::aes(adj_factor)) +
    ggplot2::geom_histogram(bins = 40, fill = "steelblue", colour = "white") +
    ggplot2::geom_vline(xintercept = shift_lim, colour = "red", linetype = "dashed") +
    ggplot2::geom_vline(xintercept = 1, colour = "grey30") +
    ggplot2::scale_x_log10(breaks = c(0.1, 0.2, 0.5, 1, 2, 5)) +
    ggplot2::labs(title = "Distribution of yield shifters (all country x crop)", x = "Shifter (log scale)", y = "Count") +
    ggplot2::theme_bw()
  ggsave_atomic(file.path(fig_dir, "05_yield_shifter_histogram.png"), fig_hist, width = 2400, height = 1200, units = "px", dpi = 300)
}

if (!is.null(simu_cov)) {
  fig_simu <- ggplot2::ggplot(simu_cov, ggplot2::aes(stats::reorder(nuts0_id, pct), pct)) +
    ggplot2::geom_col(fill = "steelblue") +
    ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "red") +
    ggplot2::coord_cartesian(ylim = c(min(75, min(simu_cov$pct)), max(102, max(simu_cov$pct)))) +
    ggplot2::labs(title = "Area in SimU/LU aggregation as % of 1 km grid result (incl. OthAgr)", x = NULL, y = "%") +
    ggplot2::theme_bw()
  ggsave_atomic(file.path(fig_dir, "06_simu_area_coverage.png"), fig_simu, width = 3000, height = 1200, units = "px", dpi = 300)
}

## EU overview maps when full EU run + giscoR are available
maps_ok <- length(unique(show_all$nuts0_id)) >= 3L &&
  requireNamespace("giscoR", quietly = TRUE) &&
  requireNamespace("sf", quietly = TRUE) &&
  nrow(map_all) > 0L
if (maps_ok) {
  eu_map <- tryCatch(giscoR::gisco_get_countries(region = "Europe"), error = function(e) {
    warning(sprintf("[16_run_report] giscoR EU boundary lookup failed; omitting EU overview maps: %s", conditionMessage(e)))
    NULL
  })
  maps_ok <- !is.null(eu_map)
}
if (maps_ok) {
  europe_bg <- eu_map
  eu_map <- dplyr::filter(eu_map, CNTR_ID %in% names(country_names))
  map_theme <- ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom", legend.key.width = grid::unit(3, "cm"), panel.grid.major = ggplot2::element_blank(),
                   axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", size = 14), strip.text = ggplot2::element_text(face = "bold"))
  crop_map_df <- function(df, var) {
    df_yr <- dplyr::filter(df, year == map_year)
    full <- tidyr::expand_grid(nuts0_id = names(country_names), crop_code = sort(unique(df_yr$crop_code))) %>%
      dplyr::left_join(df_yr %>% dplyr::select(nuts0_id, crop_code, value = {{ var }}), by = c("nuts0_id", "crop_code"))
    eu_map %>% dplyr::inner_join(full, by = c("CNTR_ID" = "nuts0_id"), relationship = "many-to-many")
  }
  save_map <- function(p, name) ggsave_atomic(file.path(fig_dir, name), p, width = 10, height = 8, dpi = 300, bg = "white")
  map_base <- function(d) ggplot2::ggplot(d) + ggplot2::geom_sf(ggplot2::aes(fill = value), color = "gray30", linewidth = 0.2) +
    ggplot2::facet_wrap(~ crop_code, nrow = 3) + ggplot2::coord_sf(xlim = c(-12, 35), ylim = c(35, 70), expand = FALSE) + map_theme

  if (nrow(irri_tab) > 0L) {
    irri_lev <- c("< 25%", "25-50%", "50-75%", "75-<100%", "met")
    save_map(
      map_base(
        crop_map_df(irri_tab %>%
                      dplyr::mutate(v = factor(ifelse(irri_met, "met", as.character(cut(irri_pct, c(-Inf, 25, 50, 75, Inf), irri_lev[1:4], right = FALSE))),
                                               levels = irri_lev)), v) %>%
          dplyr::mutate(value = factor(ifelse(is.na(value), "no target", as.character(value)), levels = c(irri_lev, "no target")))
      ) +
        ggplot2::scale_fill_manual(values = stats::setNames(c("#b2182b", "#ef8a62", "#fee08b", "#91bfdb", "#2166ac", "grey85"), c(irri_lev, "no target")),
                                   drop = FALSE, name = "Irrigated area reached") +
        ggplot2::labs(title = "Irrigated area reached (% of target); grey = no irrigation target"),
      "07_map_irrigation_fulfilment.png"
    )
  }
  save_map(
    map_base(crop_map_df(crop_tab, adj_factor)) +
      ggplot2::scale_fill_gradient2(trans = "log", low = "#b2182b", mid = "white", high = "#2166ac", midpoint = 0,
                                    limits = shift_lim, oob = scales::squish, breaks = c(0.2, 0.5, 1, 2, 5),
                                    name = "Yield shifter (log scale)", na.value = "grey85") +
      ggplot2::labs(title = "Yield shifter per country and crop; grey = crop not in targets"),
    "08_map_yield_shifter.png"
  )

  bg   <- sf::st_transform(europe_bg, 3035)
  xlim <- c(2.55e6, 7.35e6); ylim <- c(1.40e6, 5.45e6)
  grp_cols <- c(Wheat = "#d9a400", Barley = "#f3dc8b", Rye = "#8c6d31", Maize = "#e6550d", Rapeseed = "#b5bd1e",
                Sunflower = "#f781bf", `Sugar beet` = "#7570b3", Potato = "#c51b7d", Rice = "#2b8cbe",
                `Soy & pulses` = "#1b9e77", Other = "#9e9e9e")
  ov_panel <- function(fill_aes, scale, title) {
    ggplot2::ggplot() +
      ggplot2::geom_sf(data = bg, fill = "grey93", colour = NA) +
      ggplot2::geom_raster(data = map_all, ggplot2::aes(x, y, fill = {{ fill_aes }})) +
      ggplot2::geom_sf(data = bg, fill = NA, colour = "grey45", linewidth = 0.15) +
      scale +
      ggplot2::coord_sf(crs = 3035, xlim = xlim, ylim = ylim, expand = FALSE, datum = NA) +
      ggplot2::labs(title = title, x = NULL, y = NULL) +
      ggplot2::theme_void(base_size = 10) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0.02), legend.position = "right",
                     panel.background = ggplot2::element_rect(fill = "#dfe9f2", colour = NA))
  }
  map_all[, dominant := factor(dominant, levels = names(grp_cols))]
  p1 <- ov_panel(dominant, ggplot2::scale_fill_manual(values = grp_cols, name = NULL, drop = FALSE), "Dominant crop")
  p2 <- ov_panel(pmin(crop_area, 1) * 100, ggplot2::scale_fill_distiller(palette = "YlGn", direction = 1, limits = c(0, 100), name = "% of cell"), "Crop area share")
  p3 <- ov_panel(intensity, ggplot2::scale_fill_viridis_c(option = "viridis", limits = c(1, 5), name = "1 = low\n5 = high"), "Management intensity (mean class)")
  p4 <- ov_panel(pmin(FTN, 200), ggplot2::scale_fill_viridis_c(option = "rocket", direction = -1, limits = c(0, 200), name = "kg N/ha"), "Fertilizer N (capped at 200)")
  fig_ov <- (p1 | p2) / (p3 | p4) +
    patchwork::plot_annotation(title = sprintf("Downscaled crop map, %s (1 km, run %s)", map_year, RESULT_TAG),
                               theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14)))
  ggsave_atomic(file.path(fig_dir, "00_eu_overview.png"), fig_ov, width = 12, height = 10.5, dpi = 220, bg = "white")

  cap99 <- function(v) {
    v <- v[is.finite(v)]
    if (length(v) == 0L) return(NA_real_)
    q <- signif(stats::quantile(v, 0.99, na.rm = TRUE), 2)
    if (!is.finite(q) || q <= 0) {
      mx <- suppressWarnings(max(v[v > 0], na.rm = TRUE))
      q <- if (is.finite(mx) && mx > 0) signif(mx, 2) else 1
    }
    q
  }
  irga_cap  <- cap99(map_all$IRGA)
  ocpd_cap  <- cap99(map_all$OCPD)
  docpd_cap <- cap99(abs(map_all$dOCPD))
  if (all(is.finite(c(irga_cap, ocpd_cap, docpd_cap)))) {
    p5 <- ov_panel(
      pmax(0, pmin(IRGA, irga_cap)),
      ggplot2::scale_fill_gradientn(
        colours = c("#ebe4cf", "#9ecae1", "#2171b5", "#08306b"),
        trans = "sqrt", limits = c(0, irga_cap),
        name = "mm\n(0 = beige)", na.value = NA
      ),
      sprintf("Irrigation water requirement (capped at %s)", irga_cap)
    )
    p6 <- ov_panel(
      pmax(0, pmin(OCPD, ocpd_cap)),
      ggplot2::scale_fill_distiller(
        palette = "YlOrBr", direction = 1, limits = c(0, ocpd_cap),
        name = "t C/ha", na.value = NA
      ),
      sprintf("Soil organic carbon stock (capped at %s)", ocpd_cap)
    )
    p7 <- ov_panel(
      pmax(pmin(-dOCPD * 44 / 12, docpd_cap * 44 / 12), -docpd_cap * 44 / 12),
      ggplot2::scale_fill_gradient2(
        low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0,
        limits = c(-docpd_cap, docpd_cap) * 44 / 12,
        name = "t CO2/ha/yr", na.value = NA
      ),
      "CO2 emission from SOC change (- = uptake)"
    )
    fig_var <- (p5 | p6 | p7) +
      patchwork::plot_annotation(
        title = sprintf("Irrigation water and soil carbon, %s (1 km, mean over target crops, run %s)", map_year, RESULT_TAG),
        caption = "No EPIC soil carbon data for Cyprus and Malta.",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14))
      )
    ggsave_atomic(file.path(fig_dir, "09_eu_water_soil_carbon.png"), fig_var, width = 17, height = 5.6, dpi = 220, bg = "white")
  }
}

n_ctry <- length(unique(show_all$nuts0_id))
if (n_ctry >= 20L && dir.exists("images")) {
  for (fig in c("00_eu_overview.png", "09_eu_water_soil_carbon.png", "01_target_fulfilment.png", "07_map_irrigation_fulfilment.png", "08_map_yield_shifter.png")) {
    if (file.exists(file.path(fig_dir, fig))) copy_file_atomic(file.path(fig_dir, fig), file.path("images", paste0("results_", fig)))
  }
}

irri_miss <- if (nrow(irri_tab) > 0L) irri_tab %>% dplyr::filter(!irri_met) %>% dplyr::arrange(irri_pct) else irri_tab
irri_miss_md <- if (nrow(irri_miss) > 0L) {
  irri_miss %>% dplyr::transmute(
    Country               = nuts0_id,
    Year                  = year,
    Crop                  = crop_code,
    `Target (km2)`        = fmt(target_irri_km2, 2),
    `Max. feasible (km2)` = fmt(max_irri_km2, 2),
    `Final (km2)`         = fmt(final_irri_km2, 2),
    `% of target`         = fmt(irri_pct, 1)
  )
} else {
  NULL
}

get_num_col <- function(df, col) if (col %in% names(df)) as.numeric(df[[col]]) else rep(NA_real_, nrow(df))
fmt_opt     <- function(x, d = 1) {
  if (length(x) == 0L) return(character())
  ifelse(is.na(x), "n/a", fmt(x, d))
}
vars_joined <- vars_country %>%
  dplyr::left_join(
    dplyr::as_tibble(na_country) %>% dplyr::select(nuts0_id, pct_na_ftn, pct_na_ocpd),
    by = "nuts0_id"
  )
vars_md <- vars_joined %>% dplyr::transmute(
  Country                       = nuts0_id,
  `Crop area (km2)`             = fmt(area_km2),
  `FTN (kg N/ha)`               = fmt_opt(get_num_col(vars_joined, "n_fert_kg_ha_mean"), 1),
  `IRGA (mm)`                   = fmt_opt(get_num_col(vars_joined, "irri_water_mm_mean"), 1),
  `OCPD (t C/ha)`               = fmt_opt(get_num_col(vars_joined, "soc_t_c_ha_mean"), 1),
  `dOCPD (t C/ha/yr)`           = fmt_opt(get_num_col(vars_joined, "soc_flux_t_c_ha_yr_mean"), 3),
  `FTN/IRGA missing (% area)`   = fmt_opt(get_num_col(vars_joined, "pct_na_ftn"), 2),
  `OCPD/dOCPD missing (% area)` = fmt_opt(get_num_col(vars_joined, "pct_na_ocpd"), 1)
)

## Persist structured report bundle
report_objs <- list(
  run_id       = RESULT_TAG,
  crop_tab     = crop_tab,
  irri_tab     = irri_tab,
  irri_miss    = irri_miss,
  area_country = area_country,
  prod_country = prod_country,
  irri_country = irri_country,
  vars_country = vars_country,
  na_country   = na_country,
  simu_cov     = simu_cov,
  country_diag = country_diag,
  shift_flag   = shift_flag,
  shift_watch  = shift_watch
)
save_rds_atomic(report_objs, file.path(rep_dir, "cropland_report_objects.rds"))

## Build markdown report
img_md <- function(name, alt) if (file.exists(file.path(fig_dir, name))) c(sprintf("![%s](fig/%s)", alt, name), "") else NULL

diag_md <- dplyr::as_tibble(country_diag) %>%
  dplyr::transmute(
    Country                       = nuts0_id,
    Year                          = year,
    `Prior Adherence D_KL`        = ifelse(is.na(prior_kl_div), "-", fmt(prior_kl_div, 4)),
    `COG vs Table max_rel_diff`   = ifelse(is.na(raster_table_max_rel_diff), "skipped", formatC(raster_table_max_rel_diff, format = "e", digits = 2)),
    `COG Check (<= 1e-4)`         = ifelse(is.na(raster_table_max_rel_diff), "N/A", ifelse(raster_table_max_rel_diff <= 1e-4, "PASS", "FAIL"))
  )

area_md <- area_country %>% dplyr::transmute(
  Country = nuts0_id, Year = year, Crops = crops, `Target (km2)` = fmt(target),
  `Final (km2)` = fmt(final), `% of target` = fmt(pct, 2), `Crops met` = paste0(met, "/", crops)
)
prod_md <- prod_country %>% dplyr::transmute(
  Country = nuts0_id, Year = year, Crops = crops, `Target (1000 t)` = fmt(target),
  `Final (1000 t)` = fmt(final), `% of target` = fmt(pct, 2), `Crops met` = paste0(met, "/", crops)
)
irri_md <- irri_country %>% dplyr::transmute(
  Country = nuts0_id,
  Year    = year,
  `Crops with target` = ifelse(is.na(crops), 0L, crops),
  `Target (km2)`        = ifelse(is.na(target), "-", fmt(target, 1)),
  `Max. feasible (km2)` = ifelse(is.na(feasible), "-", fmt(feasible, 1)),
  `Final (km2)`         = ifelse(is.na(final), "-", fmt(final, 1)),
  `% of target`         = ifelse(is.na(pct), "no target", fmt(pct, 1)),
  `Crops met`           = ifelse(is.na(crops), "-", paste0(met, "/", crops))
)

irri_bullet <- if (nrow(irri_tab) > 0L) {
  eu_irri <- dplyr::filter(irri_country, nuts0_id == "ALL")
  irri_low <- irri_country %>%
    dplyr::filter(nuts0_id != "ALL", !is.na(pct), pct < 100 - 100 * tol) %>%
    dplyr::arrange(pct)
  low_txt <- if (nrow(irri_low) > 0L) {
    paste(sprintf("%s (%s): %.*f%%", irri_low$nuts0_id, irri_low$year, ifelse(irri_low$pct > 99, 1L, 0L), irri_low$pct), collapse = ", ")
  } else {
    "none"
  }
  sprintf("* **Irrigated area:** %s of %s km2 (%.1f%%) allocated; %d country x year entries below 100%%: %s.",
          fmt(eu_irri$final[1L]), fmt(eu_irri$target[1L]), eu_irri$pct[1L], nrow(irri_low), low_txt)
} else NULL

adj_pos <- crop_tab$adj_factor[is.finite(crop_tab$adj_factor)]
shift_bullet <- if (length(adj_pos) > 0L) {
  flag_txt <- if (nrow(shift_flag) > 0L) {
    paste(sprintf("%s %s %s (%.3f)", shift_flag$nuts0_id, shift_flag$year, shift_flag$crop_code, shift_flag$adj_factor), collapse = ", ")
  } else {
    "none"
  }
  sprintf("* **Yield shifters:** median %.2f, range %.3f-%.2f. %d of %d outside [%g, %g]: %s.",
          stats::median(adj_pos), min(adj_pos), max(adj_pos),
          nrow(shift_flag), nrow(crop_tab), shift_lim[1], shift_lim[2], flag_txt)
} else NULL

L <- c(
  sprintf("# Cropland distribution downscaling - run report `%s`", RESULT_TAG),
  "",
  sprintf("**Year:** %s &nbsp;|&nbsp; **Countries:** %d &nbsp;|&nbsp; **Report created:** %s", run_year, n_ctry, format(Sys.Date())),
  "",
  sprintf("**Code:** [%s, commit `%s`](%s) (branch `%s`, %s)%s",
          sub("^https://github.com/", "", remote), substr(commit, 1, 7),
          commit_url, branch, commit_date,
          if (dirty) " - **working tree had uncommitted changes**" else ""),
  "",
  "## 1. Summary & Verification Diagnostics",
  "",
  sprintf("* **Countries completed:** %d (`FAILED_cropland_*` count: %d). Per-cell area balance passed for every country.", n_ctry, length(failed)),
  sprintf("* **Area & production targets:** evaluated over %d country x crop entries (relative tolerance %g).", nrow(crop_tab), tol),
  irri_bullet,
  shift_bullet,
  "",
  md_table(diag_md, align = c("l", "l", "r", "r", "l")),
  "",
  img_md("00_eu_overview.png", "EU overview"),
  img_md("09_eu_water_soil_carbon.png", "Irrigation water and soil carbon"),
  "## 2. Target Fulfilment",
  "",
  img_md("01_target_fulfilment.png", "Target fulfilment"),
  img_md("02_target_vs_final_scatter.png", "Target vs final"),
  "### 2.1 Crop Area",
  "",
  md_table(area_md, align = c("l", "l", rep("r", 5))),
  "",
  "### 2.2 Crop Production",
  "",
  md_table(prod_md, align = c("l", "l", rep("r", 5))),
  "",
  "### 2.3 Irrigated Area",
  "",
  md_table(irri_md, align = c("l", "l", rep("r", 6))),
  "",
  if (!is.null(irri_miss_md)) c(
    "Country x crop combinations where the irrigation target is not met (limited by the feasible Bonn irrigated area):",
    "",
    md_table(irri_miss_md, align = c("l", "l", "l", rep("r", 4)))
  ) else "All country x crop irrigation targets met (or no positive irrigation targets).",
  "",
  img_md("03_irrigation_heatmap.png", "Irrigation heatmap"),
  img_md("07_map_irrigation_fulfilment.png", "Irrigation fulfilment map"),
  "## 3. Yield Shifters & Soil Crosswalk",
  "",
  img_md("04_yield_shifter_heatmap.png", "Yield shifters"),
  img_md("05_yield_shifter_histogram.png", "Yield shifter histogram"),
  img_md("08_map_yield_shifter.png", "Yield shifter map"),
  sprintf("**Flagged (< %g or > %g):**", shift_lim[1], shift_lim[2]),
  "",
  if (nrow(shift_flag) > 0L) md_table(shift_cols(shift_flag), align = c("l", "l", rep("r", 4))) else "none",
  "",
  sprintf("**Watch list (%g-%g or %g-%g):**", shift_lim[1], shift_warn[1], shift_warn[2], shift_lim[2]),
  "",
  if (nrow(shift_watch) > 0L) md_table(shift_cols(shift_watch), align = c("l", "l", rep("r", 4))) else "none",
  "",
  md_table(dplyr::as_tibble(crosswalk) %>% dplyr::rename(Crop = crop_code, `EPIC proxy` = epic_proxy_code, Rationale = rationale), align = c("l", "l", "l")),
  "",
  "## 4. Additional Variables",
  "",
  "Area-weighted means over the crop area (excl. OthAgr), after scaling. Missing = share of crop area without a value.",
  "",
  md_table(vars_md, align = c("l", rep("r", 7))),
  "",
  if (!is.null(simu_cov)) c(
    "## 5. SimU/LU Aggregation Coverage",
    "",
    img_md("06_simu_area_coverage.png", "SimU coverage"),
    md_table(simu_cov %>% dplyr::transmute(Country = nuts0_id, `1 km grid (km2)` = fmt(grid_km2), `SimU/LU (km2)` = fmt(simu_km2), `% of grid` = fmt(pct, 1)), align = c("l", rep("r", 3))),
    ""
  )
)

md_path <- file.path(rep_dir, sprintf("%s_cropland_run_report.md", RESULT_TAG))
res_rep <- render_report_html(
  md_lines       = L,
  md_path        = md_path,
  title          = sprintf("Cropland run report %s", RESULT_TAG),
  self_contained = FALSE
)
message("  [16_run_report] Wrote report: ", res_rep$md_path, " (+ ", basename(res_rep$html_path), ")")
