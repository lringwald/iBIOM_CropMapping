##### CODE 13: resolve cropland country outputs explicitly (no globs), assert contracts,
##### verify area conservation, and export atomic RDS + canonical Parquets + JSON sidecars

expected_files <- vapply(
  seq_len(nrow(country_grid)),
  function(i) country_rds_path(RESULT_TAG, "cropland", country_grid$nuts0_id[i], country_grid$year[i]),
  character(1)
)
missing_files <- expected_files[!file.exists(expected_files)]
if (length(missing_files) > 0L) {
  stop(sprintf("[13_summarise] Missing %d expected country output file(s): %s",
               length(missing_files), paste(missing_files, collapse = ", ")))
}

crop_list  <- vector("list", length(expected_files))
alloc_list <- vector("list", length(expected_files))
irri_list  <- vector("list", length(expected_files))
diag_list  <- vector("list", length(expected_files))

for (i in seq_along(expected_files)) {
  check_file_hydrated(expected_files[i], check_magic = TRUE)
  pkg <- readRDS(expected_files[i])
  if (!identical(pkg$run_id, RESULT_TAG)) {
    stop(sprintf("[13_summarise] Run ID mismatch in %s: expected '%s', got '%s'.",
                 expected_files[i], RESULT_TAG, as.character(pkg$run_id)))
  }

  cs <- data.table::as.data.table(pkg$crop_summary)
  cs[, `:=`(nuts0_id = as.character(pkg$nuts0_id), year = as.character(pkg$year), run_id = pkg$run_id)]
  crop_list[[i]] <- cs

  ir <- data.table::as.data.table(pkg$irri_summary)
  if (nrow(ir) > 0L) {
    ir[, `:=`(nuts0_id = as.character(pkg$nuts0_id), year = as.character(pkg$year), run_id = pkg$run_id)]
  } else {
    ir <- data.table::data.table(
      crop_code = character(), max_irri_km2 = numeric(), target_irri_km2 = numeric(),
      actual_irri_km2 = numeric(), nuts0_id = character(), year = character(), run_id = character()
    )
  }
  irri_list[[i]] <- ir

  al <- data.table::as.data.table(pkg$final_alloc)
  al[, `:=`(
    nuts0_id = as.character(pkg$nuts0_id),
    year     = as.character(pkg$year),
    run_id   = pkg$run_id
  )]
  if (!"area_ha" %in% names(al)) al[, area_ha := area_km2 * 100]
  alloc_list[[i]] <- al

  diag_list[[i]] <- data.table::data.table(
    nuts0_id                  = as.character(pkg$nuts0_id),
    year                      = as.character(pkg$year),
    raster_table_max_rel_diff = if (!is.null(pkg$raster_table_max_rel_diff)) as.numeric(pkg$raster_table_max_rel_diff) else NA_real_,
    prior_kl_div              = if (!is.null(pkg$prior_kl_div)) as.numeric(pkg$prior_kl_div) else NA_real_,
    run_id                    = pkg$run_id
  )
  rm(pkg)
}

crop_summary_all <- data.table::rbindlist(crop_list, use.names = TRUE, fill = TRUE)
alloc_all        <- data.table::rbindlist(alloc_list, use.names = TRUE, fill = TRUE)
irri_summary_all <- data.table::rbindlist(irri_list, use.names = TRUE, fill = TRUE)
country_diag     <- data.table::rbindlist(diag_list, use.names = TRUE, fill = TRUE)
rm(crop_list, alloc_list, irri_list, diag_list)

assert_contract(
  alloc_all, "13_summarise/final_alloc",
  req_cols     = c("nuts0_id", "year", "grid_id", "crop_code", "mgmt_class", "area_km2", "area_ha"),
  key_cols     = c("nuts0_id", "year", "grid_id", "crop_code", "mgmt_class"),
  non_neg_cols = c("area_km2", "area_ha")
)
assert_contract(
  crop_summary_all, "13_summarise/crop_summary",
  req_cols = c("nuts0_id", "year", "crop_code", "final_area_km2", "target_area_km2", "final_prod_kt", "target_prod_kt", "adj_factor"),
  key_cols = c("nuts0_id", "year", "crop_code")
)
assert_contract(
  irri_summary_all, "13_summarise/irri_summary",
  req_cols    = c("nuts0_id", "year", "crop_code", "max_irri_km2", "target_irri_km2", "actual_irri_km2"),
  key_cols    = c("nuts0_id", "year", "crop_code"),
  allow_empty = TRUE
)
assert_contract(
  country_diag, "13_summarise/country_diag",
  req_cols = c("nuts0_id", "year", "raster_table_max_rel_diff", "prior_kl_div"),
  key_cols = c("nuts0_id", "year")
)

## Cross-table conservation check (no double counting or missing rows)
alloc_crop_km2 <- sum(alloc_all[crop_code != "OthAgr"]$area_km2, na.rm = TRUE)
sum_crop_km2   <- sum(crop_summary_all$final_area_km2, na.rm = TRUE)
if (abs(alloc_crop_km2 - sum_crop_km2) > 1e-6 * max(1, sum_crop_km2)) {
  stop(sprintf("[13_summarise] Area mismatch between alloc_all (%.6f km2) and crop_summary (%.6f km2).",
               alloc_crop_km2, sum_crop_km2))
}

crop_cls_tbl <- if (exists("lum_crop_classes", inherits = TRUE) && is.data.frame(lum_crop_classes) &&
                      "system_label" %in% names(lum_crop_classes)) {
  data.table::as.data.table(lum_crop_classes)
} else {
  crop_cls_path <- if (exists("lum_crop_classes_csv", inherits = TRUE) && file.exists(lum_crop_classes_csv)) {
    lum_crop_classes_csv
  } else {
    "codes/support/dictionaries/lum_crop_classes.csv"
  }
  load_lookup_csv(crop_cls_path, req_cols = c("mgmt_class", "system_label"), key_cols = "mgmt_class")
}
crop_sys_map <- stats::setNames(as.character(crop_cls_tbl$system_label), as.character(crop_cls_tbl$mgmt_class))
mc_chr <- as.character(alloc_all$mgmt_class)
bad_mc <- unique(mc_chr[!(mc_chr %in% names(crop_sys_map))])
if (length(bad_mc) > 0L) {
  stop(sprintf("[13_summarise] Unmapped mgmt_class value(s) missing from lum_crop_classes.csv: %s",
               paste(bad_mc, collapse = ", ")))
}
alloc_all[, system_label := unname(crop_sys_map[mc_chr])]

out_base_13 <- file.path(get_output_dir(), RESULT_TAG)
agg_dir  <- file.path(out_base_13, "aggregated")
dir.create(agg_dir, recursive = TRUE, showWarnings = FALSE)
agg_path <- file.path(agg_dir, sprintf("%s_cropland_aggregated.rds", RESULT_TAG))

agg_res <- list(
  run_id       = RESULT_TAG,
  crop_summary = crop_summary_all,
  final_alloc  = alloc_all,
  irri_summary = irri_summary_all,
  country_diag = country_diag
)
write_agg_rds_13 <- !exists("KEEP_INTERMEDIATES", inherits = TRUE) || isTRUE(KEEP_INTERMEDIATES) ||
                    (exists("SKIP_EXISTING", inherits = TRUE) && isTRUE(SKIP_EXISTING))
if (write_agg_rds_13) {
  save_rds_atomic(agg_res, agg_path)
}

## Write 3 canonical Apache Parquet tables + JSON sidecars (spatial-downscaling.md Principle 8)
out_layer_cat <- file.path(out_base_13, "cropland_layer_catalogue.csv")
manifest_rel  <- file.path(out_base_13, "cropland_run_manifest.json")
yrs_str       <- paste(sort(unique(crop_summary_all$year)), collapse = ",")

pq_tables <- list(
  alloc        = alloc_all,
  crop_summary = crop_summary_all,
  irri_summary = irri_summary_all
)
pq_unit_meta_13 <- list(
  alloc        = list(grid_id_col = "grid_id"),
  crop_summary = list(unit_id = "nuts0_id x crop_code"),
  irri_summary = list(unit_id = "nuts0_id x crop_code")
)
for (nm in names(pq_tables)) {
  pq_f <- file.path(agg_dir, sprintf("%s_cropland_%s.parquet", RESULT_TAG, nm))
  save_parquet_atomic(pq_tables[[nm]], pq_f)
  sp_meta_13 <- c(list(crs_epsg = "EPSG:3035"), pq_unit_meta_13[[nm]], list(n_rows = nrow(pq_tables[[nm]])))
  write_output_sidecar(
    data_path     = pq_f,
    product_name  = paste0("ibiom_cropland_aggregated_", nm),
    run_id        = RESULT_TAG,
    year          = yrs_str,
    domain        = "cropland",
    spatial_meta  = sp_meta_13,
    legend_file   = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
    manifest_path = manifest_rel
  )
}

## Option A: unified Europe-wide single-band 1 km & 100 m indicator COGs + dual hierarchies
out_res_crop <- if (exists("OUTPUT_RESOLUTION", inherits = TRUE)) tolower(OUTPUT_RESOLUTION) else "1km"
if (exists("EXPORT_CROPLAND_SPATIAL", inherits = TRUE) && isTRUE(EXPORT_CROPLAND_SPATIAL)) {
  library(terra)
  if (!file.exists(out_layer_cat) && file.exists(cropland_layer_catalogue_csv)) {
    copy_file_atomic(cropland_layer_catalogue_csv, out_layer_cat)
  }
  layer_cat <- if (exists("cropland_layer_catalogue", inherits = TRUE) && !is.null(cropland_layer_catalogue)) {
    cropland_layer_catalogue
  } else {
    load_lookup_csv(
      cropland_layer_catalogue_csv,
      req_cols = c("layer_key", "source_col", "variable_type", "unit", "datatype", "nodata", "overview_resampling")
    )
  }
  miss_src_13 <- setdiff(as.character(layer_cat$source_col), names(alloc_all))
  if (length(miss_src_13) > 0L) {
    stop(sprintf("[13_summarise] Missing catalogued source_col(s) in alloc_all: %s", paste(miss_src_13, collapse = ", ")))
  }
  layer_keys   <- as.character(layer_cat$layer_key)
  ext_layers   <- as.character(layer_cat[variable_type == "extensive"]$layer_key)
  ras_dir      <- file.path(out_base_13, "raster_res")
  ras_1km_dir  <- file.path(ras_dir, "1km")
  ras_100m_dir <- file.path(ras_dir, "100m")
  dir.create(ras_1km_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(ras_100m_dir, recursive = TRUE, showWarnings = FALSE)

  for (yr in sort(unique(as.character(alloc_all$year)))) {
    dt_alloc_yr <- alloc_all[as.character(year) == yr]
    if (nrow(dt_alloc_yr) == 0L) next

    if (!all(c("x_laea_m", "y_laea_m") %in% names(dt_alloc_yr))) {
      dt_alloc_yr[, `:=`(
        x_laea_m = suppressWarnings(as.numeric(sub("^1kmE(-?[0-9]+)N(-?[0-9]+)$", "\\1", grid_id))) * 1000,
        y_laea_m = suppressWarnings(as.numeric(sub("^1kmE(-?[0-9]+)N(-?[0-9]+)$", "\\2", grid_id))) * 1000
      )]
    }
    if (anyNA(dt_alloc_yr$x_laea_m) || anyNA(dt_alloc_yr$y_laea_m)) {
      stop(sprintf("[13_summarise] Missing valid x_laea_m/y_laea_m coordinates on alloc_all for year %s.", yr))
    }

    cell_yr <- dt_alloc_yr[, .(
      x_laea_m = x_laea_m[1L],
      y_laea_m = y_laea_m[1L],
      area_ha  = sum(as.numeric(area_ha), na.rm = TRUE)
    ), by = grid_id]

    int_cat_yr <- layer_cat[layer_key != "area_ha"]
    if (nrow(int_cat_yr) > 0L) {
      dt_act <- dt_alloc_yr[crop_code != "OthAgr" & area_ha > 0]
      if (nrow(dt_act) > 0L) {
        num_cols <- character(nrow(int_cat_yr))
        den_cols <- character(nrow(int_cat_yr))
        w_act    <- as.numeric(dt_act$area_ha)
        dt_w     <- data.table::data.table(grid_id = dt_act$grid_id)
        for (idx in seq_len(nrow(int_cat_yr))) {
          l_key   <- as.character(int_cat_yr$layer_key[idx])
          src_col <- as.character(int_cat_yr$source_col[idx])
          vv      <- as.numeric(dt_act[[src_col]])
          ok_v    <- !is.na(vv)
          nc_nm   <- paste0("n__", l_key)
          dc_nm   <- paste0("d__", l_key)
          num_cols[idx] <- nc_nm
          den_cols[idx] <- dc_nm
          data.table::set(dt_w, j = nc_nm, value = data.table::fifelse(ok_v, vv * w_act, 0))
          data.table::set(dt_w, j = dc_nm, value = data.table::fifelse(ok_v, w_act, 0))
        }
        agg_w <- dt_w[, lapply(.SD, sum), by = grid_id, .SDcols = c(num_cols, den_cols)]
        rm(dt_w)
        int_dt <- data.table::data.table(grid_id = agg_w$grid_id)
        for (idx in seq_len(nrow(int_cat_yr))) {
          l_key <- as.character(int_cat_yr$layer_key[idx])
          nn    <- agg_w[[num_cols[idx]]]
          dd    <- agg_w[[den_cols[idx]]]
          data.table::set(int_dt, j = l_key, value = data.table::fifelse(dd > 0, nn / dd, NA_real_))
        }
        rm(agg_w)
        cell_yr <- int_dt[cell_yr, on = "grid_id"]
        rm(int_dt)
      } else {
        for (l_key in as.character(int_cat_yr$layer_key)) cell_yr[, (l_key) := NA_real_]
      }
      rm(dt_act)
    }

    if ("1km" %in% out_res_crop) {
      max_1km_err    <- 0
      worst_1km_band <- ext_layers[1L]
      sp_meta_eu1    <- NULL
      bands_meta_eu <- data.frame(
        band_index    = seq_along(layer_keys),
        band_name     = layer_keys,
        layer_key     = layer_keys,
        unit          = as.character(layer_cat$unit),
        variable_type = as.character(layer_cat$variable_type),
        stringsAsFactors = FALSE
      )

      for (l_idx in seq_len(nrow(layer_cat))) {
        l_row       <- layer_cat[l_idx]
        l_key       <- as.character(l_row$layer_key)
        is_ext_l    <- l_key %in% ext_layers
        ind_1km_cog <- file.path(ras_1km_dir, sprintf("%s_cropland_%s_europe_1km_%s.tif", RESULT_TAG, l_key, yr))
        r_b1        <- rasterize_and_write_cog(
          cell_yr,
          value_cols          = l_key,
          out_path            = ind_1km_cog,
          x_col               = "x_laea_m",
          y_col               = "y_laea_m",
          res                 = 1000,
          crs                 = "EPSG:3035",
          datatype            = as.character(l_row$datatype),
          nodata              = as.numeric(l_row$nodata),
          overview_resampling = as.character(l_row$overview_resampling),
          blocksize           = 256L,
          predictor           = "2",
          band_units          = as.character(l_row$unit),
          verify_table        = if (is_ext_l) cell_yr else NULL,
          verify_cols         = if (is_ext_l) l_key else NULL,
          verify_rel_tol      = 1e-4
        )
        if (is.null(sp_meta_eu1)) {
          ext_eu1 <- terra::ext(r_b1)
          sp_meta_eu1 <- list(
            crs_epsg            = "EPSG:3035",
            grid_id_col         = "grid_id",
            resolution_m        = c(1000, 1000),
            extent              = c(ext_eu1[1], ext_eu1[3], ext_eu1[2], ext_eu1[4]),
            nrows               = terra::nrow(r_b1),
            ncols               = terra::ncol(r_b1),
            nodata              = -9999,
            datatype            = "FLT4S",
            layout              = "COG",
            blocksize           = 256L,
            predictor           = 2L,
            overview_resampling = "AVERAGE"
          )
        }
        val_l1 <- if (is_ext_l) {
          rt_l1 <- .get_last_cog_verify(ind_1km_cog)
          if (is.null(rt_l1)) rt_l1 <- verify_raster_vs_table(ind_1km_cog, cell_yr, extensive_cols = l_key, rel_tol = 1e-4)
          if (rt_l1$max_rel_diff >= max_1km_err) {
            max_1km_err    <- rt_l1$max_rel_diff
            worst_1km_band <- l_key
          }
          list(raster_table_max_rel_diff = rt_l1$max_rel_diff, worst_band = l_key, status = "PASS")
        } else {
          list(status = "intensive_unchecked")
        }
        sp_meta_l1 <- sp_meta_eu1
        sp_meta_l1$datatype            <- as.character(l_row$datatype)
        sp_meta_l1$nodata              <- as.numeric(l_row$nodata)
        sp_meta_l1$overview_resampling <- as.character(l_row$overview_resampling)
        b_df_1k <- bands_meta_eu[l_idx, , drop = FALSE]
        b_df_1k$band_index <- 1L
        write_output_sidecar(
          data_path          = ind_1km_cog,
          product_name       = paste0("ibiom_cropland_", l_key, "_europe_1km_cog"),
          run_id             = RESULT_TAG,
          nuts0_id           = "EU",
          year               = yr,
          domain             = "cropland",
          spatial_meta       = sp_meta_l1,
          bands_df           = b_df_1k,
          legend_file        = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
          validation_summary = val_l1,
          manifest_path      = manifest_rel
        )
        rm(r_b1)
      }
      message(sprintf("  [13_summarise] Exported %d single-band EU 1 km indicator COGs for %s (max rel diff %.2e on %s)",
                      nrow(layer_cat), yr, max_1km_err, worst_1km_band))
      gc(verbose = FALSE)

      ## 4-Level Dual-Hierarchy EU 1 km Cropland area_ha COG (semantic system_label x crop_code)
      h_area <- build_dual_hierarchy_dt(
        dt_alloc_yr,
        id_cols           = c("grid_id", "x_laea_m", "y_laea_m"),
        d1_col            = "system_label",
        d2_col            = "crop_code",
        val_col           = "area_ha",
        grand_name        = "cropland_total_area_ha",
        d1_marginal_fn    = function(s) sprintf("cropland_%s_area_ha", s),
        d2_marginal_fn    = function(c) sprintf("cropland_%s_area_ha", c),
        leaf_fn           = function(s, c) sprintf("cropland_%s_%s_area_ha", s, c),
        tier_order        = c("grand", "d1", "d2", "leaf"),
        skip_singleton_d2 = TRUE,
        closure_tol       = 1e-4
      )
      ref_area_yr <- sum(cell_yr$area_ha, na.rm = TRUE)
      rel_area_tot <- abs(h_area$closure$grand_total - ref_area_yr) / max(abs(ref_area_yr), 1e-9)
      if (rel_area_tot > 1e-4) {
        stop(sprintf("[13_summarise] Cropland area hierarchy Grand Total mismatch (%s): %.4e > 1e-4", yr, rel_area_tot), call. = FALSE)
      }
      h_area_cog <- file.path(ras_1km_dir, sprintf("%s_cropland_area_ha_hierarchy_europe_1km_%s.tif", RESULT_TAG, yr))
      rasterize_and_write_cog(
        h_area$wide_dt,
        value_cols          = h_area$band_names,
        out_path            = h_area_cog,
        x_col               = "x_laea_m",
        y_col               = "y_laea_m",
        res                 = 1000,
        crs                 = "EPSG:3035",
        datatype            = "FLT4S",
        nodata              = -9999,
        overview_resampling = "AVERAGE",
        blocksize           = 256L,
        predictor           = "2",
        band_units          = "ha"
      )
      rt_h_area <- verify_raster_vs_table(
        h_area_cog, h_area$wide_dt,
        extensive_cols = h_area$band_names,
        rel_tol        = 1e-4,
        band_names     = h_area$band_names
      )
      b_h_area <- h_area$bands_meta
      b_h_area$unit <- "ha"
      write_output_sidecar(
        data_path          = h_area_cog,
        product_name       = "ibiom_cropland_area_ha_hierarchy_europe_1km_cog",
        run_id             = RESULT_TAG,
        nuts0_id           = "EU",
        year               = yr,
        domain             = "cropland",
        spatial_meta       = sp_meta_eu1,
        bands_df           = b_h_area,
        legend_file        = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
        validation_summary = list(
          status                    = "PASS",
          raster_table_max_rel_diff = rt_h_area$max_rel_diff,
          worst_band                = rt_h_area$worst_band,
          closure                   = h_area$closure
        ),
        manifest_path      = manifest_rel
      )
      message(sprintf("  [13_summarise] Exported Cropland area_ha 4-level hierarchy COG (%d bands, %s; max rel diff %.2e)",
                      length(h_area$band_names), yr, rt_h_area$max_rel_diff))
      rm(h_area); gc(verbose = FALSE)

      ## 4-Level Dual-Hierarchy EU 1 km Cropland production_t COG (active crops with finite yield)
      dt_prod <- dt_alloc_yr[
        crop_code != "OthAgr" & !is.na(yield_t_ha) & is.finite(as.numeric(yield_t_ha)) & area_ha > 0
      ][, production_t := as.numeric(area_ha) * as.numeric(yield_t_ha)]
      if (nrow(dt_prod) > 0L && sum(dt_prod$production_t, na.rm = TRUE) > 0) {
        h_prod <- build_dual_hierarchy_dt(
          dt_prod,
          id_cols           = c("grid_id", "x_laea_m", "y_laea_m"),
          d1_col            = "system_label",
          d2_col            = "crop_code",
          val_col           = "production_t",
          grand_name        = "cropland_total_production_t",
          d1_marginal_fn    = function(s) sprintf("cropland_%s_production_t", s),
          d2_marginal_fn    = function(c) sprintf("cropland_%s_production_t", c),
          leaf_fn           = function(s, c) sprintf("cropland_%s_%s_production_t", s, c),
          tier_order        = c("grand", "d1", "d2", "leaf"),
          skip_singleton_d2 = TRUE,
          closure_tol       = 1e-4
        )
        ref_prod_yr <- sum(crop_summary_all[as.character(year) == yr]$final_prod_kt, na.rm = TRUE) * 1000
        rel_prod_tot <- abs(h_prod$closure$grand_total - ref_prod_yr) / max(abs(ref_prod_yr), 1e-9)
        if (rel_prod_tot > 1e-4) {
          stop(sprintf("[13_summarise] Cropland production hierarchy Grand Total mismatch (%s): %.4e > 1e-4", yr, rel_prod_tot), call. = FALSE)
        }
        h_prod_cog <- file.path(ras_1km_dir, sprintf("%s_cropland_production_t_hierarchy_europe_1km_%s.tif", RESULT_TAG, yr))
        rasterize_and_write_cog(
          h_prod$wide_dt,
          value_cols          = h_prod$band_names,
          out_path            = h_prod_cog,
          x_col               = "x_laea_m",
          y_col               = "y_laea_m",
          res                 = 1000,
          crs                 = "EPSG:3035",
          datatype            = "FLT4S",
          nodata              = -9999,
          overview_resampling = "AVERAGE",
          blocksize           = 256L,
          predictor           = "2",
          band_units          = "t"
        )
        rt_h_prod <- verify_raster_vs_table(
          h_prod_cog, h_prod$wide_dt,
          extensive_cols = h_prod$band_names,
          rel_tol        = 1e-4,
          band_names     = h_prod$band_names
        )
        b_h_prod <- h_prod$bands_meta
        b_h_prod$unit <- "t"
        write_output_sidecar(
          data_path          = h_prod_cog,
          product_name       = "ibiom_cropland_production_t_hierarchy_europe_1km_cog",
          run_id             = RESULT_TAG,
          nuts0_id           = "EU",
          year               = yr,
          domain             = "cropland",
          spatial_meta       = sp_meta_eu1,
          bands_df           = b_h_prod,
          legend_file        = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
          validation_summary = list(
            status                    = "PASS",
            raster_table_max_rel_diff = rt_h_prod$max_rel_diff,
            worst_band                = rt_h_prod$worst_band,
            closure                   = h_prod$closure
          ),
          manifest_path      = manifest_rel
        )
        message(sprintf("  [13_summarise] Exported Cropland production_t 4-level hierarchy COG (%d bands, %s; max rel diff %.2e)",
                        length(h_prod$band_names), yr, rt_h_prod$max_rel_diff))
        rm(h_prod)
      }
      rm(dt_prod); gc(verbose = FALSE)

      ## Per-crop x year EU 1 km intensive indicator COGs (Grand area-weighted mean + crop_code bands)
      int_cat_1k <- layer_cat[variable_type != "extensive"]
      dt_act_1k <- dt_alloc_yr[crop_code != "OthAgr" & area_ha > 0, c("grid_id", "crop_code", "area_ha", as.character(int_cat_1k$source_col)), with = FALSE]
      for (l_idx in seq_len(nrow(int_cat_1k))) {
        l_row   <- int_cat_1k[l_idx]
        l_key   <- as.character(l_row$layer_key)
        src_col <- as.character(l_row$source_col)

        sub_ind <- dt_act_1k[!is.na(get(src_col)), .(
          grid_id   = grid_id,
          crop_code = crop_code,
          num__     = as.numeric(get(src_col)) * as.numeric(area_ha),
          den__     = as.numeric(area_ha)
        )]
        if (nrow(sub_ind) == 0L) next
        dt_ind <- sub_ind[, .(num__ = sum(num__), den__ = sum(den__)), by = .(grid_id, crop_code)]
        dt_ind[, val := data.table::fifelse(den__ > 0, num__ / den__, NA_real_)]
        rm(sub_ind)

        ind_wide <- data.table::dcast(dt_ind, grid_id ~ crop_code, value.var = "val", fill = NA_real_)
        crop_cols <- sort(setdiff(names(ind_wide), "grid_id"))
        if (length(crop_cols) == 0L) next
        crop_band_names <- paste0(l_key, "_", crop_cols)
        data.table::setnames(ind_wide, old = crop_cols, new = crop_band_names)

        ind_tbl <- merge(
          cell_yr[, c("grid_id", "x_laea_m", "y_laea_m", l_key), with = FALSE],
          ind_wide,
          by = "grid_id",
          all.x = TRUE
        )
        ind_band_names <- c(l_key, crop_band_names)
        ind_crop_cog <- file.path(ras_1km_dir, sprintf("%s_cropland_%s_by_crop_europe_1km_%s.tif", RESULT_TAG, l_key, yr))
        rasterize_and_write_cog(
          ind_tbl,
          value_cols          = ind_band_names,
          out_path            = ind_crop_cog,
          x_col               = "x_laea_m",
          y_col               = "y_laea_m",
          res                 = 1000,
          crs                 = "EPSG:3035",
          datatype            = as.character(l_row$datatype),
          nodata              = as.numeric(l_row$nodata),
          overview_resampling = as.character(l_row$overview_resampling),
          blocksize           = 256L,
          predictor           = "2",
          band_units          = as.character(l_row$unit)
        )

        sp_meta_ic <- sp_meta_eu1
        sp_meta_ic$datatype            <- as.character(l_row$datatype)
        sp_meta_ic$nodata              <- as.numeric(l_row$nodata)
        sp_meta_ic$overview_resampling <- as.character(l_row$overview_resampling)
        b_df_ic <- data.frame(
          band_index    = seq_along(ind_band_names),
          band_name     = ind_band_names,
          layer_key     = l_key,
          crop_code     = c("ALL", crop_cols),
          unit          = as.character(l_row$unit),
          variable_type = as.character(l_row$variable_type),
          stringsAsFactors = FALSE
        )
        write_output_sidecar(
          data_path          = ind_crop_cog,
          product_name       = paste0("ibiom_cropland_", l_key, "_by_crop_europe_1km_cog"),
          run_id             = RESULT_TAG,
          nuts0_id           = "EU",
          year               = yr,
          domain             = "cropland",
          spatial_meta       = sp_meta_ic,
          bands_df           = b_df_ic,
          legend_file        = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
          validation_summary = list(status = "intensive_area_weighted", n_crop_bands = length(crop_cols)),
          manifest_path      = manifest_rel
        )
        rm(dt_ind, ind_wide, ind_tbl)
      }
      gc(verbose = FALSE)
    }

    if ("100m" %in% out_res_crop) {
      regs_yr <- unique(as.character(country_grid$nuts0_id[as.character(country_grid$year) == yr]))
      ctry_100m_tifs <- file.path(
        out_base_13, "country_res",
        sprintf("%s_cropland_summary_100m_%s_%s.tif", RESULT_TAG, regs_yr, yr)
      )
      for (f100 in ctry_100m_tifs) check_file_hydrated(f100, check_magic = TRUE)

      v_100m <- if (length(ctry_100m_tifs) == 1L) terra::rast(ctry_100m_tifs[1L]) else terra::vrt(ctry_100m_tifs)
      if (!nzchar(terra::crs(v_100m)) || !terra::same.crs(v_100m, "EPSG:3035") || isTRUE(terra::is.rotated(v_100m))) {
        stop(sprintf("[13_summarise] Invalid CRS or rotated 100 m VRT mosaic for year %s", yr), call. = FALSE)
      }
      names(v_100m) <- layer_keys
      ext_eu100 <- terra::ext(v_100m)
      max_100m_err <- 0

      for (l_idx in seq_len(nrow(layer_cat))) {
        l_row        <- layer_cat[l_idx]
        l_key        <- as.character(l_row$layer_key)
        ind_100m_cog <- file.path(ras_100m_dir, sprintf("%s_cropland_%s_europe_100m_%s.tif", RESULT_TAG, l_key, yr))
        r_b100       <- v_100m[[l_idx]]
        names(r_b100) <- l_key
        write_cog_raster(
          r_b100, ind_100m_cog,
          datatype            = as.character(l_row$datatype),
          nodata              = as.numeric(l_row$nodata),
          overview_resampling = as.character(l_row$overview_resampling),
          blocksize           = 256L,
          predictor           = "2",
          band_units          = as.character(l_row$unit)
        )
        val_l100 <- list(status = "intensive_unchecked")
        if (l_key %in% ext_layers) {
          rt_b <- verify_raster_vs_table(ind_100m_cog, cell_yr, extensive_cols = l_key, rel_tol = 1e-4)
          max_100m_err <- rt_b$max_rel_diff
          val_l100 <- list(raster_table_max_rel_diff = rt_b$max_rel_diff, worst_band = l_key, status = "PASS")
        }
        b_df_100 <- data.frame(
          band_index    = 1L,
          band_name     = l_key,
          layer_key     = l_key,
          unit          = as.character(l_row$unit),
          variable_type = as.character(l_row$variable_type),
          stringsAsFactors = FALSE
        )
        write_output_sidecar(
          data_path    = ind_100m_cog,
          product_name = paste0("ibiom_cropland_", l_key, "_europe_100m_cog"),
          run_id       = RESULT_TAG,
          nuts0_id     = "EU",
          year         = yr,
          domain       = "cropland",
          spatial_meta = list(
            crs_epsg            = "EPSG:3035",
            grid_id_col         = "grid_100m_id",
            resolution_m        = c(100, 100),
            extent              = c(ext_eu100[1], ext_eu100[3], ext_eu100[2], ext_eu100[4]),
            nrows               = terra::nrow(v_100m),
            ncols               = terra::ncol(v_100m),
            nodata              = as.numeric(l_row$nodata),
            datatype            = as.character(l_row$datatype),
            layout              = "COG",
            blocksize           = 256L,
            predictor           = 2L,
            overview_resampling = as.character(l_row$overview_resampling)
          ),
          bands_df           = b_df_100,
          legend_file        = if (file.exists(out_layer_cat)) out_layer_cat else NULL,
          validation_summary = val_l100,
          manifest_path      = manifest_rel
        )
        rm(r_b100)
      }
      message(sprintf("  [13_summarise] Exported %d unified EU 100 m indicator COGs for %s (area_ha max rel diff %.2e)",
                      nrow(layer_cat), yr, max_100m_err))
      rm(v_100m); gc(verbose = FALSE)
    }
  }
}

message(sprintf("  [13_summarise] Combined %d country x year files into %s (+ 3 Parquet tables)",
                length(expected_files), agg_path))
