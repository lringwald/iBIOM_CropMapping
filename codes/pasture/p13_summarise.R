##### PASTURE p13: resolve country outputs from explicit country_grid manifest (no globs),
##### assert run_id & key uniqueness, build unified Europe-wide 1 km & 100 m indicator COGs (Option A),
##### reconcile conservation ledger, and save aggregated bundle + Parquets.

library(data.table)
library(dplyr)
library(terra)

expected_files <- vapply(
  seq_len(nrow(country_grid)),
  function(i) pasture_country_rds_path(PASTURE_RESULT_TAG, country_grid$nuts0_id[i], country_grid$year[i]),
  character(1)
)
missing_files <- expected_files[!file.exists(expected_files)]
if (length(missing_files) > 0L) {
  stop(sprintf("[p13] Missing %d expected country output file(s): %s",
               length(missing_files), paste(missing_files, collapse = ", ")))
}

cell_list   <- vector("list", length(expected_files))
lum_list    <- vector("list", length(expected_files))
sp_list     <- vector("list", length(expected_files))
sp_sum_list <- vector("list", length(expected_files))
ctry_list   <- vector("list", length(expected_files))
nuts2_list  <- vector("list", length(expected_files))
n2_gam_list <- vector("list", length(expected_files))
ledger_list <- vector("list", length(expected_files))
fb_list     <- vector("list", length(expected_files))

for (i in seq_along(expected_files)) {
  check_file_hydrated(expected_files[i], check_magic = TRUE)
  pkg <- readRDS(expected_files[i])
  if (!identical(pkg$run_id, PASTURE_RESULT_TAG)) {
    stop(sprintf("[p13] Run ID mismatch in %s: expected '%s', got '%s'.",
                 expected_files[i], PASTURE_RESULT_TAG, pkg$run_id))
  }
  reg <- pkg$nuts0_id
  yr  <- pkg$year

  cell_list[[i]]   <- data.table::as.data.table(pkg$cell_summary)[, `:=`(nuts0_id = reg, year = yr, run_id = pkg$run_id)]
  lum_list[[i]]    <- data.table::as.data.table(pkg$lum_summary)[, `:=`(nuts0_id = reg, year = yr, run_id = pkg$run_id)]
  sp_list[[i]]     <- data.table::as.data.table(pkg$species_lum_alloc)[, `:=`(nuts0_id = reg, year = yr, run_id = pkg$run_id)]
  sp_sum_list[[i]] <- data.table::as.data.table(pkg$species_summary)[, run_id := pkg$run_id]
  ctry_list[[i]]   <- data.table::as.data.table(pkg$country_summary)[, run_id := pkg$run_id]
  nuts2_list[[i]]  <- data.table::as.data.table(pkg$nuts2_summary)[, run_id := pkg$run_id]
  n2_gam_list[[i]] <- if (!is.null(pkg$nuts2_gamma_summary)) data.table::as.data.table(pkg$nuts2_gamma_summary)[, run_id := pkg$run_id] else data.table()
  ledger_list[[i]] <- pkg$ledger
  fb_list[[i]]     <- pkg$fallbacks
  rm(pkg)
}

cell_all        <- rbindlist(cell_list, use.names = TRUE, fill = TRUE)
lum_all         <- rbindlist(lum_list, use.names = TRUE, fill = TRUE)
sp_alloc        <- rbindlist(sp_list, use.names = TRUE, fill = TRUE)
species_all     <- rbindlist(sp_sum_list, use.names = TRUE, fill = TRUE)
country_all     <- rbindlist(ctry_list, use.names = TRUE, fill = TRUE)
nuts2_all       <- rbindlist(nuts2_list, use.names = TRUE, fill = TRUE)
nuts2_gamma_all <- rbindlist(n2_gam_list, use.names = TRUE, fill = TRUE)
ledger_all    <- rbindlist(c(
  if (exists("manifest_ledger", inherits = TRUE) && length(manifest_ledger) > 0L) list(rbindlist(manifest_ledger, use.names = TRUE, fill = TRUE)) else NULL,
  ledger_list
), use.names = TRUE, fill = TRUE)
fallbacks_all <- rbindlist(c(
  if (exists("manifest_fallbacks", inherits = TRUE) && length(manifest_fallbacks) > 0L) list(rbindlist(manifest_fallbacks, use.names = TRUE, fill = TRUE)) else NULL,
  fb_list
), use.names = TRUE, fill = TRUE)
rm(cell_list, lum_list, sp_list, sp_sum_list, ctry_list, nuts2_list, n2_gam_list, ledger_list, fb_list)

assert_contract(cell_all,    "p13/cell_all",    key_cols = c("nuts0_id", "year", "grid_id"))
assert_contract(lum_all,     "p13/lum_all",     key_cols = c("nuts0_id", "year", "grid_id", "lum_class"))
assert_contract(sp_alloc,    "p13/sp_alloc",    key_cols = c("nuts0_id", "year", "grid_id", "lum_class", "species"))
assert_contract(species_all, "p13/species_all", key_cols = c("nuts0_id", "year", "species"))
assert_contract(country_all, "p13/country_all", key_cols = c("nuts0_id", "year"))

grass_cls_tbl <- if (exists("lum_grass_legend", inherits = TRUE) && is.data.frame(lum_grass_legend) &&
                        "system_label" %in% names(lum_grass_legend)) {
  data.table::as.data.table(lum_grass_legend)
} else {
  grass_cls_path <- if (exists("lum_grass_classes_csv", inherits = TRUE) && file.exists(lum_grass_classes_csv)) {
    lum_grass_classes_csv
  } else {
    "codes/support/dictionaries/lum_grass_classes.csv"
  }
  load_lookup_csv(grass_cls_path, req_cols = c("lum_class", "system_label"), key_cols = "lum_class")
}
lum_sys_map <- stats::setNames(as.character(grass_cls_tbl$system_label), as.character(as.integer(grass_cls_tbl$lum_class)))
attach_grass_sys <- function(dt) {
  lc_chr <- as.character(as.integer(dt$lum_class))
  bad_lc <- unique(lc_chr[!(lc_chr %in% names(lum_sys_map))])
  if (length(bad_lc) > 0L) {
    stop(sprintf("[p13] Unmapped lum_class value(s) missing from lum_grass_classes.csv: %s",
                 paste(bad_lc, collapse = ", ")))
  }
  dt[, system_label := unname(lum_sys_map[lc_chr])]
  dt
}
attach_grass_sys(lum_all)
attach_grass_sys(sp_alloc)

stopifnot(abs(sum(cell_all$area_ha) - sum(lum_all$area_ha)) <= 1e-6 * sum(lum_all$area_ha))
stopifnot(abs(sum(cell_all$co2_soc_t) - sum(lum_all$co2_soc_t)) <= 1e-6 * max(1, sum(abs(lum_all$co2_soc_t))))
stopifnot(abs(sum(cell_all$lsu_total) - sum(sp_alloc$lsu)) <= 1e-6 * sum(sp_alloc$lsu))

out_base_p13 <- file.path(get_output_dir(), PASTURE_RESULT_TAG)
out_band_cat <- file.path(out_base_p13, "pasture_band_catalogue.csv")
if (!file.exists(out_band_cat) && file.exists(pasture_band_catalogue_csv)) {
  copy_file_atomic(pasture_band_catalogue_csv, out_band_cat)
}
manifest_rel <- file.path(out_base_p13, "pasture_run_manifest.json")

## Option A: unified Europe-wide single-band 1 km & 100 m indicator COGs + 4-level Livestock hierarchies
band_cat_p13 <- if (exists("band_catalogue", inherits = TRUE) && is.data.frame(band_catalogue) &&
                     all(c("band_index", "band_name", "variable_type", "unit", "datatype", "nodata", "overview_resampling") %in% names(band_catalogue))) {
  data.table::copy(data.table::as.data.table(band_catalogue))[order(band_index)]
} else {
  load_lookup_csv(
    pasture_band_catalogue_csv,
    req_cols = c("band_index", "band_name", "variable_type", "unit", "datatype", "nodata", "overview_resampling"),
    key_cols = "band_name"
  )[order(band_index)]
}
band_cols    <- as.character(band_cat_p13$band_name)
ext_bands    <- as.character(band_cat_p13[variable_type == "extensive"]$band_name)
out_res_past <- if (exists("OUTPUT_RESOLUTION", inherits = TRUE)) tolower(OUTPUT_RESOLUTION) else "1km"

if (exists("EXPORT_PASTURE_SPATIAL", inherits = TRUE) && isTRUE(EXPORT_PASTURE_SPATIAL)) {
  ras_dir      <- file.path(out_base_p13, "raster_res")
  ras_1km_dir  <- file.path(ras_dir, "1km")
  ras_100m_dir <- file.path(ras_dir, "100m")
  dir.create(ras_1km_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(ras_100m_dir, recursive = TRUE, showWarnings = FALSE)

  eu_ledger_list <- list()
  run_yrs_chr    <- sort(unique(as.character(cell_all$year)))

  for (yr in run_yrs_chr) {
    dt_yr <- cell_all[as.character(year) == yr]
    if (nrow(dt_yr) == 0L) next

    ## 1. Single-band Europe-wide 1 km indicator COGs (+ 4-level semantic Livestock LSU & heads hierarchies)
    if ("1km" %in% out_res_past) {
      max_1km_err    <- 0
      worst_1km_band <- ext_bands[1L]
      sp_meta_eu1    <- NULL

      for (b_idx in seq_len(nrow(band_cat_p13))) {
        b_row       <- band_cat_p13[b_idx]
        b_nm        <- as.character(b_row$band_name)
        is_ext_b    <- b_nm %in% ext_bands
        ind_1km_cog <- file.path(ras_1km_dir, sprintf("%s_pasture_%s_europe_1km_%s.tif", PASTURE_RESULT_TAG, b_nm, yr))
        r_b1        <- rasterize_and_write_cog(
          dt_yr,
          value_cols          = b_nm,
          out_path            = ind_1km_cog,
          x_col               = "x_laea_m",
          y_col               = "y_laea_m",
          res                 = 1000,
          crs                 = "EPSG:3035",
          datatype            = as.character(b_row$datatype),
          nodata              = as.numeric(b_row$nodata),
          overview_resampling = as.character(b_row$overview_resampling),
          blocksize           = 256L,
          predictor           = "2",
          band_units          = as.character(b_row$unit),
          verify_table        = if (is_ext_b) dt_yr else NULL,
          verify_cols         = if (is_ext_b) b_nm else NULL,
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
        val_b1 <- if (is_ext_b) {
          rt_b1 <- .get_last_cog_verify(ind_1km_cog)
          if (is.null(rt_b1)) rt_b1 <- verify_raster_vs_table(ind_1km_cog, dt_yr, extensive_cols = b_nm, rel_tol = 1e-4)
          if (rt_b1$max_rel_diff >= max_1km_err) {
            max_1km_err    <- rt_b1$max_rel_diff
            worst_1km_band <- b_nm
          }
          list(raster_table_max_rel_diff = rt_b1$max_rel_diff, worst_band = b_nm, status = "PASS")
        } else {
          list(status = "intensive_unchecked")
        }
        sp_meta_b1 <- sp_meta_eu1
        sp_meta_b1$datatype            <- as.character(b_row$datatype)
        sp_meta_b1$nodata              <- as.numeric(b_row$nodata)
        sp_meta_b1$overview_resampling <- as.character(b_row$overview_resampling)
        b_df_ind <- as.data.frame(b_row)
        b_df_ind$band_index <- 1L
        write_output_sidecar(
          data_path          = ind_1km_cog,
          product_name       = paste0("ibiom_pasture_", b_nm, "_europe_1km_cog"),
          run_id             = PASTURE_RESULT_TAG,
          nuts0_id           = "EU",
          year               = yr,
          domain             = "pasture",
          spatial_meta       = sp_meta_b1,
          bands_df           = b_df_ind,
          legend_file        = if (file.exists(out_band_cat)) out_band_cat else NULL,
          validation_summary = val_b1,
          manifest_path      = manifest_rel
        )
        rm(r_b1)
      }
      eu_ledger_list[[length(eu_ledger_list) + 1L]] <- new_ledger_entry(
        "p13_eu_raster_check_1km", "EU", yr,
        paste0("eu_1km_vs_table_", worst_1km_band), "rel_diff",
        max_1km_err, 0,
        sprintf("All %d extensive EU 1 km FLT4S indicator COGs match cell_all (max rel diff %.2e on %s)",
                length(ext_bands), max_1km_err, worst_1km_band)
      )
      message(sprintf("  [p13] Exported %d single-band EU 1 km indicator COGs for %s (max rel diff %.2e on %s)",
                      nrow(band_cat_p13), yr, max_1km_err, worst_1km_band))
      gc(verbose = FALSE)

      ## 4-Level Dual-Hierarchy EU 1 km Livestock COGs (LSU & heads: semantic system_label x species)
      sp_yr <- sp_alloc[as.character(year) == yr]
      if (nrow(sp_yr) > 0L) {
        if (!all(c("x_laea_m", "y_laea_m") %in% names(sp_yr)) || anyNA(sp_yr$x_laea_m) || anyNA(sp_yr$y_laea_m)) {
          stop(sprintf("[p13] sp_alloc is missing valid x_laea_m/y_laea_m coordinates for year %s.", yr))
        }

        hier_metrics <- list(
          list(col = "lsu",   suffix = "lsu",   unit = "LSU",   ref_total = sum(dt_yr$lsu_total, na.rm = TRUE)),
          list(col = "heads", suffix = "heads", unit = "heads", ref_total = sum(dt_yr$heads_total, na.rm = TRUE))
        )
        for (hm in hier_metrics) {
          h_lsk <- build_dual_hierarchy_dt(
            sp_yr,
            id_cols           = c("grid_id", "x_laea_m", "y_laea_m"),
            d1_col            = "system_label",
            d2_col            = "species",
            val_col           = hm$col,
            grand_name        = sprintf("livestock_total_%s", hm$suffix),
            d1_marginal_fn    = function(s) sprintf("livestock_%s_%s", s, hm$suffix),
            d2_marginal_fn    = function(a) sprintf("livestock_%s_%s", a, hm$suffix),
            leaf_fn           = function(s, a) sprintf("livestock_%s_%s_%s", s, a, hm$suffix),
            tier_order        = c("grand", "d2", "d1", "leaf"),
            skip_singleton_d2 = FALSE,
            closure_tol       = 1e-4
          )
          rel_h_tot <- abs(h_lsk$closure$grand_total - hm$ref_total) / max(abs(hm$ref_total), 1e-9)
          if (rel_h_tot > 1e-4) {
            stop(sprintf("[p13] Livestock %s hierarchy Grand Total mismatch (%s): %.4e > 1e-4",
                         hm$suffix, yr, rel_h_tot), call. = FALSE)
          }

          hier_cog <- file.path(ras_1km_dir, sprintf("%s_livestock_%s_hierarchy_europe_1km_%s.tif", PASTURE_RESULT_TAG, hm$suffix, yr))
          rasterize_and_write_cog(
            h_lsk$wide_dt,
            value_cols          = h_lsk$band_names,
            out_path            = hier_cog,
            x_col               = "x_laea_m",
            y_col               = "y_laea_m",
            res                 = 1000,
            crs                 = "EPSG:3035",
            datatype            = "FLT4S",
            nodata              = -9999,
            overview_resampling = "AVERAGE",
            blocksize           = 256L,
            predictor           = "2",
            band_units          = hm$unit
          )
          rt_h <- verify_raster_vs_table(
            hier_cog, h_lsk$wide_dt,
            extensive_cols = h_lsk$band_names,
            rel_tol        = 1e-4,
            band_names     = h_lsk$band_names
          )
          eu_ledger_list[[length(eu_ledger_list) + 1L]] <- new_ledger_entry(
            "p13_livestock_hierarchy_1km", "EU", yr,
            paste0(hm$suffix, "_", rt_h$worst_band), "rel_diff",
            rt_h$max_rel_diff, 0,
            sprintf("Livestock %s 4-level hierarchy (%d bands) matches table & Grand Total (max rel diff %.2e on %s)",
                    hm$suffix, length(h_lsk$band_names), rt_h$max_rel_diff, rt_h$worst_band)
          )

          b_h_lsk <- h_lsk$bands_meta
          b_h_lsk$unit <- hm$unit
          write_output_sidecar(
            data_path          = hier_cog,
            product_name       = paste0("ibiom_livestock_", hm$suffix, "_hierarchy_europe_1km_cog"),
            run_id             = PASTURE_RESULT_TAG,
            nuts0_id           = "EU",
            year               = yr,
            domain             = "pasture",
            spatial_meta       = sp_meta_eu1,
            bands_df           = b_h_lsk,
            legend_file        = if (file.exists(out_band_cat)) out_band_cat else NULL,
            validation_summary = list(
              status                    = "PASS",
              raster_table_max_rel_diff = rt_h$max_rel_diff,
              worst_band                = rt_h$worst_band,
              closure                   = h_lsk$closure
            ),
            manifest_path      = manifest_rel
          )
          message(sprintf("  [p13] Exported Livestock %s 4-level hierarchy COG (%d bands, %s; max rel diff %.2e)",
                          hm$suffix, length(h_lsk$band_names), yr, rt_h$max_rel_diff))
          rm(h_lsk)
        }
      }
      rm(sp_yr); gc(verbose = FALSE)
    }

    ## 2. Unified Europe-wide 100 m single-band indicator COGs (via GDAL VRT over country 100 m COGs)
    if ("100m" %in% out_res_past) {
      regs_yr <- unique(as.character(country_all[as.character(year) == yr]$nuts0_id))
      ctry_100m_tifs <- file.path(
        out_base_p13, "country_res",
        sprintf("%s_pasture_100m_%s_%s.tif", PASTURE_RESULT_TAG, regs_yr, yr)
      )
      for (f100 in ctry_100m_tifs) check_file_hydrated(f100, check_magic = TRUE)

      v_100m <- if (length(ctry_100m_tifs) == 1L) terra::rast(ctry_100m_tifs[1L]) else terra::vrt(ctry_100m_tifs)
      if (!nzchar(terra::crs(v_100m)) || !terra::same.crs(v_100m, "EPSG:3035") || isTRUE(terra::is.rotated(v_100m))) {
        stop(sprintf("[p13] Invalid CRS or rotated 100 m VRT mosaic for year %s", yr), call. = FALSE)
      }
      names(v_100m) <- band_cols
      ext_eu100 <- terra::ext(v_100m)

      max_100m_err    <- 0
      worst_100m_band <- ext_bands[1L]

      for (b_idx in seq_len(nrow(band_cat_p13))) {
        b_row        <- band_cat_p13[b_idx]
        b_nm         <- as.character(b_row$band_name)
        ind_100m_cog <- file.path(ras_100m_dir, sprintf("%s_pasture_%s_europe_100m_%s.tif", PASTURE_RESULT_TAG, b_nm, yr))
        r_b100       <- v_100m[[b_idx]]
        names(r_b100) <- b_nm
        write_cog_raster(
          r_b100, ind_100m_cog,
          datatype            = as.character(b_row$datatype),
          nodata              = as.numeric(b_row$nodata),
          overview_resampling = as.character(b_row$overview_resampling),
          blocksize           = 256L,
          predictor           = "2",
          band_units          = as.character(b_row$unit)
        )

        val_b100 <- list(status = "intensive_unchecked")
        if (b_nm %in% ext_bands) {
          rt_b <- verify_raster_vs_table(ind_100m_cog, dt_yr, extensive_cols = b_nm, rel_tol = 1e-4)
          if (rt_b$max_rel_diff >= max_100m_err) {
            max_100m_err    <- rt_b$max_rel_diff
            worst_100m_band <- b_nm
          }
          val_b100 <- list(raster_table_max_rel_diff = rt_b$max_rel_diff, worst_band = b_nm, status = "PASS")
        }

        b_df_100 <- as.data.frame(b_row)
        b_df_100$band_index <- 1L
        write_output_sidecar(
          data_path    = ind_100m_cog,
          product_name = paste0("ibiom_pasture_", b_nm, "_europe_100m_cog"),
          run_id       = PASTURE_RESULT_TAG,
          nuts0_id     = "EU",
          year         = yr,
          domain       = "pasture",
          spatial_meta = list(
            crs_epsg            = "EPSG:3035",
            grid_id_col         = "grid_100m_id",
            resolution_m        = c(100, 100),
            extent              = c(ext_eu100[1], ext_eu100[3], ext_eu100[2], ext_eu100[4]),
            nrows               = terra::nrow(v_100m),
            ncols               = terra::ncol(v_100m),
            nodata              = as.numeric(b_row$nodata),
            datatype            = as.character(b_row$datatype),
            layout              = "COG",
            blocksize           = 256L,
            predictor           = 2L,
            overview_resampling = as.character(b_row$overview_resampling)
          ),
          bands_df           = b_df_100,
          legend_file        = if (file.exists(out_band_cat)) out_band_cat else NULL,
          validation_summary = val_b100,
          manifest_path      = manifest_rel
        )
        rm(r_b100)
      }

      eu_ledger_list[[length(eu_ledger_list) + 1L]] <- new_ledger_entry(
        "p13_eu_raster_check_100m", "EU", yr,
        paste0("eu_100m_vs_table_", worst_100m_band), "rel_diff",
        max_100m_err, 0,
        sprintf("All %d extensive EU 100 m FLT4S indicator COGs match cell_all (max rel diff %.2e on %s)",
                length(ext_bands), max_100m_err, worst_100m_band)
      )
      message(sprintf("  [p13] Exported %d unified EU 100 m indicator COGs for %s (max rel diff %.2e on %s)",
                      nrow(band_cat_p13), yr, max_100m_err, worst_100m_band))
      rm(v_100m); gc(verbose = FALSE)
    }
  }

  if (length(eu_ledger_list) > 0L) {
    ledger_all <- rbindlist(c(list(ledger_all), eu_ledger_list), use.names = TRUE, fill = TRUE)
  }
}

agg_dir  <- file.path(out_base_p13, "aggregated")
dir.create(agg_dir, recursive = TRUE, showWarnings = FALSE)
agg_path <- file.path(agg_dir, sprintf("%s_pasture_aggregated.rds", PASTURE_RESULT_TAG))
agg_bundle <- list(
  run_id          = PASTURE_RESULT_TAG,
  cell_all        = cell_all,
  lum_all         = lum_all,
  species_alloc   = sp_alloc,
  species_all     = species_all,
  country_all     = country_all,
  nuts2_all       = nuts2_all,
  nuts2_gamma_all = nuts2_gamma_all,
  ledger          = ledger_all,
  fallbacks       = fallbacks_all
)
write_agg_rds_p13 <- !exists("KEEP_INTERMEDIATES", inherits = TRUE) || isTRUE(KEEP_INTERMEDIATES) ||
                     (exists("SKIP_EXISTING", inherits = TRUE) && isTRUE(SKIP_EXISTING))
if (write_agg_rds_p13) {
  save_rds_atomic(agg_bundle, agg_path)
}

pq_tables <- list(
  cell_all        = cell_all,
  lum_all         = lum_all,
  species_alloc   = sp_alloc,
  species_summary = species_all,
  country_summary = country_all,
  nuts2_summary   = nuts2_all,
  nuts2_gamma     = nuts2_gamma_all
)
pq_unit_meta <- list(
  cell_all        = list(grid_id_col = "grid_id"),
  lum_all         = list(grid_id_col = "grid_id"),
  species_alloc   = list(grid_id_col = "grid_id"),
  species_summary = list(unit_id = "nuts0_id x species"),
  country_summary = list(unit_id = "nuts0_id"),
  nuts2_summary   = list(unit_id = "nuts2_id x species"),
  nuts2_gamma     = list(unit_id = "nuts2_id")
)
yrs_str <- paste(sort(unique(country_all$year)), collapse = ",")

for (nm in names(pq_tables)) {
  pq_f <- file.path(agg_dir, sprintf("%s_pasture_%s.parquet", PASTURE_RESULT_TAG, nm))
  save_parquet_atomic(pq_tables[[nm]], pq_f)
  sp_meta_nm <- c(list(crs_epsg = "EPSG:3035"), pq_unit_meta[[nm]], list(n_rows = nrow(pq_tables[[nm]])))
  write_output_sidecar(
    data_path     = pq_f,
    product_name  = paste0("pasture_aggregated_", nm),
    run_id        = PASTURE_RESULT_TAG,
    year          = yrs_str,
    domain        = "pasture",
    spatial_meta  = sp_meta_nm,
    legend_file   = if (file.exists(out_band_cat)) out_band_cat else NULL,
    manifest_path = manifest_rel
  )
}

message(sprintf("  [p13] Combined %d country x year files into %s (7 Parquet tables%s)",
                length(expected_files), agg_dir, if (write_agg_rds_p13) " + aggregated RDS" else ""))
