##### PASTURE p12: spatial exports (COG FLT4S + NAflag=-9999, GPKG, Parquet),
##### raster-to-table double-precision check, 9-group JSON sidecars, and atomic country RDS

library(terra)
library(sf)

sp_summary <- alloc_sp[, .(
  lsu_alloc                  = sum(lsu),
  heads_alloc                = sum(heads),
  milk_t_alloc               = sum(milk_t),
  meat_t_alloc               = sum(meat_t),
  ch4_enteric_t              = sum(ch4_enteric_t),
  ch4_manure_mgt_t           = sum(ch4_manure_mgt_t),
  ch4_enteric_fao_t          = sum(ch4_enteric_fao_t),
  ch4_manure_mgt_fao_t       = sum(ch4_manure_mgt_fao_t),
  ch4_enteric_unfccc_t       = if (all(is.na(ch4_enteric_unfccc_t))) NA_real_ else sum(ch4_enteric_unfccc_t, na.rm = TRUE),
  ch4_manure_mgt_unfccc_t    = if (all(is.na(ch4_manure_mgt_unfccc_t))) NA_real_ else sum(ch4_manure_mgt_unfccc_t, na.rm = TRUE),
  n2o_manure_mgt_total_t     = sum(n2o_manure_mgt_total_t),
  n2o_pasture_prp_total_t    = sum(n2o_pasture_prp_total_t),
  n2o_manure_applied_total_t = sum(n2o_manure_applied_total_t),
  n_excreted_total_kg        = sum(n_excreted_total_kg),
  n_left_on_pasture_kg       = sum(n_left_on_pasture_kg),
  n_applied_soils_kg         = sum(n_applied_soils_kg),
  ghg_livestock_co2e_t       = sum(ghg_livestock_co2e_t)
), by = species]

sp_summary <- merge(
  sp_summary,
  curr_accounts[, .(species, heads_target = heads, lsu_target = lsu, milk_t_target = milk_t, meat_t_target = meat_t,
                    ch4_enteric_target_t = ch4_enteric_t, ch4_manure_mgt_target_t = ch4_manure_mgt_t)],
  by = "species", all.x = TRUE
)
sp_summary[, `:=`(nuts0_id = curr_nuts0, year = curr_year)]

mfa_grazed <- if (nrow(curr_eurostat_mfa) > 0L) curr_eurostat_mfa$mfa_grazed_biomass_dm_t[1L] else NA_real_
mfa_fodder <- if (nrow(curr_eurostat_mfa) > 0L) curr_eurostat_mfa$mfa_fodder_crops_dm_t[1L] else NA_real_

grazed_classes <- if (exists("lum_grass_legend", inherits = TRUE) && "grazing_mode" %in% names(lum_grass_legend)) {
  as.integer(lum_grass_legend[grazing_mode == "grazed"]$lum_class)
} else {
  c(15:18, 23:25)
}
direct_forage_dm <- sum(lum_summary[lum_class %in% grazed_classes]$forage_dm_t)
mown_forage_dm   <- sum(lum_summary[!(lum_class %in% grazed_classes)]$forage_dm_t)

country_meta_row <- data.table(
  nuts0_id                   = curr_nuts0,
  country_label              = country_label,
  year                       = curr_year,
  pasture_area_ha            = sum(cell_summary$area_ha),
  forage_dm_t                = sum(cell_summary$forage_dm_t),
  direct_pasture_forage_dm_t = direct_forage_dm,
  mown_grass_forage_dm_t     = mown_forage_dm,
  mean_yldf_t_dm_ha          = sum(cell_summary$forage_dm_t) / sum(cell_summary$area_ha),
  lsu_total                  = sum(cell_summary$lsu_total),
  grazing_feed_coef_t_dm_lsu = grazing_feed_coef_t_dm_lsu,
  direct_grazing_coef_t_lsu  = direct_forage_dm / sum(cell_summary$lsu_total),
  mfa_grazed_dm_t            = mfa_grazed,
  mfa_fodder_dm_t            = mfa_fodder,
  mfa_grazed_per_lsu         = if (!is.na(mfa_grazed)) mfa_grazed / sum(cell_summary$lsu_total) else NA_real_,
  co2_soc_t                  = sum(cell_summary$co2_soc_t),
  n2o_synth_fert_total_t     = sum(cell_summary$n2o_synth_fert_total_t),
  n2o_epic_raw_nfert_diag_t  = sum(lum_summary$n2o_epic_raw_nfert_diag_t),
  ghg_livestock_co2e_t       = sum(cell_summary$ghg_livestock_co2e_t),
  ghg_pasture_soil_co2e_t    = sum(cell_summary$ghg_pasture_soil_co2e_t),
  ghg_total_co2e_t           = sum(cell_summary$ghg_total_co2e_t),
  eurostat_lsk_prior_cov     = eurostat_lsk_cov_share,
  prior_kl_div               = if (exists("prior_kl_div", inherits = TRUE)) prior_kl_div else NA_real_,
  epic_imputed_area_share    = imp_share,
  ipf_stop_reason            = ipf_res$stop_reason,
  ipf_iterations             = ipf_res$iterations,
  gamma_level                = if (exists("GAMMA_LEVEL", inherits = TRUE)) tolower(as.character(GAMMA_LEVEL)[1L]) else "nuts0",
  gwp_version                = GWP_VERSION,
  lum_file                   = if (exists("curr_lum_source", inherits = TRUE)) curr_lum_source$basename else basename(lum_file),
  unmanaged_grass_ha         = if (exists("curr_lum_source", inherits = TRUE)) curr_lum_source$unmanaged_grass_ha else NA_real_,
  heterogeneous_grass_ha     = if (exists("curr_lum_source", inherits = TRUE)) curr_lum_source$heterogeneous_grass_ha else NA_real_,
  leftover_grass_ha          = if (exists("curr_lum_source", inherits = TRUE)) curr_lum_source$leftover_grass_ha else NA_real_,
  raster_table_max_rel_diff  = NA_real_
)

nuts2_summary <- alloc_sp[, .(
  lsu                  = sum(lsu),
  heads                = sum(heads),
  milk_t               = sum(milk_t),
  meat_t               = sum(meat_t),
  ghg_livestock_co2e_t = sum(ghg_livestock_co2e_t)
), by = .(nuts2_id, species)]
nuts2_summary[, `:=`(nuts0_id = curr_nuts0, year = curr_year)]

band_cols <- band_catalogue[order(band_index)]$band_name
missing_bands <- setdiff(band_cols, names(cell_summary))
if (length(missing_bands) > 0L) {
  stop(sprintf("[p12] Raster band catalogue mismatch (%s %s): missing columns %s",
               curr_nuts0, curr_year, paste(missing_bands, collapse = ", ")))
}

out_base_p12 <- file.path(get_output_dir(), PASTURE_RESULT_TAG)
manifest_rel <- file.path(out_base_p12, "pasture_run_manifest.json")
out_band_cat <- file.path(out_base_p12, "pasture_band_catalogue.csv")
if (!file.exists(out_band_cat)) copy_file_atomic(pasture_band_catalogue_csv, out_band_cat)
out_res_past <- if (exists("OUTPUT_RESOLUTION", inherits = TRUE)) tolower(OUTPUT_RESOLUTION) else "1km"
keep_interm_p12 <- !exists("KEEP_INTERMEDIATES", inherits = TRUE) || isTRUE(KEEP_INTERMEDIATES)

if (isTRUE(EXPORT_PASTURE_SPATIAL)) {
  c_dir <- file.path(out_base_p12, "country_res")
  dir.create(c_dir, recursive = TRUE, showWarnings = FALSE)
  ext_bands <- band_catalogue[variable_type == "extensive"]$band_name

  if ("1km" %in% out_res_past) {
    ## 1. Optional per-country stacked 28-band FLT4S COG (opt-in; Option A EU COGs are always built in p13)
    if (exists("EXPORT_COUNTRY_1KM_MULTIBAND_COG", inherits = TRUE) && isTRUE(EXPORT_COUNTRY_1KM_MULTIBAND_COG)) {
      band_ord <- band_catalogue[order(band_index)]
      r_stack  <- rasterize_1km_grid_dt(cell_summary, value_cols = band_cols, res = 1000, crs = "EPSG:3035")
      cog_path <- file.path(c_dir, sprintf("%s_pasture_1km_%s_%s.tif", PASTURE_RESULT_TAG, curr_nuts0, curr_year))
      write_cog_raster(
        r_stack, cog_path,
        datatype            = "FLT4S",
        nodata              = -9999,
        overview_resampling = "AVERAGE",
        blocksize           = 256L,
        predictor           = "2",
        band_units          = as.character(band_ord$unit)
      )

      rt_res      <- verify_raster_vs_table(cog_path, cell_summary, extensive_cols = ext_bands, rel_tol = 1e-4)
      max_rt_err  <- rt_res$max_rel_diff
      max_rt_band <- rt_res$worst_band

      country_meta_row[, raster_table_max_rel_diff := max_rt_err]
      curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
        "p12_raster_check", curr_nuts0, curr_year,
        paste0("cog_vs_table_", max_rt_band), "rel_diff",
        max_rt_err, 0,
        sprintf("All %d extensive FLT4S COG bands match cell_summary (max rel diff %.2e on %s)",
                length(ext_bands), max_rt_err, max_rt_band)
      )

      ext_r <- terra::ext(r_stack)
      sp_meta_cog <- list(
        crs_epsg            = "EPSG:3035",
        grid_id_col         = "grid_id",
        resolution_m        = c(1000, 1000),
        extent              = c(ext_r[1], ext_r[3], ext_r[2], ext_r[4]),
        nrows               = terra::nrow(r_stack),
        ncols               = terra::ncol(r_stack),
        nodata              = -9999,
        datatype            = "FLT4S",
        layout              = "COG",
        blocksize           = 256L,
        predictor           = 2L,
        overview_resampling = "AVERAGE"
      )
      write_output_sidecar(
        data_path          = cog_path,
        product_name       = "ibiom_pasture_livestock_1km_cog",
        run_id             = PASTURE_RESULT_TAG,
        nuts0_id           = curr_nuts0,
        year               = curr_year,
        domain             = "pasture",
        spatial_meta       = sp_meta_cog,
        bands_df           = band_catalogue,
        legend_file        = out_band_cat,
        validation_summary = list(raster_table_max_rel_diff = max_rt_err, worst_band = max_rt_band, status = "PASS"),
        manifest_path      = manifest_rel
      )
      rm(r_stack)
    }

    ## 2. Optional GPKG (1 km cell centroids in EPSG:3035, atomic temp -> rename + sidecar)
    if (exists("EXPORT_COUNTRY_GPKG", inherits = TRUE) && isTRUE(EXPORT_COUNTRY_GPKG)) {
      gpkg_sf <- sf::st_as_sf(
        cell_summary[, c("grid_id", "x_laea_m", "y_laea_m", "simu_id", "nuts2_id", band_cols), with = FALSE] %>%
          dplyr::mutate(x_center = x_laea_m + 500, y_center = y_laea_m + 500),
        coords = c("x_center", "y_center"),
        crs = 3035
      )
      gpkg_path <- file.path(c_dir, sprintf("%s_pasture_1km_%s_%s.gpkg", PASTURE_RESULT_TAG, curr_nuts0, curr_year))
      write_gpkg_atomic(gpkg_sf, gpkg_path, label = "p12-GPKG")
      write_output_sidecar(
        data_path     = gpkg_path,
        product_name  = "ibiom_pasture_livestock_1km_gpkg",
        run_id        = PASTURE_RESULT_TAG,
        nuts0_id      = curr_nuts0,
        year          = curr_year,
        domain        = "pasture",
        spatial_meta  = list(crs_epsg = "EPSG:3035", grid_id_col = "grid_id", geometry = "Point (1 km centroid)", n_features = nrow(gpkg_sf)),
        bands_df      = band_catalogue,
        legend_file   = out_band_cat,
        manifest_path = manifest_rel
      )
    }

    ## 3. Canonical Tabular Parquet via arrow (intermediate unless KEEP_INTERMEDIATES=TRUE; EU Parquets live in aggregated/)
    if (keep_interm_p12) {
      pq_path <- file.path(c_dir, sprintf("%s_pasture_1km_%s_%s.parquet", PASTURE_RESULT_TAG, curr_nuts0, curr_year))
      save_parquet_atomic(cell_summary, pq_path)
      write_output_sidecar(
        data_path     = pq_path,
        product_name  = "ibiom_pasture_livestock_1km_parquet",
        run_id        = PASTURE_RESULT_TAG,
        nuts0_id      = curr_nuts0,
        year          = curr_year,
        domain        = "pasture",
        spatial_meta  = list(crs_epsg = "EPSG:3035", grid_id_col = "grid_id", n_rows = nrow(cell_summary)),
        bands_df      = band_catalogue,
        legend_file   = out_band_cat,
        manifest_path = manifest_rel
      )
    }
  }

  ## 4. 100 m Pasture & Livestock Exports (when requested via OUTPUT_RESOLUTION)
  if ("100m" %in% out_res_past) {
    if (!exists("curr_pasture_pixels_100m", inherits = TRUE) || is.null(curr_pasture_pixels_100m) || nrow(curr_pasture_pixels_100m) == 0L) {
      stop("[p12] OUTPUT_RESOLUTION includes '100m', but curr_pasture_pixels_100m was not extracted in stage p05.")
    }
    px_out <- disaggregate_pasture_1km_to_100m(curr_pasture_pixels_100m, lum_summary, band_catalogue)

    if (exists("EXPORT_COUNTRY_100M_PARQUET", inherits = TRUE) && isTRUE(EXPORT_COUNTRY_100M_PARQUET)) {
      pq_100_path <- file.path(c_dir, sprintf("%s_pasture_100m_%s_%s.parquet", PASTURE_RESULT_TAG, curr_nuts0, curr_year))
      save_parquet_atomic(px_out, pq_100_path)
      write_output_sidecar(
        data_path     = pq_100_path,
        product_name  = "ibiom_pasture_livestock_100m_parquet",
        run_id        = PASTURE_RESULT_TAG,
        nuts0_id      = curr_nuts0,
        year          = curr_year,
        domain        = "pasture",
        spatial_meta  = list(
          crs_epsg      = "EPSG:3035",
          grid_id_col   = "grid_100m_id",
          parent_id_col = "grid_id",
          resolution_m  = c(100, 100),
          n_rows        = nrow(px_out)
        ),
        bands_df      = band_catalogue,
        legend_file   = out_band_cat,
        manifest_path = manifest_rel
      )
    }

    cog_100_path <- file.path(c_dir, sprintf("%s_pasture_100m_%s_%s.tif", PASTURE_RESULT_TAG, curr_nuts0, curr_year))
    r_100 <- rasterize_and_write_cog(
      px_out,
      value_cols          = band_cols,
      out_path            = cog_100_path,
      x_col               = "x_100m_laea_m",
      y_col               = "y_100m_laea_m",
      res                 = 100,
      crs                 = "EPSG:3035",
      datatype            = "FLT4S",
      nodata              = -9999,
      overview_resampling = "AVERAGE",
      blocksize           = 256L,
      predictor           = "2",
      band_units          = as.character(band_catalogue[order(band_index)]$unit)
    )

    rt_100 <- verify_raster_vs_table(cog_100_path, px_out, extensive_cols = ext_bands, rel_tol = 1e-4)
    curr_ledger[[length(curr_ledger) + 1L]] <- new_ledger_entry(
      "p12_raster_check_100m", curr_nuts0, curr_year,
      paste0("cog100m_vs_table_", rt_100$worst_band), "rel_diff",
      rt_100$max_rel_diff, 0,
      sprintf("All %d extensive 100 m FLT4S COG bands match 100 m table (max rel diff %.2e on %s)",
              length(ext_bands), rt_100$max_rel_diff, rt_100$worst_band)
    )
    if (is.na(country_meta_row$raster_table_max_rel_diff)) {
      country_meta_row[, raster_table_max_rel_diff := rt_100$max_rel_diff]
    }

    ext_100 <- terra::ext(r_100)
    write_output_sidecar(
      data_path          = cog_100_path,
      product_name       = "ibiom_pasture_livestock_100m_cog",
      run_id             = PASTURE_RESULT_TAG,
      nuts0_id           = curr_nuts0,
      year               = curr_year,
      domain             = "pasture",
      spatial_meta       = list(
        crs_epsg            = "EPSG:3035",
        grid_id_col         = "grid_100m_id",
        resolution_m        = c(100, 100),
        extent              = c(ext_100[1], ext_100[3], ext_100[2], ext_100[4]),
        nrows               = terra::nrow(r_100),
        ncols               = terra::ncol(r_100),
        nodata              = -9999,
        datatype            = "FLT4S",
        layout              = "COG",
        blocksize           = 256L,
        predictor           = 2L,
        overview_resampling = "AVERAGE"
      ),
      bands_df           = band_catalogue,
      legend_file        = out_band_cat,
      validation_summary = list(raster_table_max_rel_diff = rt_100$max_rel_diff, worst_band = rt_100$worst_band, status = "PASS"),
      manifest_path      = manifest_rel
    )
    rm(px_out, r_100)
  }
}

country_pkg <- list(
  run_id            = PASTURE_RESULT_TAG,
  nuts0_id          = curr_nuts0,
  year              = curr_year,
  cell_summary      = cell_summary,
  lum_summary       = lum_summary,
  species_lum_alloc = alloc_sp,
  species_summary   = sp_summary,
  country_summary   = country_meta_row,
  nuts2_summary     = nuts2_summary,
  nuts2_gamma_summary = if (exists("nuts2_gamma_summary", inherits = TRUE)) nuts2_gamma_summary else NULL,
  lum_source        = if (exists("curr_lum_source", inherits = TRUE)) curr_lum_source else list(file = lum_file, basename = basename(lum_file)),
  ledger            = data.table::rbindlist(curr_ledger, use.names = TRUE, fill = TRUE),
  fallbacks         = if (length(curr_fallbacks) > 0L) data.table::rbindlist(curr_fallbacks, use.names = TRUE, fill = TRUE) else data.table::data.table()
)
save_rds_atomic(country_pkg, res_file, compress = !exists("KEEP_INTERMEDIATES", inherits = TRUE) || isTRUE(KEEP_INTERMEDIATES) || (exists("SKIP_EXISTING", inherits = TRUE) && isTRUE(SKIP_EXISTING)))
