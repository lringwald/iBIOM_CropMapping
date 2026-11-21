##### CODE 12: national spatial exports (COG FLT4S NA=-9999, GPKG, Parquet, 9-group JSON sidecars)
##### + raster-to-table double-precision conservation check (<= 1e-4)
##### Supports multi-resolution output via OUTPUT_RESOLUTION ("1km", "100m", or c("1km", "100m")).

layer_cat <- load_lookup_csv(
  cropland_layer_catalogue_csv,
  req_cols = c("layer_key", "source_col", "variable_type", "value_semantics", "unit", "datatype", "nodata", "overview_resampling")
)

## Attach exact 1 km EPSG:3035 cell origin coordinates to final_alloc
eea_drop <- standardize_spatial_keys(sf::st_drop_geometry(temp_eea))
if (!all(c("x_laea_m", "y_laea_m") %in% names(eea_drop))) {
  cents <- sf::st_coordinates(sf::st_centroid(temp_eea))
  eea_drop[, `:=`(
    x_laea_m = floor(cents[, 1L] / 1000) * 1000,
    y_laea_m = floor(cents[, 2L] / 1000) * 1000
  )]
}
eea_coords <- unique(eea_drop[, .(
  grid_id  = as.character(grid_id),
  x_laea_m = as.numeric(x_laea_m),
  y_laea_m = as.numeric(y_laea_m)
)], by = "grid_id")

if (!all(c("x_laea_m", "y_laea_m") %in% names(final_alloc))) {
  final_alloc <- merge(
    data.table::as.data.table(final_alloc),
    eea_coords,
    by = "grid_id",
    all.x = TRUE
  )
}

raster_table_max_rel_diff <- NA_real_
out_res_crop <- if (exists("OUTPUT_RESOLUTION", inherits = TRUE)) tolower(OUTPUT_RESOLUTION) else "1km"

if (isTRUE(EXPORT_CROPLAND_SPATIAL)) {
  c_dir <- file.path("output", RESULT_TAG, "country_res")
  dir.create(c_dir, recursive = TRUE, showWarnings = FALSE)

  out_layer_cat <- file.path("output", RESULT_TAG, "cropland_layer_catalogue.csv")
  if (!file.exists(out_layer_cat)) {
    file.copy(cropland_layer_catalogue_csv, out_layer_cat, overwrite = TRUE)
  }
  manifest_rel <- file.path("output", RESULT_TAG, "cropland_run_manifest.json")

  if ("1km" %in% out_res_crop) {
    ## 1. Canonical tabular long Parquet (grid_id x crop_code x mgmt_class, both area_km2 & area_ha)
    pq_long_path <- file.path(c_dir, sprintf("%s_cropland_1km_%s_%s.parquet", RESULT_TAG, curr_nuts0, curr_year))
    save_parquet_atomic(final_alloc, pq_long_path)
    write_output_sidecar(
      data_path     = pq_long_path,
      product_name  = "ibiom_cropland_alloc_1km_parquet",
      run_id        = RESULT_TAG,
      nuts0_id      = curr_nuts0,
      year          = curr_year,
      domain        = "cropland",
      spatial_meta  = list(
        crs_epsg     = "EPSG:3035",
        grid_id_col  = "grid_id",
        resolution_m = c(1000, 1000),
        n_rows       = nrow(final_alloc)
      ),
      bands_df      = layer_cat,
      legend_file   = out_layer_cat,
      manifest_path = manifest_rel
    )

    ## 2. Per-layer stacked GeoPackage + FLT4S COG (.tif) + 9-group JSON sidecars
    cntr_res <- data.table::copy(final_alloc)[, band_name := paste0(crop_code, "_", mgmt_class)]
    eea_geom <- dplyr::select(temp_eea, grid_id)

    for (idx in seq_len(nrow(layer_cat))) {
      l_row   <- layer_cat[idx]
      l_key   <- as.character(l_row$layer_key)
      src_col <- as.character(l_row$source_col)
      is_ext  <- identical(l_row$variable_type, "extensive")
      if (!src_col %in% names(cntr_res)) next

      sub_dt <- if (is_ext) {
        cntr_res[!is.na(get(src_col)), .(grid_id, band_name, val = as.numeric(get(src_col)))]
      } else {
        cntr_res[crop_code != "OthAgr" & !is.na(get(src_col)), .(grid_id, band_name, val = as.numeric(get(src_col)))]
      }
      if (nrow(sub_dt) == 0L) next

      wide_dt <- data.table::dcast(
        sub_dt,
        grid_id ~ band_name,
        value.var = "val",
        fun.aggregate = if (is_ext) sum else mean,
        fill = if (is_ext) 0 else NA_real_
      )
      band_cols <- setdiff(names(wide_dt), "grid_id")
      if (length(band_cols) == 0L) next

      wide_coords <- merge(eea_coords, wide_dt, by = "grid_id", all.x = TRUE)
      if (is_ext) {
        for (bc in band_cols) {
          data.table::set(wide_coords, which(is.na(wide_coords[[bc]])), bc, 0)
        }
      }

      ## GeoPackage (1 km EEA polygons, atomic temp -> rename + sidecar)
      layer_sf  <- dplyr::left_join(eea_geom, dplyr::as_tibble(wide_coords), by = "grid_id")
      gpkg_path <- file.path(c_dir, sprintf("%s_cropland_%s_1km_%s_%s.gpkg", RESULT_TAG, l_key, curr_nuts0, curr_year))
      gpkg_tmp  <- paste0(gpkg_path, ".tmp.gpkg")
      sf::st_write(layer_sf, gpkg_tmp, delete_dsn = TRUE, quiet = TRUE)
      if (!file.rename(gpkg_tmp, gpkg_path)) {
        stop(sprintf("[12_country_outputs] Atomic GPKG rename failed: %s -> %s", gpkg_tmp, gpkg_path))
      }

      bands_meta <- data.frame(
        band_index    = seq_along(band_cols),
        band_name     = band_cols,
        layer_key     = l_key,
        unit          = as.character(l_row$unit),
        variable_type = as.character(l_row$variable_type),
        stringsAsFactors = FALSE
      )

      write_output_sidecar(
        data_path     = gpkg_path,
        product_name  = paste0("ibiom_cropland_", l_key, "_1km_gpkg"),
        run_id        = RESULT_TAG,
        nuts0_id      = curr_nuts0,
        year          = curr_year,
        domain        = "cropland",
        spatial_meta  = list(
          crs_epsg     = "EPSG:3035",
          grid_id_col  = "grid_id",
          geometry     = "Polygon (1 km EEA cell)",
          n_features   = nrow(layer_sf)
        ),
        bands_df      = bands_meta,
        legend_file   = out_layer_cat,
        manifest_path = manifest_rel
      )

      ## Cloud-Optimized GeoTIFF (FLT4S, NAflag=-9999) via shared fun_contracts helpers
      r_stack  <- rasterize_1km_grid_dt(wide_coords, value_cols = band_cols, res = 1000, crs = "EPSG:3035")
      cog_path <- file.path(c_dir, sprintf("%s_cropland_%s_1km_%s_%s.tif", RESULT_TAG, l_key, curr_nuts0, curr_year))
      write_cog_raster(
        r_stack, cog_path,
        datatype            = as.character(l_row$datatype),
        nodata              = as.numeric(l_row$nodata),
        overview_resampling = as.character(l_row$overview_resampling)
      )

      val_sum <- list(status = "intensive_unchecked")
      if (is_ext) {
        rt_res <- verify_raster_vs_table(cog_path, wide_coords, extensive_cols = band_cols, rel_tol = 1e-4)
        raster_table_max_rel_diff <- rt_res$max_rel_diff
        val_sum <- list(
          raster_table_max_rel_diff = rt_res$max_rel_diff,
          worst_band                = rt_res$worst_band,
          status                    = "PASS"
        )
      }

      ext_r <- terra::ext(r_stack)
      sp_meta_cog <- list(
        crs_epsg     = "EPSG:3035",
        grid_id_col  = "grid_id",
        resolution_m = c(1000, 1000),
        extent       = c(ext_r[1], ext_r[3], ext_r[2], ext_r[4]),
        nrows        = terra::nrow(r_stack),
        ncols        = terra::ncol(r_stack),
        nodata       = as.numeric(l_row$nodata),
        datatype     = as.character(l_row$datatype),
        layout       = "COG"
      )
      write_output_sidecar(
        data_path          = cog_path,
        product_name       = paste0("ibiom_cropland_", l_key, "_1km_cog"),
        run_id             = RESULT_TAG,
        nuts0_id           = curr_nuts0,
        year               = curr_year,
        domain             = "cropland",
        spatial_meta       = sp_meta_cog,
        bands_df           = bands_meta,
        legend_file        = out_layer_cat,
        validation_summary = val_sum,
        manifest_path      = manifest_rel
      )
    }
  }

  ## 3. High-resolution 100 m outputs (when requested via OUTPUT_RESOLUTION)
  if ("100m" %in% out_res_crop) {
    if (!exists("curr_crop_pixels_100m", inherits = TRUE) || is.null(curr_crop_pixels_100m) || nrow(curr_crop_pixels_100m) == 0L) {
      stop("[12_country_outputs] OUTPUT_RESOLUTION includes '100m', but curr_crop_pixels_100m was not extracted in stage 05.")
    }
    alloc_100m <- disaggregate_cropland_1km_to_100m(curr_crop_pixels_100m, final_alloc, lum_crop_classes)
    pq_100m_path <- file.path(c_dir, sprintf("%s_cropland_100m_%s_%s.parquet", RESULT_TAG, curr_nuts0, curr_year))
    save_parquet_atomic(alloc_100m, pq_100m_path)
    write_output_sidecar(
      data_path     = pq_100m_path,
      product_name  = "ibiom_cropland_alloc_100m_parquet",
      run_id        = RESULT_TAG,
      nuts0_id      = curr_nuts0,
      year          = curr_year,
      domain        = "cropland",
      spatial_meta  = list(
        crs_epsg     = "EPSG:3035",
        grid_id_col  = "grid_100m_id",
        parent_id_col = "grid_id",
        resolution_m = c(100, 100),
        n_rows       = nrow(alloc_100m)
      ),
      bands_df      = layer_cat,
      legend_file   = out_layer_cat,
      manifest_path = manifest_rel
    )

    px_base_100m <- unique(curr_crop_pixels_100m[, .(x_100m_laea_m, y_100m_laea_m, cell_100m_id)])
    wm_100m <- function(v, w) if (all(is.na(v)) || sum(w[!is.na(v)]) == 0) NA_real_ else stats::weighted.mean(v, w, na.rm = TRUE)

    for (idx in seq_len(nrow(layer_cat))) {
      l_row   <- layer_cat[idx]
      l_key   <- as.character(l_row$layer_key)
      src_col <- as.character(l_row$source_col)
      is_ext  <- identical(l_row$variable_type, "extensive")
      if (!src_col %in% names(alloc_100m)) next

      sub_100 <- if (is_ext) {
        alloc_100m[!is.na(get(src_col)), .(val = sum(as.numeric(get(src_col)), na.rm = TRUE)),
                   by = .(cell_100m_id, x_100m_laea_m, y_100m_laea_m, crop_code)]
      } else {
        alloc_100m[crop_code != "OthAgr" & !is.na(get(src_col)),
                   .(val = wm_100m(as.numeric(get(src_col)), area_ha)),
                   by = .(cell_100m_id, x_100m_laea_m, y_100m_laea_m, crop_code)]
      }
      if (nrow(sub_100) == 0L) next

      wide_100 <- data.table::dcast(
        sub_100,
        cell_100m_id + x_100m_laea_m + y_100m_laea_m ~ crop_code,
        value.var = "val",
        fill = if (is_ext) 0 else NA_real_
      )
      band_cols_100 <- setdiff(names(wide_100), c("cell_100m_id", "x_100m_laea_m", "y_100m_laea_m"))
      if (length(band_cols_100) == 0L) next

      wide_coords_100 <- merge(px_base_100m, wide_100, by = c("cell_100m_id", "x_100m_laea_m", "y_100m_laea_m"), all.x = TRUE)
      if (is_ext) {
        for (bc in band_cols_100) {
          data.table::set(wide_coords_100, which(is.na(wide_coords_100[[bc]])), bc, 0)
        }
      }

      cog_100_path <- file.path(c_dir, sprintf("%s_cropland_%s_100m_%s_%s.tif", RESULT_TAG, l_key, curr_nuts0, curr_year))
      r_100 <- rasterize_and_write_cog(
        wide_coords_100,
        value_cols          = band_cols_100,
        out_path            = cog_100_path,
        x_col               = "x_100m_laea_m",
        y_col               = "y_100m_laea_m",
        res                 = 100,
        crs                 = "EPSG:3035",
        datatype            = as.character(l_row$datatype),
        nodata              = as.numeric(l_row$nodata),
        overview_resampling = as.character(l_row$overview_resampling)
      )

      val_sum_100 <- list(status = "intensive_unchecked")
      if (is_ext) {
        rt_res_100 <- verify_raster_vs_table(cog_100_path, wide_coords_100, extensive_cols = band_cols_100, rel_tol = 1e-4)
        if (is.na(raster_table_max_rel_diff)) raster_table_max_rel_diff <- rt_res_100$max_rel_diff
        val_sum_100 <- list(
          raster_table_max_rel_diff = rt_res_100$max_rel_diff,
          worst_band                = rt_res_100$worst_band,
          status                    = "PASS"
        )
      }

      ext_100 <- terra::ext(r_100)
      bands_meta_100 <- data.frame(
        band_index    = seq_along(band_cols_100),
        band_name     = band_cols_100,
        layer_key     = l_key,
        unit          = as.character(l_row$unit),
        variable_type = as.character(l_row$variable_type),
        stringsAsFactors = FALSE
      )
      write_output_sidecar(
        data_path     = cog_100_path,
        product_name  = paste0("ibiom_cropland_", l_key, "_100m_cog"),
        run_id        = RESULT_TAG,
        nuts0_id      = curr_nuts0,
        year          = curr_year,
        domain        = "cropland",
        spatial_meta  = list(
          crs_epsg     = "EPSG:3035",
          grid_id_col  = "grid_100m_id",
          resolution_m = c(100, 100),
          extent       = c(ext_100[1], ext_100[3], ext_100[2], ext_100[4]),
          nrows        = terra::nrow(r_100),
          ncols        = terra::ncol(r_100),
          nodata       = as.numeric(l_row$nodata),
          datatype     = as.character(l_row$datatype),
          layout       = "COG"
        ),
        bands_df           = bands_meta_100,
        legend_file        = out_layer_cat,
        validation_summary = val_sum_100,
        manifest_path      = manifest_rel
      )
    }
    rm(alloc_100m)
  }
}
