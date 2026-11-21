##### CODE 12: national spatial exports (COG FLT4S NA=-9999, GPKG, Parquet, 9-group JSON sidecars)
##### + raster-to-table double-precision conservation check (<= 1e-4)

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

if (isTRUE(EXPORT_CROPLAND_SPATIAL)) {
  c_dir <- file.path("output", RESULT_TAG, "country_res")
  dir.create(c_dir, recursive = TRUE, showWarnings = FALSE)

  out_layer_cat <- file.path("output", RESULT_TAG, "cropland_layer_catalogue.csv")
  if (!file.exists(out_layer_cat)) {
    file.copy(cropland_layer_catalogue_csv, out_layer_cat, overwrite = TRUE)
  }
  manifest_rel <- file.path("output", RESULT_TAG, "cropland_run_manifest.json")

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
