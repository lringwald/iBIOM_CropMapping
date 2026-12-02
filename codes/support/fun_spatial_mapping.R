##### SHARED MULTI-RESOLUTION (100 m <-> 1 km <-> EEA/NUTS/EPIC/GLOBIOM) SPATIAL ENGINE
##### Provides O(1) deterministic EPSG:3035 hierarchical pixel arithmetic,
##### unified master spatial mapping loader, fast 100 m LUM extraction, and
##### strictly mass-conserving 1 km -> 100 m disaggregation (Parquet + FLT4S COG + sidecars).

#' Convert EPSG:3035 easting/northing coordinates (m) to canonical 1 km SW corner origin
snap_1km_origin <- function(coord_m) {
  as.integer(floor(as.numeric(coord_m) / 1000 + 1e-6) * 1000)
}

#' Build canonical 100 m EEA grid_100m_id string from EPSG:3035 coordinates
make_grid_id_100m <- function(x_100m_laea_m, y_100m_laea_m) {
  e100 <- as.integer(floor(as.numeric(x_100m_laea_m) / 100 + 1e-6))
  n100 <- as.integer(floor(as.numeric(y_100m_laea_m) / 100 + 1e-6))
  sprintf("100mE%dN%d", e100, n100)
}

#' Build deterministic numeric 64-bit integer cell_100m_id matching ibiom_eea_grid_cellid_europe_100m.tif
#' Uses double-precision arithmetic (up to ~6.55e10) to avoid 32-bit R integer overflow.
make_cell_100m_id <- function(x_100m_laea_m, y_100m_laea_m) {
  e100 <- floor(as.numeric(x_100m_laea_m) / 100 + 1e-6)
  n100 <- floor(as.numeric(y_100m_laea_m) / 100 + 1e-6)
  e100 * 1e6 + n100
}

#' Build deterministic numeric cell_1km_id (E_1km * 1e6 + N_1km) in double precision
make_cell_1km_id <- function(x_laea_m, y_laea_m) {
  e1k <- floor(as.numeric(x_laea_m) / 1000 + 1e-6)
  n1k <- floor(as.numeric(y_laea_m) / 1000 + 1e-6)
  e1k * 1e6 + n1k
}

#' Build canonical INSPIRE/EEA grid code at any nested km resolution (1, 2, 5, 10, 20, 50, 100, 200 km)
make_grid_id_res <- function(x_laea_m, y_laea_m, res_km = 1L) {
  step_m <- as.numeric(res_km) * 1000
  e_res  <- as.integer(floor(as.numeric(x_laea_m) / step_m + 1e-6))
  n_res  <- as.integer(floor(as.numeric(y_laea_m) / step_m + 1e-6))
  sprintf("%dkmE%dN%d", as.integer(res_km), e_res, n_res)
}

#' Deterministic O(1) mapping from 100 m EPSG:3035 coordinates (origin or center) to 100 m & parent 1 km keys
map_100m_xy_to_1km <- function(x_100m, y_100m) {
  e100 <- as.integer(floor(as.numeric(x_100m) / 100 + 1e-6))
  n100 <- as.integer(floor(as.numeric(y_100m) / 100 + 1e-6))
  e1k  <- e100 %/% 10L
  n1k  <- n100 %/% 10L
  data.table::data.table(
    x_100m_laea_m = e100 * 100L,
    y_100m_laea_m = n100 * 100L,
    cell_100m_id  = as.numeric(e100) * 1e6 + as.numeric(n100),
    grid_100m_id  = sprintf("100mE%dN%d", e100, n100),
    x_laea_m      = e1k * 1000L,
    y_laea_m      = n1k * 1000L,
    cell_1km_id   = as.numeric(e1k) * 1e6 + as.numeric(n1k),
    grid_id       = sprintf("1kmE%dN%d", e1k, n1k)
  )
}

#' Build 1 km EPSG:3035 square polygon sf object directly from (grid_id, x_laea_m, y_laea_m)
#' Uses C++-backed terra::as.polygons() for large grids and direct st_polygon() for small fixtures.
make_1km_polygons_sf <- function(grid_dt, crs = 3035L) {
  d <- unique(data.table::as.data.table(grid_dt)[, .(
    grid_id  = as.character(grid_id),
    x_laea_m = as.integer(snap_1km_origin(x_laea_m)),
    y_laea_m = as.integer(snap_1km_origin(y_laea_m))
  )], by = "grid_id")
  if (nrow(d) == 0L) {
    return(sf::st_sf(
      grid_id = character(), x_laea_m = integer(), y_laea_m = integer(),
      geometry = sf::st_sfc(crs = crs)
    ))
  }

  if (nrow(d) <= 5000L || !requireNamespace("terra", quietly = TRUE)) {
    polys <- lapply(seq_len(nrow(d)), function(i) {
      x <- as.numeric(d$x_laea_m[i])
      y <- as.numeric(d$y_laea_m[i])
      sf::st_polygon(list(rbind(
        c(x, y), c(x + 1000, y), c(x + 1000, y + 1000), c(x, y + 1000), c(x, y)
      )))
    })
    return(sf::st_sf(
      grid_id  = d$grid_id,
      x_laea_m = d$x_laea_m,
      y_laea_m = d$y_laea_m,
      geometry = sf::st_sfc(polys, crs = crs)
    ))
  }

  d[, idx__ := seq_len(.N)]
  xmin <- min(d$x_laea_m)
  xmax <- max(d$x_laea_m) + 1000
  ymin <- min(d$y_laea_m)
  ymax <- max(d$y_laea_m) + 1000
  ncols <- as.integer(round((xmax - xmin) / 1000))
  nrows <- as.integer(round((ymax - ymin) / 1000))

  r_idx <- terra::rast(
    nrows = nrows, ncols = ncols,
    xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
    crs = paste0("EPSG:", crs)
  )
  col_i <- as.integer(round((d$x_laea_m - xmin) / 1000)) + 1L
  row_i <- nrows - as.integer(round((d$y_laea_m - ymin) / 1000))
  cell_no <- terra::cellFromRowCol(r_idx, row_i, col_i)
  vals <- rep(NA_integer_, terra::ncell(r_idx))
  vals[cell_no] <- d$idx__
  terra::values(r_idx) <- vals
  names(r_idx) <- "idx__"

  p_sv <- terra::as.polygons(r_idx, values = TRUE, dissolve = FALSE, na.rm = TRUE)
  p_sf <- sf::st_as_sf(p_sv)
  m_idx <- match(p_sf$idx__, d$idx__)
  p_sf$grid_id  <- d$grid_id[m_idx]
  p_sf$x_laea_m <- d$x_laea_m[m_idx]
  p_sf$y_laea_m <- d$y_laea_m[m_idx]
  p_sf$idx__ <- NULL
  sf::st_sf(p_sf[, c("grid_id", "x_laea_m", "y_laea_m", attr(p_sf, "sf_column"))])
}

#' Load the unified 1:1 1 km master spatial mapping with pushdown column & country filters
#' Enforces hydration verification and strict key uniqueness on grid_id.
load_master_spatial_mapping <- function(path_pq = NULL,
                                        path_rds = NULL,
                                        nuts0_filter = NULL,
                                        cols = NULL) {
  if (is.null(path_pq) && exists("master_spatial_map_pq_path", inherits = TRUE)) {
    path_pq <- get("master_spatial_map_pq_path", inherits = TRUE)
  }
  if (is.null(path_rds) && exists("master_spatial_map_rds_path", inherits = TRUE)) {
    path_rds <- get("master_spatial_map_rds_path", inherits = TRUE)
  }

  use_pq <- !is.null(path_pq) && nzchar(path_pq) && file.exists(path_pq)
  if (use_pq) {
    check_file_hydrated(path_pq, check_magic = TRUE)
    ds <- arrow::open_dataset(path_pq)
    avail <- names(ds$schema)
    if (!is.null(cols)) {
      req_sel <- unique(c("grid_id", cols))
      miss_sel <- setdiff(req_sel, avail)
      if (length(miss_sel) > 0L) {
        stop(sprintf("[SpatialMapping] Requested column(s) missing in %s: %s", basename(path_pq), paste(miss_sel, collapse = ", ")), call. = FALSE)
      }
      ds <- dplyr::select(ds, dplyr::all_of(req_sel))
    }
    if (!is.null(nuts0_filter) && "nuts0_id" %in% avail) {
      f_vals <- as.character(nuts0_filter)
      ds <- dplyr::filter(ds, nuts0_id %in% f_vals)
    }
    dt <- data.table::as.data.table(dplyr::collect(ds))
  } else if (!is.null(path_rds) && nzchar(path_rds) && file.exists(path_rds)) {
    message(sprintf("  [SpatialMapping] Parquet not found (%s); falling back to legacy RDS: %s", as.character(path_pq), path_rds))
    check_file_hydrated(path_rds, check_magic = TRUE)
    dt <- data.table::as.data.table(readRDS(path_rds))
    if (!is.null(nuts0_filter) && "nuts0_id" %in% names(dt)) {
      dt <- dt[nuts0_id %in% as.character(nuts0_filter)]
    }
    if (!is.null(cols)) {
      req_sel <- unique(c("grid_id", cols))
      miss_sel <- setdiff(req_sel, names(dt))
      if (length(miss_sel) > 0L) {
        stop(sprintf("[SpatialMapping] Requested column(s) missing in %s: %s", basename(path_rds), paste(miss_sel, collapse = ", ")), call. = FALSE)
      }
      dt <- dt[, ..req_sel]
    }
  } else {
    stop("[SpatialMapping] Unified master spatial mapping not found (run codes/support/prep_master_spatial_mapping.R).",
         call. = FALSE)
  }

  dt <- standardize_spatial_keys(dt)
  req_contract_cols <- if (is.null(cols)) c("grid_id", "x_laea_m", "y_laea_m", "nuts0_id") else unique(c("grid_id", intersect(cols, c("x_laea_m", "y_laea_m", "nuts0_id", "nuts2_id", "epic_simu_id"))))
  assert_contract(
    dt, "load_master_spatial_mapping",
    req_cols = req_contract_cols,
    key_cols = "grid_id"
  )
  dt
}

#' Stage a local /tmp copy of large (>1 MB) LUM rasters once per session to avoid FUSE read stalls
.stage_local_lum_cache <- function(lum_file, max_retries = 3L) {
  check_file_hydrated(lum_file, check_magic = TRUE)
  info <- file.info(lum_file)
  tmp_root <- normalizePath(tempdir(), mustWork = FALSE)
  src_norm <- normalizePath(lum_file, mustWork = FALSE)
  if (is.na(info$size) || info$size < 1e6 || startsWith(src_norm, tmp_root)) {
    return(lum_file)
  }

  cache_dir <- file.path(tempdir(), "lum_local_cache")
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_path <- file.path(
    cache_dir,
    sprintf("%s_%s.tif", tools::file_path_sans_ext(basename(lum_file)), format(info$size, scientific = FALSE, trim = TRUE))
  )
  if (file.exists(cache_path) && isTRUE(file.info(cache_path)$size == info$size)) {
    return(cache_path)
  }

  for (attempt in seq_len(max_retries)) {
    ok_cp <- tryCatch({
      copy_file_atomic(lum_file, cache_path)
      isTRUE(file.info(cache_path)$size == info$size) &&
        isTRUE(check_file_hydrated(cache_path, check_magic = TRUE))
    }, error = function(e) {
      message(sprintf("  [LUM-Cache] Attempt %d/%d failed for %s: %s",
                      attempt, max_retries, basename(lum_file), conditionMessage(e)))
      try(unlink(cache_path, force = TRUE), silent = TRUE)
      FALSE
    })
    if (isTRUE(ok_cp)) {
      message(sprintf("  [LUM-Cache] Staged local copy: %s (%.1f MB)", basename(lum_file), info$size / (1024^2)))
      return(cache_path)
    }
    if (attempt < max_retries) Sys.sleep(2 * attempt)
  }
  stop(sprintf("[LUM-Cache] Failed to stage %s after %d attempts.", lum_file, max_retries), call. = FALSE)
}

#' Extract 100 m LUM pixels for a single country grid and aggregate to 1 km x lum_class
#' Optionally returns the full 100 m active pixel table for 100 m disaggregation.
extract_country_lum_100m <- function(lum_file,
                                     curr_grid_1km,
                                     keep_lum_classes = NULL,
                                     aux_lum_classes = NULL,
                                     lum_energy_file = NULL,
                                     return_100m = FALSE) {
  lum_use <- .stage_local_lum_cache(lum_file)
  grid_dt <- unique(
    data.table::as.data.table(curr_grid_1km)[
      , .(
        grid_id  = as.character(grid_id),
        x_laea_m = as.integer(snap_1km_origin(x_laea_m)),
        y_laea_m = as.integer(snap_1km_origin(y_laea_m))
      )
    ],
    by = c("x_laea_m", "y_laea_m")
  )

  ext_c <- terra::ext(
    min(grid_dt$x_laea_m) - 1000,
    max(grid_dt$x_laea_m) + 2000,
    min(grid_dt$y_laea_m) - 1000,
    max(grid_dt$y_laea_m) + 2000
  )

  lum_rast <- NULL
  lum_crop <- NULL
  for (crop_try in 1:2) {
    lum_rast <- read_geo_raster(lum_use, expected_crs = "EPSG:3035", expected_res = c(100, 100), label = "LUM_100m")
    crop_res <- tryCatch(terra::crop(lum_rast, ext_c), error = function(e) e)
    if (!inherits(crop_res, "error")) {
      lum_crop <- crop_res
      break
    }
    if (crop_try == 2L) {
      stop(sprintf("[LUM_100m] terra::crop failed for %s: %s", lum_file, conditionMessage(crop_res)), call. = FALSE)
    }
    message(sprintf("  [LUM-Cache] Crop retry after error on %s: %s", basename(lum_use), conditionMessage(crop_res)))
    if (!identical(lum_use, lum_file)) try(unlink(lum_use, force = TRUE), silent = TRUE)
    lum_use <- .stage_local_lum_cache(lum_file)
  }

  if (!is.null(lum_energy_file) && length(lum_energy_file) > 0L &&
      nzchar(lum_energy_file[1L]) && !identical(lum_file[1L], lum_energy_file[1L])) {
    check_file_hydrated(lum_energy_file[1L], check_magic = TRUE)
    en_use <- .stage_local_lum_cache(lum_energy_file[1L])
    en_rast <- terra::crop(
      read_geo_raster(en_use, expected_crs = "EPSG:3035", expected_res = c(100, 100), label = "LUM_energy_100m"),
      ext_c
    )
    terra::compareGeom(lum_crop, en_rast, stopOnError = TRUE)
    terra::values(lum_crop) <- terra::values(en_rast, mat = FALSE)
    rm(en_rast)
  }

  vals <- terra::values(lum_crop, mat = FALSE)
  keep_vec <- if (is.null(keep_lum_classes)) integer() else as.integer(keep_lum_classes)
  aux_vec  <- if (is.null(aux_lum_classes)) integer() else as.integer(aux_lum_classes)
  target_classes <- union(keep_vec, aux_vec)

  idx <- if (length(target_classes) > 0L) {
    which(!is.na(vals) & vals %in% target_classes)
  } else {
    which(!is.na(vals))
  }

  if (length(idx) == 0L) {
    return(list(
      agg_1km     = data.table::data.table(grid_id = character(), x_laea_m = integer(), y_laea_m = integer(), lum_class = integer(), area_ha = numeric(), area_km2 = numeric()),
      aux_counts  = setNames(numeric(length(aux_vec)), as.character(aux_vec)),
      pixels_100m = if (isTRUE(return_100m)) data.table::data.table() else NULL
    ))
  }

  xy <- terra::xyFromCell(lum_crop, idx)
  e100 <- as.integer(floor(xy[, 1L] / 100 + 1e-6))
  n100 <- as.integer(floor(xy[, 2L] / 100 + 1e-6))

  px_dt <- data.table::data.table(
    x_100m_laea_m = e100 * 100L,
    y_100m_laea_m = n100 * 100L,
    x_laea_m      = (e100 %/% 10L) * 1000L,
    y_laea_m      = (n100 %/% 10L) * 1000L,
    lum_class     = as.integer(vals[idx])
  )
  rm(lum_rast, lum_crop, vals, idx, xy, e100, n100)

  ## Inner-join onto country 1 km cells using SW-corner coordinates
  px_dt <- px_dt[grid_dt, on = .(x_laea_m, y_laea_m), nomatch = 0L]

  aux_counts <- setNames(numeric(length(aux_vec)), as.character(aux_vec))
  if (length(aux_vec) > 0L) {
    aux_tab <- px_dt[lum_class %in% aux_vec, .(n = as.numeric(.N)), by = lum_class]
    for (i in seq_len(nrow(aux_tab))) {
      aux_counts[[as.character(aux_tab$lum_class[i])]] <- aux_tab$n[i]
    }
  }

  px_keep <- if (length(keep_vec) > 0L) px_dt[lum_class %in% keep_vec] else px_dt
  rm(px_dt)

  agg_1km <- px_keep[, .(
    area_ha  = as.numeric(.N),
    area_km2 = as.numeric(.N) * 0.01
  ), by = .(grid_id, x_laea_m, y_laea_m, lum_class)]

  pixels_out <- NULL
  if (isTRUE(return_100m) && nrow(px_keep) > 0L) {
    px_keep[, `:=`(
      cell_100m_id = make_cell_100m_id(x_100m_laea_m, y_100m_laea_m),
      grid_100m_id = make_grid_id_100m(x_100m_laea_m, y_100m_laea_m)
    )]
    data.table::setcolorder(
      px_keep,
      c("cell_100m_id", "grid_100m_id", "grid_id", "x_100m_laea_m", "y_100m_laea_m", "x_laea_m", "y_laea_m", "lum_class")
    )
    pixels_out <- px_keep
  }

  list(
    agg_1km     = agg_1km,
    aux_counts  = aux_counts,
    pixels_100m = pixels_out
  )
}

#' Memory-safe multi-band COG writer from tabular coordinates at any resolution (1 km or 100 m)
#' Writes each band to a temporary single-band file on disk before assembling into a single COG,
#' keeping peak R heap memory O(1 band) regardless of band count or country bounding box size.
rasterize_and_write_cog <- function(dt,
                                    value_cols,
                                    out_path,
                                    x_col = "x_laea_m",
                                    y_col = "y_laea_m",
                                    res = 1000,
                                    crs = "EPSG:3035",
                                    datatype = "FLT4S",
                                    nodata = -9999,
                                    overview_resampling = "AVERAGE",
                                    blocksize = 256L,
                                    predictor = "2",
                                    band_units = NULL,
                                    verify_readback = TRUE,
                                    verify_table = NULL,
                                    verify_cols = NULL,
                                    verify_rel_tol = 1e-4) {
  d <- data.table::as.data.table(dt)
  grid_spec <- .build_grid_template(d, value_cols = value_cols, x_col = x_col, y_col = y_col, res = res, crs = crs)
  tmpl      <- grid_spec$tmpl
  cell_no   <- grid_spec$cell_no
  nrows     <- grid_spec$nrows
  ncols     <- grid_spec$ncols
  nc        <- terra::ncell(tmpl)

  if (length(value_cols) == 1L || as.numeric(nrows) * as.numeric(ncols) * length(value_cols) <= 2e7) {
    band_list <- lapply(value_cols, function(col) {
      r <- tmpl
      v <- rep(NA_real_, nc)
      v[cell_no] <- as.numeric(d[[col]])
      terra::values(r) <- v
      r
    })
    r_stack <- terra::rast(band_list)
    names(r_stack) <- value_cols
    if (!is.null(band_units)) {
      bu <- as.character(band_units)
      if (length(bu) == 1L && terra::nlyr(r_stack) > 1L) bu <- rep(bu, terra::nlyr(r_stack))
      terra::units(r_stack) <- bu
    }
    write_cog_raster(
      r_stack, out_path,
      datatype            = datatype,
      nodata              = nodata,
      overview_resampling = overview_resampling,
      blocksize           = blocksize,
      predictor           = predictor,
      band_units          = band_units,
      verify_readback     = verify_readback,
      verify_table        = verify_table,
      verify_cols         = verify_cols,
      verify_rel_tol      = verify_rel_tol
    )
    return(invisible(r_stack))
  }

  ## Large high-res stack (e.g. 100 m country export): stream 1 band at a time to disk, then pack as COG
  tmp_dir <- tempfile("cog_bands_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  band_files <- vapply(seq_along(value_cols), function(i) {
    col <- value_cols[i]
    bf  <- file.path(tmp_dir, sprintf("band_%04d.tif", i))
    r   <- tmpl
    v   <- rep(NA_real_, nc)
    v[cell_no] <- as.numeric(d[[col]])
    terra::values(r) <- v
    names(r) <- col
    terra::writeRaster(r, bf, datatype = datatype, NAflag = nodata, gdal = c("COMPRESS=LZW"), overwrite = TRUE)
    bf
  }, character(1))

  r_disk <- terra::rast(band_files)
  names(r_disk) <- value_cols
  write_cog_raster(
    r_disk, out_path,
    datatype            = datatype,
    nodata              = nodata,
    overview_resampling = overview_resampling,
    blocksize           = blocksize,
    predictor           = predictor,
    band_units          = band_units,
    verify_readback     = verify_readback,
    src_band_files      = band_files,
    verify_table        = verify_table,
    verify_cols         = verify_cols,
    verify_rel_tol      = verify_rel_tol
  )
  invisible(terra::rast(out_path))
}

#' Strictly mass-conserving disaggregation of pasture & livestock 1 km x lum_class results to 100 m pixels
#' Each 100 m pixel has physical area = 1.0 ha (0.01 km2) inside its (grid_id, lum_class) stratum.
disaggregate_pasture_1km_to_100m <- function(pixels_100m,
                                            lum_summary_1km,
                                            band_catalogue = NULL) {
  px <- data.table::copy(data.table::as.data.table(pixels_100m))
  lsum <- data.table::as.data.table(lum_summary_1km)
  if (nrow(px) == 0L || nrow(lsum) == 0L) {
    stop("[disaggregate_pasture_100m] Empty pixel or lum_summary input.")
  }

  px[, n_px_stratum := .N, by = .(grid_id, lum_class)]

  canon_ext_cols <- if (!is.null(band_catalogue) && "variable_type" %in% names(band_catalogue)) {
    unique(as.character(band_catalogue[variable_type == "extensive" & band_name != "area_ha"]$band_name))
  } else {
    c(
      "forage_dm_t", "lsu_total", "heads_total",
      "dairy_cattle_heads", "non_dairy_cattle_heads", "sheep_heads", "goats_heads",
      "dairy_cattle_lsu", "non_dairy_cattle_lsu", "sheep_lsu", "goats_lsu",
      "milk_t", "meat_t", "ch4_enteric_t", "ch4_manure_mgt_t",
      "n2o_manure_mgt_total_t", "n2o_pasture_prp_total_t", "n2o_manure_applied_total_t",
      "n2o_synth_fert_total_t", "co2_soc_t",
      "n_excreted_total_kg", "n_left_on_pasture_kg", "n_applied_soils_kg",
      "ghg_livestock_co2e_t", "ghg_pasture_soil_co2e_t", "ghg_total_co2e_t"
    )
  }
  ext_cols <- intersect(unique(c(canon_ext_cols, "lsu_allocated")), names(lsum))
  int_cols <- intersect(
    c("yldf_t_dm_ha", "ocpd_t_c_ha", "docpd_t_c_ha_yr", "nfert_kg_ha", "nfert_synth_est_kg_ha", "grazing_mode", "simu_id", "nuts2_id", "nuts0_id", "year"),
    names(lsum)
  )

  sel_cols <- unique(c("grid_id", "lum_class", ext_cols, int_cols))
  out_100m <- merge(px, lsum[, ..sel_cols], by = c("grid_id", "lum_class"), all = FALSE)
  if (nrow(out_100m) != nrow(px)) {
    stop(sprintf("[disaggregate_pasture_100m] Stratum join mismatch (%d vs %d pixels).", nrow(out_100m), nrow(px)))
  }

  ## Standardize extensive band names to match pasture_band_catalogue.csv
  if ("lsu_allocated" %in% names(out_100m) && !"lsu_total" %in% names(out_100m)) {
    out_100m[, lsu_total := lsu_allocated]
  }
  out_100m[, `:=`(area_ha = 1.0, area_km2 = 0.01)]
  divide_cols <- intersect(canon_ext_cols, names(out_100m))
  for (col in divide_cols) {
    out_100m[, (col) := as.numeric(get(col)) / n_px_stratum]
  }
  out_100m[, n_px_stratum := NULL]

  ## Strict mass conservation verification against lum_summary_1km
  area_ref <- sum(lsum$area_ha, na.rm = TRUE)
  area_out <- sum(out_100m$area_ha, na.rm = TRUE)
  if (abs(area_out - area_ref) > 1e-6 * max(1, area_ref)) {
    stop(sprintf("[disaggregate_pasture_100m] Area conservation failed: 100m=%.4f ha vs 1km=%.4f ha", area_out, area_ref))
  }
  if ("ghg_total_co2e_t" %in% names(out_100m)) {
    ghg_ref <- sum(lsum$ghg_total_co2e_t, na.rm = TRUE)
    ghg_out <- sum(out_100m$ghg_total_co2e_t, na.rm = TRUE)
    if (abs(ghg_out - ghg_ref) > 1e-6 * max(1, abs(ghg_ref))) {
      stop(sprintf("[disaggregate_pasture_100m] GHG conservation failed: 100m=%.4f vs 1km=%.4f", ghg_out, ghg_ref))
    }
  }
  out_100m
}

#' Strictly mass-conserving disaggregation of cropland 1 km results to 100 m pixels
#' - Rainfed management allocations (M1.rf..M5.rf -> lum_class 2001..2005) are mapped directly
#'   to the 100 m pixels of matching (grid_id, lum_class).
#' - Irrigated (M5.ir) and OthAgr are distributed across all active cropland 100 m pixels in grid_id.
disaggregate_cropland_1km_to_100m <- function(pixels_100m,
                                             final_alloc_1km,
                                             lum_crop_classes) {
  px <- data.table::copy(data.table::as.data.table(pixels_100m))
  fa <- data.table::copy(data.table::as.data.table(final_alloc_1km))
  lmap <- data.table::as.data.table(lum_crop_classes)[!is.na(lum_class), .(lum_class = as.integer(lum_class), mgmt_class = as.character(mgmt_class))]

  if (nrow(px) == 0L || nrow(fa) == 0L) {
    stop("[disaggregate_cropland_100m] Empty pixels_100m or final_alloc_1km input.")
  }

  px[, n_px_cell := .N, by = grid_id]
  px[, n_px_lum  := .N, by = .(grid_id, lum_class)]

  fa_rf <- fa[mgmt_class %in% lmap$mgmt_class & area_km2 > 0]
  fa_rf <- merge(fa_rf, lmap, by = "mgmt_class", all.x = TRUE)
  rf_100m <- merge(
    px[, .(cell_100m_id, grid_100m_id, grid_id, x_100m_laea_m, y_100m_laea_m, lum_class, n_px_lum)],
    fa_rf,
    by = c("grid_id", "lum_class"),
    all = FALSE,
    allow.cartesian = TRUE
  )
  rf_100m[, area_km2 := area_km2 / n_px_lum]
  rf_100m[, area_ha := area_km2 * 100]
  rf_100m[, n_px_lum := NULL]

  fa_cell <- fa[!mgmt_class %in% lmap$mgmt_class & area_km2 > 0]
  cell_100m <- data.table::data.table()
  if (nrow(fa_cell) > 0L) {
    cell_100m <- merge(
      px[, .(cell_100m_id, grid_100m_id, grid_id, x_100m_laea_m, y_100m_laea_m, lum_class, n_px_cell)],
      fa_cell,
      by = "grid_id",
      all = FALSE,
      allow.cartesian = TRUE
    )
    cell_100m[, area_km2 := area_km2 / n_px_cell]
    cell_100m[, area_ha := area_km2 * 100]
    cell_100m[, n_px_cell := NULL]
  }

  out_100m <- data.table::rbindlist(list(rf_100m, cell_100m), use.names = TRUE, fill = TRUE)
  if ("yield_t_ha" %in% names(out_100m)) {
    out_100m[, prod_t := data.table::fifelse(crop_code == "OthAgr", 0, area_ha * yield_t_ha)]
  }

  ref_area <- sum(fa$area_km2, na.rm = TRUE)
  out_area <- sum(out_100m$area_km2, na.rm = TRUE)
  if (abs(out_area - ref_area) > 1e-6 * max(1, ref_area)) {
    stop(sprintf("[disaggregate_cropland_100m] Area conservation failed: 100m=%.6f km2 vs 1km=%.6f km2", out_area, ref_area))
  }
  out_100m
}

#' Memory-safe 1 km -> 100 m cropland pixel indicator summary without materializing pixels x crops
disaggregate_cropland_summary_1km_to_100m <- function(pixels_100m,
                                                      final_alloc_1km,
                                                      lum_crop_classes,
                                                      layer_cat) {
  px   <- data.table::copy(data.table::as.data.table(pixels_100m))
  fa   <- data.table::copy(data.table::as.data.table(final_alloc_1km))
  lmap <- data.table::as.data.table(lum_crop_classes)[!is.na(lum_class), .(lum_class = as.integer(lum_class), mgmt_class = as.character(mgmt_class))]
  lcat <- data.table::as.data.table(layer_cat)

  if (nrow(px) == 0L || nrow(fa) == 0L) {
    stop("[disaggregate_cropland_summary_1km_to_100m] Empty pixels_100m or final_alloc_1km input.")
  }

  if (!"area_ha" %in% names(fa)) fa[, area_ha := as.numeric(area_km2) * 100]
  fa[, area_ha := as.numeric(area_ha)]

  strata <- px[, .(n_px_lum = as.numeric(.N)), by = .(grid_id, lum_class)]
  strata[, n_px_cell := sum(n_px_lum), by = grid_id]

  int_cat  <- lcat[variable_type != "extensive"]
  int_keys <- as.character(int_cat$layer_key)
  int_srcs <- as.character(int_cat$source_col)
  miss_sc  <- setdiff(int_srcs, names(fa))
  if (length(miss_sc) > 0L) {
    stop(sprintf("[disaggregate_cropland_summary_1km_to_100m] Missing source_col(s) in final_alloc_1km: %s",
                 paste(miss_sc, collapse = ", ")))
  }

  fa_active <- fa[area_ha > 0]
  fa_rf     <- merge(fa_active[mgmt_class %in% lmap$mgmt_class], lmap, by = "mgmt_class", all.x = TRUE)
  fa_cell   <- fa_active[!mgmt_class %in% lmap$mgmt_class]

  agg_num_den <- function(dt, by_cols, pfx) {
    if (nrow(dt) == 0L) return(NULL)
    work <- dt[, c(by_cols, "area_ha"), with = FALSE]
    for (k in seq_along(int_keys)) {
      lk  <- int_keys[k]
      sc  <- int_srcs[k]
      val <- as.numeric(dt[[sc]])
      ok  <- dt$crop_code != "OthAgr" & !is.na(val)
      work[, (paste0(pfx, "_num_", lk)) := data.table::fifelse(ok, val * area_ha, 0)]
      work[, (paste0(pfx, "_den_", lk)) := data.table::fifelse(ok, area_ha, 0)]
    }
    sum_cols <- c("area_ha", paste0(pfx, "_num_", int_keys), paste0(pfx, "_den_", int_keys))
    out <- work[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = sum_cols]
    data.table::setnames(out, "area_ha", paste0(pfx, "_area_ha"))
    out
  }

  rf_agg   <- agg_num_den(fa_rf,   c("grid_id", "lum_class"), "rf")
  cell_agg <- agg_num_den(fa_cell, "grid_id",                 "cell")

  if (!is.null(rf_agg)) {
    strata <- merge(strata, rf_agg, by = c("grid_id", "lum_class"), all.x = TRUE)
  } else {
    strata[, rf_area_ha := 0]
    for (lk in int_keys) {
      strata[, (paste0("rf_num_", lk)) := 0]
      strata[, (paste0("rf_den_", lk)) := 0]
    }
  }
  if (!is.null(cell_agg)) {
    strata <- merge(strata, cell_agg, by = "grid_id", all.x = TRUE)
  } else {
    strata[, cell_area_ha := 0]
    for (lk in int_keys) {
      strata[, (paste0("cell_num_", lk)) := 0]
      strata[, (paste0("cell_den_", lk)) := 0]
    }
  }

  zero_cols <- grep("^(rf|cell)_(area_ha|num_|den_)", names(strata), value = TRUE)
  for (zc in zero_cols) {
    data.table::set(strata, which(is.na(strata[[zc]])), zc, 0)
  }

  strata[, area_ha := rf_area_ha / n_px_lum + cell_area_ha / n_px_cell]
  for (lk in int_keys) {
    num_px <- strata[[paste0("rf_num_", lk)]] / strata$n_px_lum + strata[[paste0("cell_num_", lk)]] / strata$n_px_cell
    den_px <- strata[[paste0("rf_den_", lk)]] / strata$n_px_lum + strata[[paste0("cell_den_", lk)]] / strata$n_px_cell
    strata[, (lk) := data.table::fifelse(den_px > 0, num_px / den_px, NA_real_)]
  }

  ref_ha <- sum(fa$area_ha, na.rm = TRUE)
  out_ha <- sum(strata$area_ha * strata$n_px_lum, na.rm = TRUE)
  if (abs(out_ha - ref_ha) > 1e-6 * max(1, ref_ha)) {
    stop(sprintf("[disaggregate_cropland_summary_1km_to_100m] Area conservation failed: 100m=%.4f ha vs 1km=%.4f ha", out_ha, ref_ha))
  }

  layer_keys  <- as.character(lcat$layer_key)
  keep_strata <- strata[, c("grid_id", "lum_class", layer_keys), with = FALSE]
  px_base     <- px[, .(cell_100m_id, grid_100m_id, grid_id, x_100m_laea_m, y_100m_laea_m, lum_class)]
  merge(px_base, keep_strata, by = c("grid_id", "lum_class"), all.x = TRUE)
}

#' Build a 4-level Dual-Hierarchy (2D marginal) aggregation table from atomic (D1 x D2) leaves
#' Enforces NA-preserving summation on outside-mask cells, coarsest-to-finest alphabetical
#' band ordering, zero name collisions, and strict pixel-wise + global closure (< closure_tol).
build_dual_hierarchy_dt <- function(dt,
                                    id_cols = c("grid_id", "x_laea_m", "y_laea_m"),
                                    d1_col,
                                    d2_col,
                                    val_col,
                                    grand_name,
                                    d1_marginal_fn,
                                    d2_marginal_fn,
                                    leaf_fn,
                                    tier_order = c("grand", "d1", "d2", "leaf"),
                                    skip_singleton_d2 = FALSE,
                                    drop_zero_leaves = TRUE,
                                    exclude_d1 = character(),
                                    exclude_d2 = character(),
                                    closure_tol = 1e-4,
                                    abs_floor = 1e-9) {
  d_raw <- data.table::as.data.table(dt)
  if (nrow(d_raw) == 0L) stop("[DualHierarchy] Input table is empty.", call. = FALSE)
  miss <- setdiff(c(id_cols, d1_col, d2_col, val_col), names(d_raw))
  if (length(miss) > 0L) {
    stop(sprintf("[DualHierarchy] Missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (!all(c("grand", "d1", "d2", "leaf") %in% tier_order) || length(tier_order) != 4L) {
    stop("[DualHierarchy] tier_order must be a permutation of c('grand', 'd1', 'd2', 'leaf').", call. = FALSE)
  }

  id1_col <- id_cols[1L]
  cells <- unique(d_raw[, ..id_cols], by = id1_col)

  work <- data.table::data.table(
    id__  = d_raw[[id1_col]],
    d1__  = as.character(d_raw[[d1_col]]),
    d2__  = as.character(d_raw[[d2_col]]),
    val__ = as.numeric(d_raw[[val_col]])
  )

  ## Drop legacy/pre-aggregated summary layers before summing so nothing double-counts
  is_summary_sentinel <- function(x) {
    is.na(x) | !nzchar(x) | grepl("_TOTAL$", x) | x %in% c("ALL", "TOTAL", grand_name)
  }
  keep_row <- !is_summary_sentinel(work$d1__) &
              !is_summary_sentinel(work$d2__) &
              !(work$d1__ %in% as.character(exclude_d1)) &
              !(work$d2__ %in% as.character(exclude_d2)) &
              !is.na(work$val__) &
              is.finite(work$val__)

  valid_ids <- unique(work$id__[keep_row])
  cells[, is_valid_mask__ := get(id1_col) %in% valid_ids]
  if (length(valid_ids) == 0L) {
    stop(sprintf("[DualHierarchy] Zero finite non-excluded leaf observations for '%s'.", grand_name), call. = FALSE)
  }

  d_agg <- work[keep_row, .(val__ = sum(val__, na.rm = TRUE)), by = .(id__, d1__, d2__)]

  if (isTRUE(drop_zero_leaves)) {
    pair_tot <- d_agg[, .(tot = sum(abs(val__), na.rm = TRUE)), by = .(d1__, d2__)][tot > 0]
    if (nrow(pair_tot) > 0L) {
      d_agg <- d_agg[pair_tot[, .(d1__, d2__)], on = .(d1__, d2__), nomatch = 0L]
    }
  }

  leaf_pairs <- unique(d_agg[, .(d1__, d2__)])
  leaf_pairs[, band_name := mapply(function(a, b) as.character(leaf_fn(a, b))[1L], d1__, d2__, SIMPLIFY = TRUE, USE.NAMES = FALSE)]
  data.table::setorderv(leaf_pairs, "band_name")

  d1_cats <- sort(unique(leaf_pairs$d1__))
  d1_meta <- data.table::data.table(
    d1__      = d1_cats,
    band_name = vapply(d1_cats, function(x) as.character(d1_marginal_fn(x))[1L], character(1))
  )
  data.table::setorderv(d1_meta, "band_name")

  d2_counts <- leaf_pairs[, .(n_d1 = data.table::uniqueN(d1__)), by = d2__]
  if (isTRUE(skip_singleton_d2)) {
    d2_emit_cats <- sort(d2_counts[n_d1 > 1L]$d2__)
    d2_singletons <- d2_counts[n_d1 == 1L]$d2__
    singleton_d2_leaf_names <- leaf_pairs[d2__ %in% d2_singletons]$band_name
  } else {
    d2_emit_cats <- sort(d2_counts$d2__)
    singleton_d2_leaf_names <- character()
  }

  d2_meta <- if (length(d2_emit_cats) > 0L) {
    tmp2 <- data.table::data.table(
      d2__      = d2_emit_cats,
      band_name = vapply(d2_emit_cats, function(x) as.character(d2_marginal_fn(x))[1L], character(1))
    )
    data.table::setorderv(tmp2, "band_name")
    tmp2
  } else {
    data.table::data.table(d2__ = character(), band_name = character())
  }

  grand_vec <- as.character(grand_name)[1L]
  d1_vec    <- as.character(d1_meta$band_name)
  d2_vec    <- as.character(d2_meta$band_name)
  leaf_vec  <- as.character(leaf_pairs$band_name)

  all_new <- c(grand_vec, d1_vec, d2_vec, leaf_vec)
  if (anyDuplicated(all_new) > 0L) {
    dup <- unique(all_new[duplicated(all_new)])
    stop(sprintf("[DualHierarchy] Duplicate band name collision across tiers: %s", paste(dup, collapse = ", ")), call. = FALSE)
  }
  id_clash <- intersect(all_new, id_cols)
  if (length(id_clash) > 0L) {
    stop(sprintf("[DualHierarchy] Band name collides with id_cols: %s", paste(id_clash, collapse = ", ")), call. = FALSE)
  }

  ## Build wide data.table initialized on modeled cells (NA outside valid mask, 0 inside)
  wide_dt <- data.table::copy(cells)
  out_NA_idx <- which(!wide_dt$is_valid_mask__)
  in_idx     <- which(wide_dt$is_valid_mask__)

  ## Tier: Grand Total
  g_dt <- d_agg[, .(val__ = sum(val__, na.rm = TRUE)), by = id__]
  m_g  <- match(wide_dt[[id1_col]], g_dt$id__)
  g_v  <- rep(NA_real_, nrow(wide_dt))
  g_v[in_idx] <- 0
  hit_g <- !is.na(m_g) & wide_dt$is_valid_mask__
  g_v[hit_g] <- g_dt$val__[m_g[hit_g]]
  wide_dt[, (grand_vec) := g_v]
  rm(g_dt, m_g, g_v, hit_g)

  attach_wide <- function(agg_sub, col_order) {
    if (length(col_order) == 0L || nrow(agg_sub) == 0L) return(invisible(NULL))
    w <- data.table::dcast(agg_sub, id__ ~ band__, value.var = "val__", fun.aggregate = sum, fill = 0)
    m_w <- match(wide_dt[[id1_col]], w$id__)
    for (bn in col_order) {
      vec <- rep(NA_real_, nrow(wide_dt))
      vec[in_idx] <- 0
      if (bn %in% names(w)) {
        hit <- !is.na(m_w) & wide_dt$is_valid_mask__
        vec[hit] <- as.numeric(w[[bn]][m_w[hit]])
      }
      if (length(out_NA_idx) > 0L) vec[out_NA_idx] <- NA_real_
      wide_dt[, (bn) := vec]
    }
    rm(w, m_w)
    invisible(NULL)
  }

  ## Tier: D1 Marginals
  d1_agg <- d_agg[, .(val__ = sum(val__, na.rm = TRUE)), by = .(id__, d1__)]
  d1_agg[, band__ := d1_meta$band_name[match(d1__, d1_meta$d1__)]]
  attach_wide(d1_agg, d1_vec)
  rm(d1_agg)

  ## Tier: D2 Marginals
  if (length(d2_vec) > 0L) {
    d2_agg <- d_agg[d2__ %in% d2_meta$d2__, .(val__ = sum(val__, na.rm = TRUE)), by = .(id__, d2__)]
    d2_agg[, band__ := d2_meta$band_name[match(d2__, d2_meta$d2__)]]
    attach_wide(d2_agg, d2_vec)
    rm(d2_agg)
  }

  ## Tier: Atomic Leaves
  d_agg_lf <- merge(d_agg, leaf_pairs[, .(d1__, d2__, band__ = band_name)], by = c("d1__", "d2__"), all.x = FALSE)
  attach_wide(d_agg_lf, leaf_vec)
  rm(d_agg_lf, d_agg)

  ## Strictly enforce coarsest -> finest tier order (alphabetical within tier)
  tier_vecs <- list(grand = grand_vec, d1 = d1_vec, d2 = d2_vec, leaf = leaf_vec)
  ordered_bands <- unlist(tier_vecs[tier_order], use.names = FALSE)
  data.table::setcolorder(wide_dt, c(id_cols, "is_valid_mask__", ordered_bands))

  ## O(N_pixels) column-loop closure verification (avoids dense matrix allocation)
  sum_cols_safe <- function(tbl, cols, idx) {
    acc <- numeric(length(idx))
    for (cc in cols) {
      v <- as.numeric(tbl[[cc]][idx])
      v[is.na(v)] <- 0
      acc <- acc + v
    }
    acc
  }

  v_g  <- as.numeric(wide_dt[[grand_vec]][in_idx])
  v_d1 <- sum_cols_safe(wide_dt, d1_vec, in_idx)
  v_d2 <- sum_cols_safe(wide_dt, c(d2_vec, singleton_d2_leaf_names), in_idx)
  v_lf <- sum_cols_safe(wide_dt, leaf_vec, in_idx)

  denom_px  <- pmax(abs(v_g), abs_floor)
  max_px_d1 <- max(abs(v_d1 - v_g) / denom_px)
  max_px_d2 <- max(abs(v_d2 - v_g) / denom_px)
  max_px_lf <- max(abs(v_lf - v_g) / denom_px)

  tot_g  <- sum(v_g)
  tot_d1 <- sum(v_d1)
  tot_d2 <- sum(v_d2)
  tot_lf <- sum(v_lf)
  denom_gl  <- max(abs(tot_g), abs_floor)
  gl_d1 <- abs(tot_d1 - tot_g) / denom_gl
  gl_d2 <- abs(tot_d2 - tot_g) / denom_gl
  gl_lf <- abs(tot_lf - tot_g) / denom_gl

  ## Per-D2 marginal vs its constituent leaves
  max_d2_item_err <- 0
  if (length(d2_vec) > 0L) {
    for (k in seq_len(nrow(d2_meta))) {
      d2_cat <- d2_meta$d2__[k]
      d2_bn  <- d2_meta$band_name[k]
      sub_lf <- leaf_pairs[d2__ == d2_cat]$band_name
      lhs <- as.numeric(wide_dt[[d2_bn]][in_idx])
      rhs <- sum_cols_safe(wide_dt, sub_lf, in_idx)
      err <- max(abs(rhs - lhs) / pmax(abs(lhs), abs_floor))
      if (err > max_d2_item_err) max_d2_item_err <- err
    }
  }

  ## Check outside-mask pixels stay NA across every band
  if (length(out_NA_idx) > 0L) {
    for (bn in ordered_bands) {
      if (!all(is.na(wide_dt[[bn]][out_NA_idx]))) {
        stop(sprintf("[DualHierarchy] NA mask leaked non-NA values in band '%s'.", bn), call. = FALSE)
      }
    }
  }

  max_err_all <- max(c(max_px_d1, max_px_d2, max_px_lf, gl_d1, gl_d2, gl_lf, max_d2_item_err), na.rm = TRUE)
  if (!is.finite(max_err_all) || max_err_all > closure_tol) {
    stop(sprintf(
      "[DualHierarchy] Closure FAILED for '%s': max_px=(d1=%.3e, d2=%.3e, leaf=%.3e), global=(d1=%.3e, d2=%.3e, leaf=%.3e), d2_item=%.3e > %.3e",
      grand_name, max_px_d1, max_px_d2, max_px_lf, gl_d1, gl_d2, gl_lf, max_d2_item_err, closure_tol
    ), call. = FALSE)
  }

  wide_dt[, is_valid_mask__ := NULL]

  meta_rows <- list(
    grand = data.frame(band_name = grand_vec, tier = "grand_total", d1_value = "ALL", d2_value = "ALL", stringsAsFactors = FALSE),
    d1    = data.frame(band_name = d1_vec, tier = "d1_marginal", d1_value = d1_meta$d1__, d2_value = "ALL", stringsAsFactors = FALSE),
    d2    = if (length(d2_vec) > 0L) {
      data.frame(band_name = d2_vec, tier = "d2_marginal", d1_value = "ALL", d2_value = d2_meta$d2__, stringsAsFactors = FALSE)
    } else {
      data.frame(band_name = character(), tier = character(), d1_value = character(), d2_value = character(), stringsAsFactors = FALSE)
    },
    leaf  = data.frame(band_name = leaf_vec, tier = "atomic_leaf", d1_value = leaf_pairs$d1__, d2_value = leaf_pairs$d2__, stringsAsFactors = FALSE)
  )
  bands_meta <- do.call(rbind, meta_rows[tier_order])
  rownames(bands_meta) <- NULL
  bands_meta$band_index    <- seq_len(nrow(bands_meta))
  bands_meta$variable_type <- "extensive"
  bands_meta <- bands_meta[, c("band_index", "band_name", "tier", "d1_value", "d2_value", "variable_type")]

  list(
    wide_dt    = wide_dt,
    band_names = ordered_bands,
    bands_meta = bands_meta,
    closure    = list(
      grand_total        = tot_g,
      d1_sum             = tot_d1,
      d2_sum_with_single = tot_d2,
      leaf_sum           = tot_lf,
      max_pixel_rel_err  = max(max_px_d1, max_px_d2, max_px_lf),
      max_global_rel_err = max(gl_d1, gl_d2, gl_lf),
      max_d2_item_err    = max_d2_item_err,
      n_d1_marginals     = length(d1_vec),
      n_d2_marginals     = length(d2_vec),
      n_d2_singletons    = length(singleton_d2_leaf_names),
      n_leaves           = length(leaf_vec),
      n_bands_total      = length(ordered_bands)
    )
  )
}
