##### SHARED MULTI-RESOLUTION (100 m <-> 1 km <-> EEA/NUTS/EPIC/GLOBIOM) SPATIAL ENGINE
##### Provides O(1) deterministic EPSG:3035 hierarchical pixel arithmetic,
##### unified master spatial mapping loader, fast 100 m LUM extraction, and
##### strictly mass-conserving 1 km -> 100 m disaggregation (Parquet + FLT4S COG + sidecars).

#' Convert EPSG:3035 easting/northing coordinates (m) to canonical 100 m SW corner origin
snap_100m_origin <- function(coord_m) {
  as.integer(floor(as.numeric(coord_m) / 100 + 1e-6) * 100)
}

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
      sel <- intersect(unique(c("grid_id", cols)), avail)
      ds <- dplyr::select(ds, dplyr::all_of(sel))
    }
    if (!is.null(nuts0_filter) && "nuts0_id" %in% avail) {
      f_vals <- as.character(nuts0_filter)
      ds <- dplyr::filter(ds, nuts0_id %in% f_vals)
    }
    dt <- data.table::as.data.table(dplyr::collect(ds))
  } else if (!is.null(path_rds) && nzchar(path_rds) && file.exists(path_rds)) {
    check_file_hydrated(path_rds, check_magic = TRUE)
    dt <- data.table::as.data.table(readRDS(path_rds))
    if (!is.null(nuts0_filter) && "nuts0_id" %in% names(dt)) {
      dt <- dt[nuts0_id %in% as.character(nuts0_filter)]
    }
    if (!is.null(cols)) {
      sel <- intersect(unique(c("grid_id", cols)), names(dt))
      dt <- dt[, ..sel]
    }
  } else {
    stop("[SpatialMapping] Unified master spatial mapping not found (run codes/support/prep_master_spatial_mapping.R).",
         call. = FALSE)
  }

  dt <- standardize_spatial_keys(dt)
  assert_contract(
    dt, "load_master_spatial_mapping",
    req_cols = intersect(c("grid_id", "x_laea_m", "y_laea_m", "nuts0_id"), names(dt)),
    key_cols = "grid_id"
  )
  dt
}

#' Extract 100 m LUM pixels for a single country grid and aggregate to 1 km x lum_class
#' Optionally returns the full 100 m active pixel table for 100 m disaggregation.
extract_country_lum_100m <- function(lum_file,
                                     curr_grid_1km,
                                     keep_lum_classes = NULL,
                                     aux_lum_classes = NULL,
                                     lum_energy_file = NULL,
                                     return_100m = FALSE) {
  check_file_hydrated(lum_file, check_magic = TRUE)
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

  lum_rast <- terra::rast(lum_file)
  ext_c <- terra::ext(
    min(grid_dt$x_laea_m) - 1000,
    max(grid_dt$x_laea_m) + 2000,
    min(grid_dt$y_laea_m) - 1000,
    max(grid_dt$y_laea_m) + 2000
  )
  lum_crop <- terra::crop(lum_rast, ext_c)

  if (!is.null(lum_energy_file) && length(lum_energy_file) > 0L &&
      nzchar(lum_energy_file[1L]) && !identical(lum_file[1L], lum_energy_file[1L]) &&
      file.exists(lum_energy_file[1L])) {
    check_file_hydrated(lum_energy_file[1L], check_magic = TRUE)
    en_rast <- terra::crop(terra::rast(lum_energy_file[1L]), ext_c)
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
                                    overview_resampling = "AVERAGE") {
  d <- data.table::as.data.table(dt)
  if (nrow(d) == 0L) stop("[Raster] Cannot rasterize empty table.")
  miss <- setdiff(c(x_col, y_col, value_cols), names(d))
  if (length(miss) > 0L) stop("[Raster] Missing columns for rasterization: ", paste(miss, collapse = ", "))

  xv <- as.numeric(d[[x_col]])
  yv <- as.numeric(d[[y_col]])
  xmin <- min(xv)
  xmax <- max(xv) + res
  ymin <- min(yv)
  ymax <- max(yv) + res
  ncols <- as.integer(round((xmax - xmin) / res))
  nrows <- as.integer(round((ymax - ymin) / res))

  tmpl <- terra::rast(
    nrows = nrows, ncols = ncols,
    xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
    crs = crs
  )
  col_idx <- as.integer(round((xv - xmin) / res)) + 1L
  row_idx <- nrows - as.integer(round((yv - ymin) / res))
  cell_no <- terra::cellFromRowCol(tmpl, row_idx, col_idx)

  if (length(value_cols) == 1L || as.numeric(nrows) * as.numeric(ncols) * length(value_cols) <= 2e7) {
    r_stack <- rasterize_1km_grid_dt(d, value_cols = value_cols, x_col = x_col, y_col = y_col, res = res, crs = crs)
    write_cog_raster(r_stack, out_path, datatype = datatype, nodata = nodata, overview_resampling = overview_resampling)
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
    v   <- rep(NA_real_, terra::ncell(tmpl))
    v[cell_no] <- as.numeric(d[[col]])
    terra::values(r) <- v
    names(r) <- col
    terra::writeRaster(r, bf, datatype = datatype, NAflag = nodata, gdal = c("COMPRESS=DEFLATE"), overwrite = TRUE)
    bf
  }, character(1))

  r_disk <- terra::rast(band_files)
  names(r_disk) <- value_cols
  write_cog_raster(r_disk, out_path, datatype = datatype, nodata = nodata, overview_resampling = overview_resampling)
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

  ext_cols <- intersect(
    c(
      "forage_dm_t", "lsu_total", "lsu_allocated", "heads_total",
      "dairy_cattle_heads", "non_dairy_cattle_heads", "sheep_heads", "goats_heads",
      "dairy_cattle_lsu", "non_dairy_cattle_lsu", "sheep_lsu", "goats_lsu",
      "milk_t", "meat_t", "ch4_enteric_t", "ch4_manure_mgt_t",
      "n2o_manure_mgt_total_t", "n2o_pasture_prp_total_t", "n2o_manure_applied_total_t",
      "n2o_synth_fert_total_t", "co2_soc_t",
      "n_excreted_total_kg", "n_left_on_pasture_kg", "n_applied_soils_kg",
      "ghg_livestock_co2e_t", "ghg_pasture_soil_co2e_t", "ghg_total_co2e_t"
    ),
    names(lsum)
  )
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
  divide_cols <- intersect(
    c(
      "forage_dm_t", "lsu_total", "heads_total",
      "dairy_cattle_heads", "non_dairy_cattle_heads", "sheep_heads", "goats_heads",
      "dairy_cattle_lsu", "non_dairy_cattle_lsu", "sheep_lsu", "goats_lsu",
      "milk_t", "meat_t", "ch4_enteric_t", "ch4_manure_mgt_t",
      "n2o_manure_mgt_total_t", "n2o_pasture_prp_total_t", "n2o_manure_applied_total_t",
      "n2o_synth_fert_total_t", "co2_soc_t",
      "n_excreted_total_kg", "n_left_on_pasture_kg", "n_applied_soils_kg",
      "ghg_livestock_co2e_t", "ghg_pasture_soil_co2e_t", "ghg_total_co2e_t"
    ),
    names(out_100m)
  )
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
    out_100m[, prod_t := ifelse(!is.na(yield_t_ha), area_ha * yield_t_ha, 0)]
  }

  ref_area <- sum(fa$area_km2, na.rm = TRUE)
  out_area <- sum(out_100m$area_km2, na.rm = TRUE)
  if (abs(out_area - ref_area) > 1e-6 * max(1, ref_area)) {
    stop(sprintf("[disaggregate_cropland_100m] Area conservation failed: 100m=%.6f km2 vs 1km=%.6f km2", out_area, ref_area))
  }
  out_100m
}
