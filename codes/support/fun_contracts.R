##### SHARED PIPELINE CONTRACTS, HYDRATION GUARD, ATOMIC I/O, COG/PARQUET/SIDECAR & ENGINE LOADER
##### Adheres to .agents/rules/{data-pipelines.md, data-integrity.md, spatial-downscaling.md, reporting-publication.md}

#' Resolve active output root directory (honoring OUTPUT_DIR knob or env var)
get_output_dir <- function() {
  d <- if (exists("OUTPUT_DIR", inherits = TRUE)) as.character(get("OUTPUT_DIR", inherits = TRUE))[1L] else Sys.getenv("OUTPUT_DIR", "output")
  if (length(d) == 0L || is.na(d) || !nzchar(trimws(d))) "output" else trimws(d)
}

#' Safe weighted mean ignoring NA values and zero/NA/non-finite weights
wm_safe <- function(x, w) {
  x <- as.numeric(x)
  w <- as.numeric(w)
  ok <- !is.na(x) & !is.na(w) & is.finite(w) & w > 0
  if (!any(ok) || sum(w[ok]) <= 0) return(NA_real_)
  stats::weighted.mean(x[ok], w[ok])
}

#' Verify that a local or cloud-synced file is physically hydrated (not a 0-byte placeholder)
check_file_hydrated <- function(path, check_magic = TRUE) {
  if (is.null(path) || length(path) == 0L || !nzchar(path) || !file.exists(path)) {
    stop(sprintf("[Hydration] Required file does not exist: %s", paste(path, collapse = ", ")))
  }
  info <- file.info(path)
  if (is.na(info$size) || info$size <= 0) {
    stop(sprintf("[Hydration] File has size 0 bytes (possible cloud placeholder): %s", path))
  }
  if (check_magic) {
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    hdr <- readBin(con, what = "raw", n = 4L)
    if (length(hdr) == 0L) {
      stop(sprintf("[Hydration] Could not read magic bytes (dehydrated/locked): %s", path))
    }
    ext <- tolower(tools::file_ext(path))
    if (ext %in% c("tif", "tiff")) {
      ok_tiff <- identical(hdr[1:4], as.raw(c(0x49, 0x49, 0x2a, 0x00))) ||
                 identical(hdr[1:4], as.raw(c(0x4d, 0x4d, 0x00, 0x2a))) ||
                 identical(hdr[1:4], as.raw(c(0x49, 0x49, 0x2b, 0x00))) ||
                 identical(hdr[1:4], as.raw(c(0x4d, 0x4d, 0x00, 0x2b)))
      if (!ok_tiff) stop(sprintf("[Hydration] Invalid GeoTIFF header bytes in %s", path))
    } else if (ext == "zip") {
      if (!identical(hdr[1:2], as.raw(c(0x50, 0x4b)))) {
        stop(sprintf("[Hydration] Invalid ZIP header bytes in %s", path))
      }
    } else if (ext == "parquet") {
      if (!identical(hdr[1:4], as.raw(c(0x50, 0x41, 0x52, 0x31)))) {
        stop(sprintf("[Hydration] Invalid Parquet header bytes (expected PAR1) in %s", path))
      }
      con_end <- file(path, "rb")
      on.exit(close(con_end), add = TRUE)
      seek(con_end, where = max(0, info$size - 4), origin = "start")
      ftr <- readBin(con_end, what = "raw", n = 4L)
      if (!identical(ftr[1:4], as.raw(c(0x50, 0x41, 0x52, 0x31)))) {
        stop(sprintf("[Hydration] Truncated Parquet footer bytes (expected PAR1) in %s", path))
      }
    } else if (ext == "rds") {
      ok_rds <- identical(hdr[1:2], as.raw(c(0x1f, 0x8b))) ||
                identical(hdr[1:4], as.raw(c(0xfd, 0x37, 0x7a, 0x58))) ||
                identical(hdr[1:3], as.raw(c(0x42, 0x5a, 0x68))) ||
                identical(hdr[1:2], as.raw(c(0x58, 0x0a))) ||
                identical(hdr[1:2], as.raw(c(0x41, 0x0a)))
      if (!ok_rds) {
        stop(sprintf("[Hydration] Invalid RDS header bytes in %s", path))
      }
    }
  }
  invisible(TRUE)
}

#' Assert explicit schema, unique keys, and non-negativity contracts at a stage boundary
assert_contract <- function(df, stage, req_cols = character(), key_cols = NULL,
                            non_neg_cols = character(), allow_empty = FALSE) {
  if (!is.data.frame(df)) {
    stop(sprintf("[%s] Contract FAILED: object is not a data.frame/data.table.", stage))
  }
  missing_cols <- setdiff(req_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(sprintf("[%s] Contract FAILED: missing required columns: %s",
                 stage, paste(missing_cols, collapse = ", ")))
  }
  if (!allow_empty && nrow(df) == 0L) {
    stop(sprintf("[%s] Contract FAILED: 0 rows returned.", stage))
  }
  dt <- data.table::as.data.table(df)
  if (!is.null(key_cols) && length(key_cols) > 0L) {
    na_keys <- vapply(key_cols, function(k) any(is.na(dt[[k]])), logical(1))
    if (any(na_keys)) {
      stop(sprintf("[%s] Contract FAILED: NA values in key columns: %s",
                   stage, paste(key_cols[na_keys], collapse = ", ")))
    }
    n_dup <- anyDuplicated(dt, by = key_cols)
    if (n_dup > 0L) {
      stop(sprintf("[%s] Contract FAILED: duplicate keys on (%s) at row %d.",
                   stage, paste(key_cols, collapse = ", "), n_dup))
    }
  }
  for (col in intersect(non_neg_cols, names(dt))) {
    vals <- dt[[col]]
    if (any(is.nan(vals) | is.infinite(vals), na.rm = TRUE)) {
      stop(sprintf("[%s] Contract FAILED: NaN/Inf detected in column '%s'.", stage, col))
    }
    if (any(vals < -1e-9, na.rm = TRUE)) {
      stop(sprintf("[%s] Contract FAILED: negative values (< -1e-9) in '%s' (min = %g).",
                   stage, col, min(vals, na.rm = TRUE)))
    }
  }
  invisible(TRUE)
}

#' Internal unique temp path & atomic POSIX commit helpers (safe on foreign-GID /mnt/wdrv FUSE overlays)
.atomic_tmp_path <- function(path, preserve_ext = FALSE) {
  d <- dirname(path)
  if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  b <- basename(path)
  suffix <- sprintf("tmp.%d.%06d", Sys.getpid(), sample.int(999999L, 1L))
  ext <- if (isTRUE(preserve_ext)) tools::file_ext(b) else ""
  tmp_name <- if (nzchar(ext)) {
    stem <- tools::file_path_sans_ext(b)
    sprintf(".%s.%s.%s", stem, suffix, ext)
  } else {
    sprintf(".%s.%s", b, suffix)
  }
  file.path(d, tmp_name)
}

.atomic_commit <- function(tmp, path, label = "Atomic") {
  ok <- suppressWarnings(file.rename(tmp, path))
  if (!isTRUE(ok) && file.exists(path)) {
    try(unlink(path, force = TRUE), silent = TRUE)
    ok <- suppressWarnings(file.rename(tmp, path))
  }
  if (!isTRUE(ok)) {
    try(unlink(tmp, force = TRUE), silent = TRUE)
    stop(sprintf("[%s] Atomic rename failed: %s -> %s", label, tmp, path), call. = FALSE)
  }
  invisible(path)
}

#' Atomic write for RDS files (.tmp -> rename)
save_rds_atomic <- function(obj, path, compress = TRUE) {
  tmp <- .atomic_tmp_path(path, preserve_ext = FALSE)
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  saveRDS(obj, file = tmp, compress = compress)
  .atomic_commit(tmp, path, label = "RDS")
}

#' Atomic write for text/CSV/JSON/HTML lines
write_lines_atomic <- function(lines, path) {
  tmp <- .atomic_tmp_path(path, preserve_ext = FALSE)
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  writeLines(lines, tmp, useBytes = TRUE)
  .atomic_commit(tmp, path, label = "Lines")
}

#' Atomic write for Apache Parquet via arrow (.tmp -> rename)
save_parquet_atomic <- function(df, path) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("[Parquet] Package 'arrow' is required to write canonical Parquet outputs.", call. = FALSE)
  }
  tmp <- .atomic_tmp_path(path, preserve_ext = FALSE)
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  if (!is.data.frame(df)) df <- as.data.frame(df)
  arrow::write_parquet(df, tmp)
  .atomic_commit(tmp, path, label = "Parquet")
}

#' Atomic CSV write via data.table::fwrite (.tmp -> rename)
write_csv_atomic <- function(x, path, ...) {
  tmp <- .atomic_tmp_path(path, preserve_ext = TRUE)
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  data.table::fwrite(x, file = tmp, ...)
  .atomic_commit(tmp, path, label = "CSV")
}

#' Atomic ggplot2 ggsave (.tmp -> rename, preserving image extension)
ggsave_atomic <- function(filename, plot = ggplot2::last_plot(), ...) {
  tmp <- .atomic_tmp_path(filename, preserve_ext = TRUE)
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  ggplot2::ggsave(filename = tmp, plot = plot, ...)
  if (!file.exists(tmp)) {
    stop(sprintf("[Plot] ggsave failed to create temp file: %s", tmp), call. = FALSE)
  }
  .atomic_commit(tmp, filename, label = "Plot")
}

#' Atomic file copy (.tmp -> rename)
copy_file_atomic <- function(from, to) {
  tmp <- .atomic_tmp_path(to, preserve_ext = TRUE)
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  ok <- file.copy(from, tmp, overwrite = TRUE)
  if (!isTRUE(ok)) {
    stop(sprintf("[Copy] Failed copying %s -> %s", from, tmp), call. = FALSE)
  }
  .atomic_commit(tmp, to, label = "Copy")
}

#' Session-scoped Geospatial I/O Registry helpers (spatial-downscaling.md Principle 9)
.get_geo_io_registry <- function() {
  if (!exists(".GEO_IO_REGISTRY", envir = .GlobalEnv, inherits = FALSE)) {
    assign(".GEO_IO_REGISTRY", list(read = list(), written = list()), envir = .GlobalEnv)
  }
  get(".GEO_IO_REGISTRY", envir = .GlobalEnv, inherits = FALSE)
}

reset_geo_io_registry <- function() {
  assign(".GEO_IO_REGISTRY", list(read = list(), written = list()), envir = .GlobalEnv)
  invisible(TRUE)
}

get_geo_io_manifest <- function() {
  reg <- .get_geo_io_registry()
  reads <- unname(reg$read)
  writes <- reg$written
  to_df_or_empty <- function(lst) {
    if (length(lst) == 0L) return(list())
    lst
  }
  list(
    geo_files_read    = to_df_or_empty(reads),
    geo_files_written = to_df_or_empty(writes)
  )
}

#' Checked geospatial raster reader (spatial-downscaling.md Principle 9)
read_geo_raster <- function(path,
                            expected_crs = "EPSG:3035",
                            expected_res = NULL,
                            check_europe_bbox = TRUE,
                            label = basename(path)) {
  ext_f <- tolower(tools::file_ext(path))
  check_file_hydrated(path, check_magic = ext_f %in% c("tif", "tiff"))
  r <- terra::rast(path)

  crs_wkt <- terra::crs(r)
  if (is.null(crs_wkt) || !nzchar(crs_wkt)) {
    stop(sprintf("[GeoRead] Missing/empty CRS in %s (%s)", label, path), call. = FALSE)
  }
  crs_desc <- tryCatch(
    terra::crs(r, describe = TRUE),
    error = function(e) {
      warning(sprintf("[GeoRead] Failed to describe CRS in %s: %s", label, conditionMessage(e)), call. = FALSE)
      list(name = NA_character_, authority = NA_character_, code = NA_character_)
    }
  )
  if (is.na(crs_desc$name) || grepl("unknown|engineering|local", as.character(crs_desc$name), ignore.case = TRUE)) {
    stop(sprintf("[GeoRead] Unsupported or undescribable CRS '%s' in %s (%s)", as.character(crs_desc$name), label, path), call. = FALSE)
  }
  if (!is.null(expected_crs) && nzchar(expected_crs)) {
    if (!terra::same.crs(r, expected_crs)) {
      stop(sprintf("[GeoRead] CRS mismatch in %s (%s): expected %s, got %s (%s:%s)",
                   label, path, expected_crs, crs_desc$name, crs_desc$authority, crs_desc$code), call. = FALSE)
    }
  }
  if (isTRUE(terra::is.rotated(r))) {
    stop(sprintf("[GeoRead] Rotated/sheared geotransform rejected in %s (%s)", label, path), call. = FALSE)
  }

  ext_v <- as.numeric(as.vector(terra::ext(r)))
  if (length(ext_v) != 4L || any(!is.finite(ext_v)) || ext_v[2L] <= ext_v[1L] || ext_v[4L] <= ext_v[3L]) {
    stop(sprintf("[GeoRead] Degenerate or non-finite extent (%s) in %s (%s)",
                 paste(ext_v, collapse = ", "), label, path), call. = FALSE)
  }
  if (isTRUE(check_europe_bbox) && !is.null(expected_crs) && identical(toupper(expected_crs), "EPSG:3035")) {
    looks_like_deg <- abs(ext_v[1L]) <= 360 && abs(ext_v[2L]) <= 360 && abs(ext_v[3L]) <= 180 && abs(ext_v[4L]) <= 180
    outside_eu     <- ext_v[1L] < -1e6 || ext_v[2L] > 9e6 || ext_v[3L] < -1e6 || ext_v[4L] > 8e6
    if (looks_like_deg || outside_eu) {
      stop(sprintf("[GeoRead] Extent (%s) outside plausible EPSG:3035 European domain in %s (%s)",
                   paste(round(ext_v, 2), collapse = ", "), label, path), call. = FALSE)
    }
  }

  res_v <- as.numeric(terra::res(r))
  if (!is.null(expected_res)) {
    exp_r <- rep(as.numeric(expected_res), length.out = 2L)
    if (any(abs(res_v - exp_r) > 1e-6 * pmax(1, abs(exp_r)))) {
      stop(sprintf("[GeoRead] Resolution mismatch in %s (%s): expected (%s), got (%s)",
                   label, path, paste(exp_r, collapse = "x"), paste(res_v, collapse = "x")), call. = FALSE)
    }
  }

  norm_path <- tryCatch(normalizePath(path, winslash = "/", mustWork = FALSE), error = function(e) as.character(path))
  reg <- .get_geo_io_registry()
  if (norm_path %in% names(reg$read)) {
    reg$read[[norm_path]]$read_count <- as.integer(reg$read[[norm_path]]$read_count) + 1L
  } else {
    f_sz <- as.numeric(file.info(path)$size)
    md5_v <- if (!is.na(f_sz) && f_sz <= 2e8) {
      tryCatch(unname(tools::md5sum(path)[1L]), error = function(e) {
        warning(sprintf("[GeoRead] Failed to compute MD5 for %s: %s", path, conditionMessage(e)), call. = FALSE)
        NA_character_
      })
    } else NA_character_
    crs_tag <- if (!is.na(crs_desc$authority) && nzchar(crs_desc$authority) && !is.na(crs_desc$code) && nzchar(crs_desc$code)) {
      paste0(crs_desc$authority, ":", crs_desc$code)
    } else {
      as.character(crs_desc$name)
    }
    reg$read[[norm_path]] <- list(
      path           = norm_path,
      label          = as.character(label),
      file_bytes     = f_sz,
      md5            = md5_v,
      crs            = crs_tag,
      extent         = ext_v,
      resolution     = res_v,
      nrows          = as.integer(terra::nrow(r)),
      ncols          = as.integer(terra::ncol(r)),
      nlyr           = as.integer(terra::nlyr(r)),
      datatype       = paste(unique(terra::datatype(r)), collapse = ","),
      band_names     = names(r),
      first_read_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      read_count     = 1L
    )
  }
  assign(".GEO_IO_REGISTRY", reg, envir = .GlobalEnv)
  r
}

#' Atomic GeoPackage write via local-disk staging, read-back verify, and sequential atomic commit
write_gpkg_atomic <- function(sf_obj, path, label = "GPKG", verify_readback = TRUE) {
  local_tmp <- tempfile(pattern = "gpkg_stage_", fileext = ".gpkg")
  on.exit(if (file.exists(local_tmp)) unlink(local_tmp, force = TRUE), add = TRUE)
  layer_nm <- tools::file_path_sans_ext(basename(path))
  sf::st_write(
    sf_obj, local_tmp,
    layer = layer_nm,
    delete_dsn = TRUE,
    quiet = TRUE
  )
  if (isTRUE(verify_readback)) {
    lyr_avail <- sf::st_layers(local_tmp)$name
    if (!layer_nm %in% lyr_avail) {
      stop(sprintf("[%s-Readback] Expected layer '%s' missing in %s", label, layer_nm, local_tmp), call. = FALSE)
    }
    chk <- sf::st_read(local_tmp, layer = layer_nm, quiet = TRUE)
    if (nrow(chk) != nrow(sf_obj)) {
      stop(sprintf("[%s-Readback] Feature count mismatch in %s: expected %d, got %d", label, path, nrow(sf_obj), nrow(chk)), call. = FALSE)
    }
    if (sf::st_crs(chk) != sf::st_crs(sf_obj)) {
      stop(sprintf("[%s-Readback] CRS mismatch after writing %s", label, path), call. = FALSE)
    }
    if (nrow(chk) > 0L) {
      if (any(sf::st_is_empty(chk))) {
        stop(sprintf("[%s-Readback] Empty geometry detected in %s", label, path), call. = FALSE)
      }
      if (!all(sf::st_is_valid(chk))) {
        stop(sprintf("[%s-Readback] Invalid geometry detected in %s", label, path), call. = FALSE)
      }
    }
  }
  copy_file_atomic(local_tmp, path)
  reg <- .get_geo_io_registry()
  norm_out <- tryCatch(normalizePath(path, winslash = "/", mustWork = FALSE), error = function(e) as.character(path))
  reg$written[[length(reg$written) + 1L]] <- list(
    path        = norm_out,
    format      = "GPKG",
    layer       = layer_nm,
    n_features  = as.integer(nrow(sf_obj)),
    crs         = as.character(sf::st_crs(sf_obj)$input),
    file_bytes  = as.numeric(file.info(path)$size),
    written_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  assign(".GEO_IO_REGISTRY", reg, envir = .GlobalEnv)
  invisible(path)
}

#' Load and validate a checked-in dictionary/lookup CSV
load_lookup_csv <- function(path, req_cols = character(), key_cols = NULL) {
  check_file_hydrated(path, check_magic = FALSE)
  dt <- data.table::fread(path)
  if (length(req_cols) > 0L || !is.null(key_cols)) {
    assert_contract(dt, sprintf("lookup:%s", basename(path)), req_cols = req_cols, key_cols = key_cols)
  }
  dt
}

#' Build an aligned EPSG:3035 regular-grid template and unique cell index mapping
.build_grid_template <- function(d, value_cols, x_col = "x_laea_m", y_col = "y_laea_m",
                                 res = 1000, crs = "EPSG:3035") {
  if (nrow(d) == 0L) stop("[Raster] Cannot rasterize empty table.")
  miss <- setdiff(c(x_col, y_col, value_cols), names(d))
  if (length(miss) > 0L) stop("[Raster] Missing columns for rasterization: ", paste(miss, collapse = ", "))

  xv <- as.numeric(d[[x_col]])
  yv <- as.numeric(d[[y_col]])
  if (any(!is.finite(xv)) || any(!is.finite(yv))) {
    stop("[Raster] Non-finite coordinates in x_col/y_col before rasterization.")
  }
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
  if (anyNA(cell_no) || anyDuplicated(cell_no) > 0L) {
    stop(sprintf("[Raster] Invalid or duplicate grid cell coordinates (%d rows, %d duplicates).",
                 length(cell_no), sum(duplicated(cell_no))))
  }
  list(tmpl = tmpl, cell_no = cell_no, nrows = nrows, ncols = ncols)
}

#' Rasterize a 1 km regular-grid data.table onto an aligned EPSG:3035 SpatRaster stack
rasterize_1km_grid_dt <- function(dt, value_cols, x_col = "x_laea_m", y_col = "y_laea_m",
                                  res = 1000, crs = "EPSG:3035") {
  d <- data.table::as.data.table(dt)
  gs <- .build_grid_template(d, value_cols = value_cols, x_col = x_col, y_col = y_col, res = res, crs = crs)
  nc <- terra::ncell(gs$tmpl)

  band_list <- lapply(value_cols, function(col) {
    r <- gs$tmpl
    v <- rep(NA_real_, nc)
    v[gs$cell_no] <- as.numeric(d[[col]])
    terra::values(r) <- v
    r
  })
  r_stack <- terra::rast(band_list)
  names(r_stack) <- value_cols
  r_stack
}

#' Extract native embedded GeoTIFF `Unit Type:` strings per band via GDAL metadata
get_cog_band_units <- function(cog_path) {
  desc <- terra::describe(cog_path)
  b_starts <- grep("^Band [0-9]+ ", desc)
  if (length(b_starts) == 0L) return(character())
  vapply(seq_along(b_starts), function(i) {
    s_idx <- b_starts[i]
    e_idx <- if (i < length(b_starts)) b_starts[i + 1L] - 1L else length(desc)
    sec   <- desc[s_idx:e_idx]
    u_l   <- grep("^\\s*Unit Type:\\s*", sec, value = TRUE)
    if (length(u_l) == 0L) "" else trimws(sub("^\\s*Unit Type:\\s*", "", u_l[1L]))
  }, character(1))
}

#' Pre-rename read-back verifier for written Cloud-Optimized GeoTIFFs (Principles 8 & 9)
verify_cog_readback <- function(cog_path,
                                ref_rast,
                                datatype = "FLT4S",
                                nodata = -9999,
                                blocksize = 256L,
                                expected_units = NULL) {
  if (!file.exists(cog_path) || is.na(file.info(cog_path)$size) || file.info(cog_path)$size <= 0) {
    stop(sprintf("[COG-Readback] Output COG missing or empty: %s", cog_path), call. = FALSE)
  }
  for (bad_sfx in c(".ovr", ".aux.xml", ".aux.json")) {
    sc_path <- paste0(cog_path, bad_sfx)
    if (file.exists(sc_path)) {
      stop(sprintf("[COG-Readback] External sidecar forbidden (%s present): %s", bad_sfx, sc_path), call. = FALSE)
    }
  }

  desc <- terra::describe(cog_path)
  if (!any(grepl("LAYOUT=COG", desc, fixed = TRUE))) {
    stop(sprintf("[COG-Readback] File is not a valid COG (missing LAYOUT=COG): %s", cog_path), call. = FALSE)
  }
  if (!any(grepl("COMPRESSION=DEFLATE", desc, fixed = TRUE))) {
    stop(sprintf("[COG-Readback] Missing COMPRESSION=DEFLATE in %s", cog_path), call. = FALSE)
  }
  blk_pat <- sprintf("Block=%dx%d", as.integer(blocksize), as.integer(blocksize))
  if (!any(grepl(blk_pat, desc, fixed = TRUE))) {
    stop(sprintf("[COG-Readback] Expected tiling '%s' not found in %s", blk_pat, cog_path), call. = FALSE)
  }
  aop_lines <- grep("AREA_OR_POINT=", desc, value = TRUE, fixed = TRUE)
  if (length(aop_lines) > 0L && !any(grepl("AREA_OR_POINT=Area", aop_lines, fixed = TRUE))) {
    stop(sprintf("[COG-Readback] Expected AREA_OR_POINT=Area in %s, got: %s",
                 cog_path, paste(aop_lines, collapse = "; ")), call. = FALSE)
  }

  n_expected <- terra::nlyr(ref_rast)
  band_starts <- grep("^Band [0-9]+ ", desc)
  if (length(band_starts) != n_expected) {
    stop(sprintf("[COG-Readback] Band section count (%d) != expected (%d) in %s",
                 length(band_starts), n_expected, cog_path), call. = FALSE)
  }
  need_overviews <- max(terra::nrow(ref_rast), terra::ncol(ref_rast)) > as.integer(blocksize)
  ovr_counts <- integer(n_expected)
  actual_units <- character(n_expected)
  for (i in seq_len(n_expected)) {
    s_idx <- band_starts[i]
    e_idx <- if (i < n_expected) band_starts[i + 1L] - 1L else length(desc)
    sec   <- desc[s_idx:e_idx]
    if (!is.null(nodata) && is.finite(nodata)) {
      nd_l <- grep("^\\s*NoData Value=", sec, value = TRUE)
      if (length(nd_l) == 0L) {
        stop(sprintf("[COG-Readback] Missing NoData Value on band %d in %s", i, cog_path), call. = FALSE)
      }
      nd_v <- suppressWarnings(as.numeric(sub("^\\s*NoData Value=([^ ]+).*$", "\\1", nd_l[1L])))
      if (is.na(nd_v) || abs(nd_v - as.numeric(nodata)) > max(1e-5 * abs(as.numeric(nodata)), 1e-6)) {
        stop(sprintf("[COG-Readback] Band %d NoData (%s) != expected (%s) in %s",
                     i, as.character(nd_v), as.character(nodata), cog_path), call. = FALSE)
      }
    }
    u_l <- grep("^\\s*Unit Type:\\s*", sec, value = TRUE)
    actual_units[i] <- if (length(u_l) == 0L) "" else trimws(sub("^\\s*Unit Type:\\s*", "", u_l[1L]))

    ov_l <- grep("^\\s*Overviews:", sec, value = TRUE)
    if (need_overviews) {
      if (length(ov_l) == 0L) {
        stop(sprintf("[COG-Readback] Missing internal Overviews on band %d (%dx%d > blocksize %d) in %s",
                     i, terra::nrow(ref_rast), terra::ncol(ref_rast), as.integer(blocksize), cog_path), call. = FALSE)
      }
      dims_m <- regmatches(ov_l[1L], gregexpr("[0-9]+x[0-9]+", ov_l[1L]))[[1L]]
      if (length(dims_m) == 0L) {
        stop(sprintf("[COG-Readback] Unparseable Overviews '%s' on band %d in %s", ov_l[1L], i, cog_path), call. = FALSE)
      }
      wh <- do.call(rbind, lapply(strsplit(dims_m, "x", fixed = TRUE), as.integer))
      min_max_side <- min(pmax(wh[, 1L], wh[, 2L]))
      if (min_max_side > as.integer(blocksize)) {
        stop(sprintf("[COG-Readback] Internal overviews on band %d stop above one block (min max side %d > %d) in %s",
                     i, min_max_side, as.integer(blocksize), cog_path), call. = FALSE)
      }
      ovr_counts[i] <- length(dims_m)
    } else {
      ovr_counts[i] <- length(ov_l)
    }
  }

  rb <- terra::rast(cog_path)
  on.exit(rm(rb), add = TRUE)
  if (!nzchar(terra::crs(rb)) || !terra::same.crs(rb, ref_rast)) {
    stop(sprintf("[COG-Readback] CRS mismatch upon reopening %s", cog_path), call. = FALSE)
  }
  if (!isTRUE(terra::compareGeom(rb, ref_rast, lyrs = TRUE, crs = TRUE, ext = TRUE, rowcol = TRUE, res = TRUE, stopOnError = FALSE))) {
    stop(sprintf("[COG-Readback] Geometry/dimension mismatch upon reopening %s", cog_path), call. = FALSE)
  }
  if (isTRUE(terra::is.rotated(rb))) {
    stop(sprintf("[COG-Readback] Output COG has rotated geotransform: %s", cog_path), call. = FALSE)
  }
  if (terra::nlyr(rb) != n_expected) {
    stop(sprintf("[COG-Readback] Layer count mismatch (%d vs %d) in %s", terra::nlyr(rb), n_expected, cog_path), call. = FALSE)
  }
  ref_nms <- names(ref_rast)
  rb_nms  <- names(rb)
  if (length(ref_nms) == n_expected && all(nzchar(ref_nms)) && !identical(rb_nms, ref_nms)) {
    diff_idx <- which(rb_nms != ref_nms | is.na(rb_nms))
    show_idx <- utils::head(diff_idx, 5L)
    detail   <- paste(sprintf("b%d: expected='%s' actual='%s'", show_idx, ref_nms[show_idx], rb_nms[show_idx]), collapse = "; ")
    stop(sprintf("[COG-Readback] Band names mismatch (%d/%d differ) in %s: %s",
                 length(diff_idx), n_expected, cog_path, detail), call. = FALSE)
  }
  if (!all(terra::datatype(rb) == datatype)) {
    stop(sprintf("[COG-Readback] Datatype mismatch in %s: expected %s, got %s",
                 cog_path, datatype, paste(unique(terra::datatype(rb)), collapse = ",")), call. = FALSE)
  }
  if (!is.null(expected_units)) {
    exp_u <- trimws(rep(as.character(expected_units), length.out = n_expected))
    if (!identical(actual_units, exp_u)) {
      diff_u <- which(actual_units != exp_u)
      show_u <- utils::head(diff_u, 5L)
      u_det  <- paste(sprintf("b%d: expected='%s' actual='%s'", show_u, exp_u[show_u], actual_units[show_u]), collapse = "; ")
      stop(sprintf("[COG-Readback] Embedded GeoTIFF Unit Type mismatch (%d/%d differ) in %s: %s",
                   length(diff_u), n_expected, cog_path, u_det), call. = FALSE)
    }
  }

  il_l <- grep("^\\s*INTERLEAVE=", desc, value = TRUE)
  pr_l <- grep("^\\s*PREDICTOR=", desc, value = TRUE)
  list(
    layout       = "COG",
    blocksize    = as.integer(blocksize),
    interleave   = if (length(il_l) > 0L) sub("^\\s*INTERLEAVE=", "", trimws(il_l[1L])) else NA_character_,
    predictor    = if (length(pr_l) > 0L) sub("^\\s*PREDICTOR=", "", trimws(pr_l[1L])) else NA_character_,
    n_overviews  = if (n_expected > 0L) min(ovr_counts) else 0L
  )
}

#' Write a Cloud-Optimized GeoTIFF (COG) via fast local-disk VRT -> GDAL COG translate,
#' embedding native band descriptions & UnitType tags (zero external sidecars), verifying
#' read-back locally, and committing sequentially + atomically to the destination path.
write_cog_raster <- function(r_stack,
                             out_path,
                             datatype = "FLT4S",
                             nodata = -9999,
                             overview_resampling = "AVERAGE",
                             blocksize = 256L,
                             predictor = "2",
                             band_units = NULL,
                             verify_readback = TRUE,
                             src_band_files = NULL,
                             verify_table = NULL,
                             verify_cols = NULL,
                             verify_rel_tol = 1e-4,
                             verify_band_names = NULL) {
  ov_res <- toupper(trimws(as.character(overview_resampling)[1L]))
  valid_res <- c("AVERAGE", "NEAREST", "MODE", "RMS", "BILINEAR", "CUBIC", "CUBICSPLINE", "LANCZOS", "MIN", "MAX", "MED", "Q1", "Q3", "SUM")
  if (is.na(ov_res) || !nzchar(ov_res) || !ov_res %in% valid_res) {
    stop(sprintf("[COG] Invalid explicit overview_resampling '%s' for %s", as.character(overview_resampling), out_path), call. = FALSE)
  }
  blk_i <- as.integer(blocksize)
  if (is.na(blk_i) || blk_i < 64L) {
    stop(sprintf("[COG] Invalid blocksize '%s' for %s", as.character(blocksize), out_path), call. = FALSE)
  }
  pred_s <- toupper(trimws(as.character(predictor)[1L]))
  if (!pred_s %in% c("2", "3", "YES", "NO")) {
    stop(sprintf("[COG] Invalid predictor '%s' for %s", as.character(predictor), out_path), call. = FALSE)
  }
  ot_map <- c(
    FLT4S = "Float32", FLT8S = "Float64",
    INT1U = "Byte",    INT2U = "UInt16", INT2S = "Int16",
    INT4U = "UInt32",  INT4S = "Int32"
  )
  if (!datatype %in% names(ot_map)) {
    stop(sprintf("[COG] Unsupported datatype '%s' for %s", as.character(datatype), out_path), call. = FALSE)
  }
  gdal_ot <- unname(ot_map[[datatype]])

  n_lyr <- terra::nlyr(r_stack)
  units_vec <- NULL
  if (!is.null(band_units)) {
    bu <- as.character(band_units)
    if (length(bu) == 1L && n_lyr > 1L) bu <- rep(bu, n_lyr)
    if (length(bu) != n_lyr) {
      stop(sprintf("[COG] band_units length (%d) != nlyr (%d) for %s", length(bu), n_lyr, out_path), call. = FALSE)
    }
    units_vec <- bu
  } else {
    u0 <- as.character(terra::units(r_stack))
    if (length(u0) == n_lyr && any(nzchar(u0))) {
      units_vec <- u0
    }
  }

  stage_dir <- tempfile("cog_stage_")
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage_dir, recursive = TRUE, force = TRUE), add = TRUE)

  vrt_f <- file.path(stage_dir, "stack.vrt")
  if (!is.null(src_band_files)) {
    if (length(src_band_files) != n_lyr) {
      stop(sprintf("[COG] src_band_files length (%d) != nlyr (%d) for %s", length(src_band_files), n_lyr, out_path), call. = FALSE)
    }
    sf::gdal_utils("buildvrt", source = as.character(src_band_files), destination = vrt_f, options = c("-separate"))
  } else {
    src_gtiff <- file.path(stage_dir, "src.tif")
    r_clean <- r_stack
    terra::units(r_clean) <- rep("", n_lyr)
    terra::writeRaster(
      r_clean, src_gtiff,
      filetype  = "GTiff",
      datatype  = datatype,
      NAflag    = nodata,
      gdal      = c("COMPRESS=NONE", "TILED=YES", "BIGTIFF=IF_SAFER"),
      overwrite = TRUE
    )
    sf::gdal_utils("buildvrt", source = src_gtiff, destination = vrt_f)
  }

  ## Inject clean XML-escaped <Description> and <UnitType> metadata into VRT bands
  bnd_names <- names(r_stack)
  lns <- readLines(vrt_f, warn = FALSE)
  lns <- lns[!grepl("^[[:space:]]*<(Description|UnitType)>.*</(Description|UnitType)>[[:space:]]*$", lns)]
  xml_esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;",  x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  out_lns <- character(length(lns) + 2L * n_lyr)
  oi <- 0L
  bi <- 0L
  for (ln in lns) {
    oi <- oi + 1L
    out_lns[oi] <- ln
    if (grepl("<VRTRasterBand", ln, fixed = TRUE)) {
      bi <- bi + 1L
      if (length(bnd_names) == n_lyr && !is.na(bnd_names[bi]) && nzchar(bnd_names[bi])) {
        oi <- oi + 1L
        out_lns[oi] <- sprintf("    <Description>%s</Description>", xml_esc(bnd_names[bi]))
      }
      if (!is.null(units_vec) && !is.na(units_vec[bi]) && nzchar(units_vec[bi])) {
        oi <- oi + 1L
        out_lns[oi] <- sprintf("    <UnitType>%s</UnitType>", xml_esc(units_vec[bi]))
      }
    }
  }
  writeLines(out_lns[seq_len(oi)], vrt_f)

  gdal_threads <- Sys.getenv("GDAL_NUM_THREADS", "ALL_CPUS")
  if (!nzchar(gdal_threads)) gdal_threads <- "ALL_CPUS"

  tr_opts <- c(
    "-of", "COG",
    "-ot", gdal_ot,
    if (!is.null(nodata) && is.finite(nodata)) c("-a_nodata", as.character(nodata)) else character(),
    "-co", "COMPRESS=DEFLATE",
    "-co", paste0("PREDICTOR=", pred_s),
    "-co", paste0("BLOCKSIZE=", blk_i),
    "-co", "BIGTIFF=IF_SAFER",
    "-co", "OVERVIEWS=AUTO",
    "-co", paste0("OVERVIEW_RESAMPLING=", ov_res),
    "-co", paste0("NUM_THREADS=", gdal_threads)
  )
  if (n_lyr > 1L) {
    gdal_mm <- regmatches(terra::gdal(), regexpr("^[0-9]+\\.[0-9]+", terra::gdal()))
    if (length(gdal_mm) == 1L && nzchar(gdal_mm) &&
        isTRUE(tryCatch(utils::compareVersion(gdal_mm, "3.11") >= 0L, error = function(e) FALSE))) {
      tr_opts <- c(tr_opts, "-co", "INTERLEAVE=BAND")
    }
  }

  cog_local <- file.path(stage_dir, "out.tif")
  sf::gdal_utils("translate", source = vrt_f, destination = cog_local, options = tr_opts)

  norm_out <- tryCatch(normalizePath(out_path, winslash = "/", mustWork = FALSE), error = function(e) as.character(out_path))

  rb_meta <- NULL
  if (isTRUE(verify_readback)) {
    rb_meta <- verify_cog_readback(
      cog_local, r_stack,
      datatype       = datatype,
      nodata         = nodata,
      blocksize      = blk_i,
      expected_units = units_vec
    )
  }

  if (!is.null(verify_table) && length(verify_cols) > 0L) {
    vt_res <- verify_raster_vs_table(
      cog_local, verify_table,
      extensive_cols = verify_cols,
      rel_tol        = verify_rel_tol,
      band_names     = verify_band_names
    )
    if (!exists(".LAST_COG_VERIFY", envir = .GlobalEnv, inherits = FALSE)) {
      assign(".LAST_COG_VERIFY", new.env(parent = emptyenv()), envir = .GlobalEnv)
    }
    assign(norm_out, vt_res, envir = get(".LAST_COG_VERIFY", envir = .GlobalEnv))
  }

  cog_bytes <- as.numeric(file.info(cog_local)$size)
  cog_md5 <- tryCatch(unname(tools::md5sum(cog_local)[1L]), error = function(e) NA_character_)
  if (!exists(".GEO_MD5_CACHE", envir = .GlobalEnv, inherits = FALSE)) {
    assign(".GEO_MD5_CACHE", new.env(parent = emptyenv()), envir = .GlobalEnv)
  }
  assign(norm_out, list(md5 = cog_md5, bytes = cog_bytes), envir = get(".GEO_MD5_CACHE", envir = .GlobalEnv))

  copy_file_atomic(cog_local, out_path)
  for (stale_sfx in c(".aux.xml", ".aux.json", ".ovr")) {
    stale_f <- paste0(out_path, stale_sfx)
    if (file.exists(stale_f)) {
      unlink(stale_f, force = TRUE)
      if (file.exists(stale_f)) {
        stop(sprintf("[COGWrite] Forbidden external sidecar could not be removed: %s", stale_f), call. = FALSE)
      }
    }
  }

  reg <- .get_geo_io_registry()
  reg$written[[length(reg$written) + 1L]] <- list(
    path                = norm_out,
    format              = "COG",
    nrows               = as.integer(terra::nrow(r_stack)),
    ncols               = as.integer(terra::ncol(r_stack)),
    nlyr                = as.integer(n_lyr),
    datatype            = datatype,
    nodata              = nodata,
    blocksize           = blk_i,
    predictor           = if (!is.null(rb_meta) && !is.na(rb_meta$predictor)) rb_meta$predictor else pred_s,
    interleave          = if (!is.null(rb_meta) && !is.na(rb_meta$interleave)) rb_meta$interleave else "PIXEL",
    overview_resampling = ov_res,
    n_overviews         = if (!is.null(rb_meta)) rb_meta$n_overviews else NA_integer_,
    units               = if (!is.null(units_vec)) unique(units_vec) else character(),
    file_bytes          = as.numeric(file.info(out_path)$size),
    written_utc         = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  assign(".GEO_IO_REGISTRY", reg, envir = .GlobalEnv)
  invisible(out_path)
}

#' Retrieve precomputed local-SSD conservation check result for a written COG (if available)
.get_last_cog_verify <- function(out_path) {
  if (!exists(".LAST_COG_VERIFY", envir = .GlobalEnv, inherits = FALSE)) return(NULL)
  norm_out <- tryCatch(normalizePath(out_path, winslash = "/", mustWork = FALSE), error = function(e) as.character(out_path))
  v_env <- get(".LAST_COG_VERIFY", envir = .GlobalEnv)
  if (exists(norm_out, envir = v_env, inherits = FALSE)) get(norm_out, envir = v_env, inherits = FALSE) else NULL
}

#' Verify double-precision sum agreement between exported COG extensive bands and source table
verify_raster_vs_table <- function(cog_path, table_dt, extensive_cols,
                                   rel_tol = 1e-4, abs_floor = 1e-6,
                                   band_names = NULL) {
  check_file_hydrated(cog_path, check_magic = TRUE)
  dt <- data.table::as.data.table(table_dt)
  if (length(extensive_cols) == 0L) {
    stop(sprintf("[RasterCheck] No extensive_cols supplied for %s.", basename(cog_path)))
  }
  miss_dt <- setdiff(extensive_cols, names(dt))
  if (length(miss_dt) > 0L) {
    stop(sprintf("[RasterCheck] Extensive column(s) missing from source table for %s: %s",
                 basename(cog_path), paste(miss_dt, collapse = ", ")))
  }
  r_chk <- terra::rast(cog_path)
  on.exit(rm(r_chk), add = TRUE)
  miss_bands <- setdiff(extensive_cols, names(r_chk))
  if (length(miss_bands) > 0L) {
    if (!is.null(band_names) && length(band_names) == terra::nlyr(r_chk) && all(extensive_cols %in% band_names)) {
      warning(sprintf("[RasterCheck] Band names not preserved in %s metadata; resolving %d extensive band(s) by index.",
                      basename(cog_path), length(extensive_cols)))
      band_idx <- match(extensive_cols, band_names)
      r_sub <- r_chk[[band_idx]]
    } else {
      stop(sprintf("[RasterCheck] Band(s) missing in %s: %s",
                   basename(cog_path), paste(miss_bands, collapse = ", ")))
    }
  } else {
    r_sub <- r_chk[[extensive_cols]]
  }

  g_sums <- terra::global(r_sub, "sum", na.rm = TRUE)
  rt_errs <- vapply(seq_along(extensive_cols), function(i) {
    b <- extensive_cols[i]
    v_ras <- as.numeric(g_sums[i, 1L])
    v_tbl <- sum(as.numeric(dt[[b]]), na.rm = TRUE)
    if (!is.finite(v_ras)) {
      if (abs(v_tbl) > abs_floor) {
        stop(sprintf("[RasterCheck] Raster band '%s' in %s is all-NA/non-finite while table sum = %.4g",
                     b, basename(cog_path), v_tbl))
      }
      v_ras <- 0
    }
    denom <- max(abs(v_tbl), abs_floor)
    abs(v_ras - v_tbl) / denom
  }, numeric(1))
  names(rt_errs) <- extensive_cols

  max_rt_err <- max(rt_errs, na.rm = TRUE)
  worst_band <- names(which.max(rt_errs))[1L]
  if (max_rt_err > rel_tol) {
    stop(sprintf(
      "[RasterCheck] Conservation check FAILED on %s band '%s': rel_diff=%.4e > %.4e",
      basename(cog_path), worst_band, max_rt_err, rel_tol
    ))
  }
  list(max_rel_diff = max_rt_err, worst_band = worst_band, per_band_rel_diff = rt_errs)
}

#' Collect geospatial & R runtime versions (spatial-downscaling.md Principle 8 item 8)
ext_soft_versions <- function() {
  sf_ext <- tryCatch(as.list(sf::sf_extSoftVersion()), error = function(e) {
    warning(sprintf("[Sidecar] sf_extSoftVersion failed: %s", conditionMessage(e)), call. = FALSE)
    list()
  })
  pkg_v <- function(p) if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else NA_character_
  list(
    r_version = R.version.string,
    packages = list(
      terra       = pkg_v("terra"),
      sf          = pkg_v("sf"),
      data.table  = pkg_v("data.table"),
      arrow       = pkg_v("arrow"),
      eurostat    = pkg_v("eurostat"),
      cascadecore = if (exists(".CASCADE_ENGINE", envir = .GlobalEnv)) get(".CASCADE_ENGINE", envir = .GlobalEnv)$version else pkg_v("cascadecore")
    ),
    system_libs = sf_ext
  )
}

#' Safe git metadata helper (no-op without warnings when .git or git CLI is unavailable)
safe_git_cmd <- function(...) {
  if (!nzchar(Sys.which("git")) || !dir.exists(".git")) return(character())
  out <- tryCatch(suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE)), error = function(e) character())
  st <- attr(out, "status")
  if (!is.null(st) && st != 0L) return(character())
  out
}

#' Write schema-structured JSON sidecar (<file>.json) with all 9 Principle 8 groups
write_output_sidecar <- function(data_path,
                                 product_name,
                                 run_id,
                                 nuts0_id = "EU",
                                 year = NA_character_,
                                 domain = "ibiom",
                                 spatial_meta = NULL,
                                 bands_df = NULL,
                                 legend_file = NULL,
                                 validation_summary = NULL,
                                 manifest_path = NULL,
                                 config_list = NULL,
                                 uncertainty_note = NULL,
                                 citation = NULL,
                                 region = NULL) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("[Sidecar] Package 'jsonlite' is required to write JSON sidecars.", call. = FALSE)
  }
  reg_val <- if (!is.null(region) && nzchar(region)) region else nuts0_id
  f_size  <- as.numeric(file.info(data_path)$size)
  norm_data_path <- tryCatch(normalizePath(data_path, winslash = "/", mustWork = FALSE), error = function(e) as.character(data_path))

  md5_val <- NULL
  if (exists(".GEO_MD5_CACHE", envir = .GlobalEnv, inherits = FALSE)) {
    m_env <- get(".GEO_MD5_CACHE", envir = .GlobalEnv)
    if (exists(norm_data_path, envir = m_env, inherits = FALSE)) {
      cached <- get(norm_data_path, envir = m_env, inherits = FALSE)
      if (!is.na(cached$md5) && isTRUE(f_size == cached$bytes)) {
        md5_val <- cached$md5
      }
    }
  }
  if (is.null(md5_val)) {
    md5_val <- tryCatch(unname(tools::md5sum(data_path)[1]), error = function(e) {
      warning(sprintf("[Sidecar] Failed to compute MD5 for %s: %s", data_path, conditionMessage(e)), call. = FALSE)
      NA_character_
    })
  }

  if (!exists(".SIDECAR_STATIC_CACHE", envir = .GlobalEnv, inherits = FALSE)) {
    assign(".SIDECAR_STATIC_CACHE", new.env(parent = emptyenv()), envir = .GlobalEnv)
  }
  sc_env <- get(".SIDECAR_STATIC_CACHE", envir = .GlobalEnv)
  if (!exists("git_commit", envir = sc_env, inherits = FALSE)) {
    git_cmd <- function(...) {
      out <- safe_git_cmd(...)
      if (length(out) == 0L) NA_character_ else out[1L]
    }
    assign("git_commit", git_cmd("rev-parse", "HEAD"), envir = sc_env)
    assign("git_branch", git_cmd("rev-parse", "--abbrev-ref", "HEAD"), envir = sc_env)
  }
  cur_cascade <- if (exists(".CASCADE_ENGINE", envir = .GlobalEnv, inherits = FALSE)) get(".CASCADE_ENGINE", envir = .GlobalEnv)$version else NULL
  if (!exists("software", envir = sc_env, inherits = FALSE) || !identical(get("cascade_ver", envir = sc_env, inherits = FALSE), cur_cascade)) {
    assign("software", ext_soft_versions(), envir = sc_env)
    assign("cascade_ver", cur_cascade, envir = sc_env)
  }

  leg_md5 <- NA_character_
  if (!is.null(legend_file) && file.exists(legend_file)) {
    norm_leg <- tryCatch(normalizePath(legend_file, winslash = "/", mustWork = FALSE), error = function(e) as.character(legend_file))
    leg_key <- paste0("leg__", norm_leg)
    leg_sz  <- as.numeric(file.info(legend_file)$size)
    cached_leg <- if (exists(leg_key, envir = sc_env, inherits = FALSE)) get(leg_key, envir = sc_env, inherits = FALSE) else NULL
    if (!is.null(cached_leg) && isTRUE(leg_sz == cached_leg$bytes)) {
      leg_md5 <- cached_leg$md5
    } else {
      leg_md5 <- unname(tools::md5sum(legend_file)[1])
      assign(leg_key, list(md5 = leg_md5, bytes = leg_sz), envir = sc_env)
    }
  }

  if (is.null(uncertainty_note)) {
    uncertainty_note <- if (identical(domain, "cropland")) {
      "Deterministic constrained area allocation via cascadecore::downscale() anchored to FAO/GLOBIOM/AQUASTAT targets and spatial crop priors; spatial uncertainty layers are not sampled."
    } else if (identical(domain, "pasture")) {
      "Deterministic 2D IPF allocation via cascadecore::fienberg() anchored to FAOSTAT EK/GLE/QCL/EMN accounts and Eurostat FSS NUTS2 spatial priors; spatial uncertainty layers are not sampled."
    } else {
      "Deterministic declared point estimate generated by iBIOM_CropMapping using cascadecore; spatial uncertainty layers are not sampled."
    }
  }
  if (is.null(citation)) {
    citation <- "iBIOM CropMapping & Pasture-Livestock Disaggregation Pipeline; LAMASUS 100 m LUM v1.0.0 (DOI: 10.5281/zenodo.21787459); EPIC-IIASA; FAOSTAT; Eurostat."
  }

  sidecar <- list(
    identity = list(
      product_name = product_name,
      domain       = domain,
      version      = run_id,
      file_name    = basename(data_path),
      file_md5     = md5_val,
      file_bytes   = f_size,
      created_utc  = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    ),
    content = list(
      scenario = run_id,
      nuts0_id = reg_val,
      period   = as.character(year),
      bands    = if (!is.null(bands_df)) as.data.frame(bands_df) else NULL
    ),
    spatial = if (!is.null(spatial_meta)) spatial_meta else list(
      crs_epsg    = "EPSG:3035",
      grid_id_col = "grid_id",
      nodata      = NULL
    ),
    legend = list(
      class_table_file = if (!is.null(legend_file)) basename(legend_file) else NULL,
      class_table_md5  = leg_md5
    ),
    lineage = list(
      run_id        = run_id,
      manifest_path = manifest_path,
      git_commit    = get("git_commit", envir = sc_env, inherits = FALSE),
      git_branch    = get("git_branch", envir = sc_env, inherits = FALSE),
      config        = config_list
    ),
    uncertainty = list(
      mode = "declared_point_estimate",
      note = uncertainty_note
    ),
    validation = if (!is.null(validation_summary)) validation_summary else list(status = "see_run_report"),
    software   = get("software", envir = sc_env, inherits = FALSE),
    terms = list(
      license  = "IIASA / LAMASUS Project Internal & Research Use",
      citation = citation
    )
  )
  out_json <- paste0(data_path, ".json")
  write_lines_atomic(jsonlite::toJSON(sidecar, auto_unbox = TRUE, pretty = TRUE, null = "null"), out_json)
  invisible(out_json)
}

#' Compute weighted KL divergence between allocation shares a_mat and prior matrix p_mat
#' (spatial-downscaling.md Verification Checklist: Prior Adherence D_r)
compute_kl_divergence <- function(a_mat, p_mat, weights) {
  a <- as.matrix(a_mat)
  p <- as.matrix(p_mat)
  w <- as.numeric(weights)
  valid <- is.finite(w) & w > 0 & rowSums(a, na.rm = TRUE) > 0
  if (!any(valid)) return(NA_real_)
  a <- a[valid, , drop = FALSE]
  p <- p[valid, , drop = FALSE]
  w <- w[valid]
  a <- sweep(pmax(a, 0), 1L, rowSums(pmax(a, 0)), "/")
  p <- pmax(p, 1e-12)
  p <- sweep(p, 1L, rowSums(p), "/")
  kl_row <- rowSums(ifelse(a > 0, a * log(a / p), 0))
  sum(w * kl_row) / sum(w)
}

#' Resolve a 100 m LUM GeoTIFF across WKUBE / accli / local roots for a given year
resolve_lum_raster <- function(year, lum_dir = NULL, input_dir = "input", must_exist = TRUE) {
  yr <- as.character(year)
  candidates <- character()

  env_lum <- Sys.getenv("LUM_DIR", "")
  roots <- unique(c(
    if (!is.null(lum_dir) && nzchar(lum_dir)) lum_dir else character(),
    if (nzchar(env_lum)) env_lum else character()
  ))
  for (rt in roots) {
    rt <- sub("/+$", "", rt)
    candidates <- c(
      candidates,
      file.path(rt, yr, sprintf("ibiom_LUM_europe_100m_%s.tif", yr)),
      file.path(rt, sprintf("ibiom_LUM_europe_100m_%s.tif", yr)),
      file.path(rt, yr, sprintf("LUM_fit_with_energy_levels_and_new_FM_%s.tif", yr)),
      file.path(rt, sprintf("LUM_%s.tif", yr))
    )
  }

  candidates <- c(
    candidates,
    sprintf("/mnt/wdrv/iBIOM_Explorer/Land_use_and_management/%s/ibiom_LUM_europe_100m_%s.tif", yr, yr),
    sprintf("/mnt/wdrv/Data/resulting_data/ibiom_LUM_europe_100m_%s", yr),
    path.expand(sprintf("~/accelerator/mnt/ibiom/iBIOM_Explorer/Land_use_and_management/%s/ibiom_LUM_europe_100m_%s.tif", yr, yr)),
    file.path(input_dir, "iBIOM_Explorer/Land_use_and_management", yr, sprintf("ibiom_LUM_europe_100m_%s.tif", yr)),
    file.path(input_dir, "LUM_data", yr, sprintf("ibiom_LUM_europe_100m_%s.tif", yr)),
    file.path(input_dir, "LUM_data", sprintf("ibiom_LUM_europe_100m_%s.tif", yr)),
    file.path(input_dir, "LUM_data", sprintf("LUM_%s.tif", yr))
  )
  candidates <- unique(candidates[nzchar(candidates)])

  for (cand in candidates) {
    if (file.exists(cand)) {
      sz <- file.info(cand)$size
      if (!is.na(sz) && sz > 0) return(cand)
    }
  }

  if (isTRUE(must_exist)) {
    stop(sprintf(
      "[LUM] Could not locate a hydrated LUM raster for year '%s'. Checked:\n  - %s",
      yr, paste(candidates, collapse = "\n  - ")
    ), call. = FALSE)
  }
  ""
}

#' Resolve an input file or directory across local input_dir, SHARED_INPUT_DIR, and accli mount
resolve_input_path <- function(rel_path,
                               input_dir = "input",
                               shared_input_dir = Sys.getenv("SHARED_INPUT_DIR", "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")) {
  roots <- unique(c(
    if (!is.null(input_dir) && nzchar(input_dir)) input_dir else character(),
    if (!is.null(shared_input_dir) && nzchar(shared_input_dir)) shared_input_dir else character(),
    path.expand("~/accelerator/mnt/ibiom/Data/preprocessed_data/iBIOM_CropMapping_input")
  ))
  for (rt in roots) {
    cand <- file.path(rt, rel_path)
    if (dir.exists(cand)) return(cand)
    if (file.exists(cand)) {
      sz <- file.info(cand)$size
      if (!is.na(sz) && sz > 0) return(cand)
    }
  }
  file.path(input_dir, rel_path)
}

#' Build canonical 1 km EEA grid_id string from EPSG:3035 origin coordinates
make_grid_id_1km <- function(x_laea_m, y_laea_m) {
  sprintf("1kmE%dN%d", as.integer(round(x_laea_m / 1000)), as.integer(round(y_laea_m / 1000)))
}

#' Boundary adapter: normalize external/legacy spatial identifiers to canonical snake_case
standardize_spatial_keys <- function(dt) {
  d <- data.table::copy(data.table::as.data.table(dt))
  rename_map <- c(
    CELLCODE  = "grid_id",
    EEA_1kmID = "grid_id",
    EOFORIGIN = "x_laea_m",
    NOFORIGIN = "y_laea_m",
    SimUID    = "simu_id",
    simuID    = "simu_id",
    NUTS0     = "nuts0_id",
    lama.regs = "nuts0_id",
    lama.reg  = "nuts0_id",
    region    = "nuts0_id",
    NUTS2     = "nuts2_id",
    NUTS_ID   = "nuts_id",
    LUM.class = "lum_class",
    years     = "year",
    countries = "country_label"
  )
  for (old_nm in names(rename_map)) {
    new_nm <- rename_map[[old_nm]]
    if (old_nm %in% names(d) && !new_nm %in% names(d)) {
      data.table::setnames(d, old_nm, new_nm)
    }
  }
  d
}

#' Boundary adapter: normalize external/legacy crop columns to canonical snake_case
standardize_crop_columns <- function(dt) {
  d <- data.table::copy(data.table::as.data.table(dt))
  rename_map <- c(
    GLOBIOM     = "crop_code",
    GLOBIOM_abr = "crop_code",
    lu.to       = "crop_code",
    Scen        = "mgmt_class",
    YLD         = "yield_t_ha",
    YLDG        = "yield_t_ha",
    FTN         = "n_fert_kg_ha",
    IRGA        = "irri_water_mm",
    OCPD        = "soc_t_c_ha",
    OCPD.init   = "soc_t_c_ha",
    dOCPD       = "soc_flux_t_c_ha_yr"
  )
  for (old_nm in names(rename_map)) {
    new_nm <- rename_map[[old_nm]]
    if (old_nm %in% names(d) && !new_nm %in% names(d)) {
      data.table::setnames(d, old_nm, new_nm)
    }
  }
  d
}

#' Normalize FAOSTAT / AQUASTAT country name aliases to country_lookup$faostat_name
normalize_faostat_area_names <- function(area_vec) {
  x <- as.character(area_vec)
  aliases <- c(
    "United Kingdom of Great Britain and Northern Ireland" = "Great-Britain",
    "Netherlands (Kingdom of the)"                         = "Netherlands",
    "Turkiye"                                              = "Türkiye",
    "Turkey"                                               = "Türkiye"
  )
  m <- x %in% names(aliases)
  if (any(m)) x[m] <- unname(aliases[x[m]])
  x
}

#' Resolve year-matched Bonn irrigation raster with clamping & 2010 fallback
resolve_irri_raster <- function(year = "2010",
                                input_dir = "input",
                                shared_input_dir = Sys.getenv("SHARED_INPUT_DIR", "/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input")) {
  req_yr <- suppressWarnings(as.integer(as.character(year)[1L]))
  if (is.na(req_yr)) {
    stop(sprintf("[Irrigation] Unparseable year '%s' in resolve_irri_raster().", as.character(year)[1L]))
  }
  yr_num <- min(2020L, max(2010L, req_yr))
  cand <- resolve_input_path(sprintf("irrigation_Bonn/Total_IR_A_%d.tif", yr_num),
                             input_dir = input_dir, shared_input_dir = shared_input_dir)
  if (file.exists(cand) && isTRUE(file.info(cand)$size > 0)) {
    res <- cand
    used_yr <- yr_num
    if (used_yr != req_yr) {
      message(sprintf("  [Irrigation] Year %d outside Bonn range [2010..2020]; using %s (year %d).",
                      req_yr, basename(res), used_yr))
    }
  } else {
    res <- resolve_input_path("irrigation_Bonn/Total_IR_A_2010.tif",
                              input_dir = input_dir, shared_input_dir = shared_input_dir)
    used_yr <- 2010L
    if (used_yr != req_yr) {
      message(sprintf("  [Irrigation] Total_IR_A_%d.tif not found (requested %d); falling back to %s",
                      yr_num, req_yr, res))
    }
  }
  attr(res, "year_fallback")  <- (used_yr != req_yr)
  attr(res, "requested_year") <- req_yr
  attr(res, "used_year")      <- used_yr
  res
}

#' Load and standardize an external EPIC or legacy GLOBIOM RDS table
normalize_epic_tbl <- function(path) {
  check_file_hydrated(path, check_magic = TRUE)
  dt <- standardize_crop_columns(standardize_spatial_keys(readRDS(path)))
  if ("CROP" %in% names(dt) && !"epic_crop_code" %in% names(dt)) {
    data.table::setnames(dt, "CROP", "epic_crop_code")
  }
  for (col in intersect(c("simu_id", "mgmt_class", "epic_crop_code", "crop_code"), names(dt))) {
    data.table::set(dt, j = col, value = as.character(dt[[col]]))
  }
  dt
}

#' Deterministic file name resolvers shared by producer and consumer (Principle 13.2)
country_rds_path <- function(result_tag, domain, nuts0_id, year) {
  file.path(get_output_dir(), result_tag, sprintf("%s_%s_%s_%s.rds", domain, nuts0_id, year, result_tag))
}

country_fail_path <- function(result_tag, domain, nuts0_id, year) {
  file.path(get_output_dir(), result_tag, sprintf("FAILED_%s_%s_%s_%s.rds", domain, nuts0_id, year, result_tag))
}

#' Conservation ledger append helper
new_ledger_entry <- function(stage, nuts0_id, year, quantity, unit, value,
                             ref_value = NA_real_, note = "") {
  rel_diff <- if (!is.na(ref_value) && abs(ref_value) > 0) (value - ref_value) / abs(ref_value) else NA_real_
  data.frame(
    stage     = stage,
    nuts0_id  = as.character(nuts0_id),
    year      = as.character(year),
    quantity  = quantity,
    unit      = unit,
    value     = as.numeric(value),
    ref_value = as.numeric(ref_value),
    rel_diff  = as.numeric(rel_diff),
    note      = as.character(note),
    stringsAsFactors = FALSE
  )
}

#' Record an explicit fallback event for the run manifest (Principle 2 & 9)
new_fallback_entry <- function(stage, nuts0_id, year, kind, requested, used,
                               affected_share = NA_real_, reason = "") {
  data.frame(
    stage          = stage,
    nuts0_id       = as.character(nuts0_id),
    year           = as.character(year),
    kind           = kind,
    requested      = as.character(requested),
    used           = as.character(used),
    affected_share = as.numeric(affected_share),
    reason         = as.character(reason),
    stringsAsFactors = FALSE
  )
}

#' Render Markdown report lines to atomic .md and HTML without setwd()
#' Default self_contained = FALSE preserves relative fig/ assets per reporting-publication.md Principle 4.
render_report_html <- function(md_lines, md_path, title, self_contained = FALSE, extra_css = "") {
  if (!requireNamespace("markdown", quietly = TRUE)) {
    stop("[Report] Package 'markdown' is required to render HTML reports.", call. = FALSE)
  }
  lines <- unlist(md_lines)
  write_lines_atomic(lines, md_path)

  css <- paste0(
    "body{font-family:Segoe UI,Helvetica,Arial,sans-serif;max-width:1100px;margin:2em auto;padding:0 1em;line-height:1.45;color:#222}",
    "blockquote{border-left:4px solid #c0392b;background:#fdf2f2;padding:8px 12px;margin:1em 0}",
    "table{border-collapse:collapse;font-size:0.85em;margin:0.5em 0 1em}th,td{border:1px solid #ccc;padding:3px 8px}th{background:#f0f3f7}",
    "img{max-width:100%}code{background:#f4f4f4;padding:0 3px}h1{font-size:1.5em}h2{border-bottom:1px solid #ddd;padding-bottom:3px}",
    extra_css
  )
  html <- markdown::mark(text = paste(lines, collapse = "\n"), options = "+tables")
  if (isTRUE(self_contained)) {
    rep_dir <- dirname(md_path)
    for (img in unique(regmatches(html, gregexpr('src="fig/[^"]+"', html))[[1]])) {
      p <- sub('^src="(.*)"$', "\\1", img)
      img_abs <- file.path(rep_dir, p)
      if (file.exists(img_abs)) {
        html <- gsub(img, paste0('src="', knitr::image_uri(img_abs), '"'), html, fixed = TRUE)
      }
    }
  }
  html_path <- sub("[.]md$", ".html", md_path)
  write_lines_atomic(
    c("<!DOCTYPE html><html><head><meta charset=\"utf-8\">",
      sprintf("<title>%s</title><style>%s</style></head><body>", title, css),
      html, "</body></html>"),
    html_path
  )
  invisible(list(md_path = md_path, html_path = html_path))
}

#' Load the canonical cascade-core engine once per session and record provenance
ensure_cascade_engine <- function(reload = FALSE) {
  if (!isTRUE(reload) && exists(".CASCADE_ENGINE", envir = .GlobalEnv)) {
    return(invisible(get(".CASCADE_ENGINE", envir = .GlobalEnv)))
  }

  env_path <- Sys.getenv("CASCADE_CORE_PATH", "")
  if (nzchar(env_path)) {
    path   <- env_path
    source <- "CASCADE_CORE_PATH"
  } else if (file.exists(file.path("external", "cascade-core", "DESCRIPTION"))) {
    path   <- file.path("external", "cascade-core")
    source <- "vendored external/cascade-core"
  } else if (file.exists(file.path("..", "cascade-core", "DESCRIPTION"))) {
    path   <- file.path("..", "cascade-core")
    source <- "sibling ../cascade-core"
  } else if (requireNamespace("cascadecore", quietly = TRUE)) {
    path   <- "installed"
    source <- "installed package"
  } else {
    stop(
      "[cascade-core] Engine not found at external/cascade-core, ../cascade-core, or installed library. ",
      "Initialize external/cascade-core or set CASCADE_CORE_PATH.",
      call. = FALSE
    )
  }

  git_info <- function(dir) {
    if (!nzchar(Sys.which("git")) || !dir.exists(dir)) {
      return(list(commit = NA_character_, branch = NA_character_, dirty = NA))
    }
    g <- function(...) {
      out <- suppressWarnings(system2("git", c("-C", dir, ...), stdout = TRUE, stderr = FALSE))
      if (!is.null(attr(out, "status")) && attr(out, "status") != 0) character() else out
    }
    commit <- g("rev-parse", "HEAD")
    if (!length(commit)) return(list(commit = NA_character_, branch = NA_character_, dirty = NA))
    list(
      commit = commit[1L],
      branch = paste(g("rev-parse", "--abbrev-ref", "HEAD"), collapse = ""),
      dirty  = length(g("status", "--porcelain", "--untracked-files=no")) > 0L
    )
  }

  pinned <- NA_character_
  if (nzchar(Sys.which("git"))) {
    pin_out <- suppressWarnings(system2("git", c("ls-tree", "HEAD", "external/cascade-core"), stdout = TRUE, stderr = FALSE))
    hit <- grep("^160000 commit", pin_out, value = TRUE)
    if (length(hit)) pinned <- sub("^160000 commit ([0-9a-f]+)\t.*$", "\\1", hit[1L])
  }

  if (identical(path, "installed")) {
    suppressMessages(library(cascadecore))
    info <- list(
      path    = "installed",
      source  = source,
      version = as.character(utils::packageVersion("cascadecore")),
      commit  = NA_character_,
      branch  = NA_character_,
      dirty   = NA
    )
  } else {
    if (!file.exists(file.path(path, "DESCRIPTION"))) {
      stop(sprintf("[cascade-core] '%s' is not an R package checkout.", path), call. = FALSE)
    }
    if (!requireNamespace("devtools", quietly = TRUE)) {
      stop("[cascade-core] 'devtools' package is required to load ", path, call. = FALSE)
    }
    suppressMessages(devtools::load_all(path, quiet = TRUE))
    desc <- read.dcf(file.path(path, "DESCRIPTION"), fields = "Version")
    info <- c(
      list(
        path    = normalizePath(path, winslash = "/"),
        source  = source,
        version = unname(desc[1L, "Version"])
      ),
      git_info(path)
    )
  }

  req_fns <- c("fienberg", "downscale", "downscale_control")
  miss_fns <- req_fns[!vapply(req_fns, function(fn) {
    exists(fn, where = asNamespace("cascadecore"), mode = "function")
  }, logical(1))]
  if (length(miss_fns) > 0L) {
    stop(sprintf("[cascade-core] Loaded cascadecore namespace is missing: %s",
                 paste(miss_fns, collapse = ", ")), call. = FALSE)
  }

  info$pinned_commit <- pinned
  info$matches_pin <- !is.na(info$commit) && !is.na(pinned) && identical(info$commit, pinned)
  assign(".CASCADE_ENGINE", info, envir = .GlobalEnv)
  message(sprintf(
    "  [cascade-core] Loaded cascadecore v%s (%s: %s, commit %s%s)",
    info$version, info$source, info$path,
    if (is.na(info$commit)) "untracked/vendored" else substr(info$commit, 1L, 7L),
    if (isTRUE(info$dirty)) ", uncommitted changes" else ""
  ))
  invisible(info)
}

#' Prune per-country intermediates and redundant RDS duplicates after EU aggregation & reporting
#' Keeps only EU-wide COGs (raster_res/), Parquet tables (aggregated/*.parquet, simu_res/*.parquet),
#' catalogues, reports/summaries, and JSON manifests.
prune_domain_intermediates <- function(out_root, domain, run_id) {
  if (!dir.exists(out_root)) return(invisible(integer(0)))
  esc_id <- gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", as.character(run_id)[1L])
  pat <- sprintf("^(FAILED_)?%s_[A-Za-z0-9]+_[0-9]{4}_%s\\.rds$", domain, esc_id)
  ctry_rds <- list.files(out_root, pattern = pat, full.names = TRUE)
  dup_rds <- if (identical(domain, "pasture")) {
    c(
      file.path(out_root, "aggregated", sprintf("%s_pasture_aggregated.rds", run_id)),
      file.path(out_root, "simu_res",   sprintf("%s_pasture_simu_res.rds", run_id))
    )
  } else {
    c(
      file.path(out_root, "aggregated", sprintf("%s_cropland_aggregated.rds", run_id)),
      file.path(out_root, "simu_res",   sprintf("%s_cropland_simu_globiom.rds", run_id))
    )
  }

  c_dir <- file.path(out_root, "country_res")
  c_interm <- character()
  if (dir.exists(c_dir)) {
    c_rds <- list.files(c_dir, pattern = "\\.rds$", full.names = TRUE)
    c_100 <- list.files(
      c_dir,
      pattern = sprintf("^%s_(pasture_100m|cropland_summary_100m)_[A-Za-z0-9]+_[0-9]{4}\\.tif(\\.json)?$", esc_id),
      full.names = TRUE
    )
    c_1k_pq <- list.files(
      c_dir,
      pattern = sprintf("^%s_(pasture|cropland)_1km_[A-Za-z0-9]+_[0-9]{4}\\.parquet(\\.json)?$", esc_id),
      full.names = TRUE
    )
    c_interm <- c(c_rds, c_100, c_1k_pq)
  }

  targets <- unique(c(ctry_rds, dup_rds, c_interm))
  targets <- targets[file.exists(targets)]
  if (length(targets) > 0L) unlink(targets, force = TRUE)

  removed_cdir <- FALSE
  if (dir.exists(c_dir) && length(list.files(c_dir, all.files = TRUE, no.. = TRUE)) == 0L) {
    unlink(c_dir, recursive = TRUE, force = TRUE)
    removed_cdir <- TRUE
  }
  message(sprintf("  [Prune] Removed %d intermediate %s file(s)%s under %s",
                  length(targets), domain, if (removed_cdir) " and empty country_res/" else "", out_root))
  invisible(length(targets))
}

if (!file.exists("codes/support/fun_spatial_mapping.R")) {
  stop("[fun_contracts] Required file codes/support/fun_spatial_mapping.R not found; ensure working directory is repository root.", call. = FALSE)
}
source("codes/support/fun_spatial_mapping.R")

