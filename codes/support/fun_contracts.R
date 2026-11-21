##### SHARED PIPELINE CONTRACTS, HYDRATION GUARD, ATOMIC I/O, COG/PARQUET/SIDECAR & ENGINE LOADER
##### Adheres to .agents/rules/{data-pipelines.md, data-integrity.md, spatial-downscaling.md, reporting-publication.md}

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

#' Atomic write for RDS files (.tmp -> rename)
save_rds_atomic <- function(obj, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  saveRDS(obj, file = tmp)
  ok <- file.rename(tmp, path)
  if (!ok) stop(sprintf("Atomic rename failed: %s -> %s", tmp, path))
  invisible(path)
}

#' Atomic write for text/CSV/JSON/HTML lines
write_lines_atomic <- function(lines, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  writeLines(lines, tmp, useBytes = TRUE)
  ok <- file.rename(tmp, path)
  if (!ok) stop(sprintf("Atomic rename failed: %s -> %s", tmp, path))
  invisible(path)
}

#' Atomic write for Apache Parquet via arrow (.tmp -> rename)
save_parquet_atomic <- function(df, path) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("[Parquet] Package 'arrow' is required to write canonical Parquet outputs.", call. = FALSE)
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  arrow::write_parquet(as.data.frame(df), tmp)
  ok <- file.rename(tmp, path)
  if (!ok) stop(sprintf("Atomic Parquet rename failed: %s -> %s", tmp, path))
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

#' Rasterize a 1 km regular-grid data.table onto an aligned EPSG:3035 SpatRaster stack
rasterize_1km_grid_dt <- function(dt, value_cols, x_col = "x_laea_m", y_col = "y_laea_m",
                                  res = 1000, crs = "EPSG:3035") {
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

  band_list <- lapply(value_cols, function(col) {
    r <- tmpl
    v <- rep(NA_real_, terra::ncell(tmpl))
    v[cell_no] <- as.numeric(d[[col]])
    terra::values(r) <- v
    r
  })
  r_stack <- terra::rast(band_list)
  names(r_stack) <- value_cols
  r_stack
}

#' Write a Cloud-Optimized GeoTIFF (COG) atomically using rulebook defaults (FLT4S, NAflag=-9999)
write_cog_raster <- function(r_stack, out_path, datatype = "FLT4S", nodata = -9999,
                             overview_resampling = "AVERAGE") {
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  cog_tmp <- paste0(out_path, ".tmp.tif")
  terra::writeRaster(
    r_stack, cog_tmp,
    filetype = "COG",
    datatype = datatype,
    NAflag   = nodata,
    gdal     = c(
      "COMPRESS=DEFLATE",
      "PREDICTOR=2",
      "BLOCKSIZE=512",
      "OVERVIEWS=AUTO",
      paste0("OVERVIEW_RESAMPLING=", overview_resampling)
    ),
    overwrite = TRUE
  )
  if (!file.rename(cog_tmp, out_path)) {
    stop(sprintf("[COG] Atomic rename failed: %s -> %s", cog_tmp, out_path))
  }
  invisible(out_path)
}

#' Verify double-precision sum agreement between exported COG extensive bands and source table
verify_raster_vs_table <- function(cog_path, table_dt, extensive_cols,
                                   rel_tol = 1e-4, abs_floor = 1e-6) {
  check_file_hydrated(cog_path, check_magic = TRUE)
  dt <- data.table::as.data.table(table_dt)
  extensive_cols <- intersect(extensive_cols, names(dt))
  if (length(extensive_cols) == 0L) {
    return(list(max_rel_diff = 0, worst_band = NA_character_, per_band_rel_diff = numeric()))
  }
  r_chk <- terra::rast(cog_path)
  on.exit(rm(r_chk), add = TRUE)
  miss_bands <- setdiff(extensive_cols, names(r_chk))
  if (length(miss_bands) > 0L) {
    stop(sprintf("[RasterCheck] Band(s) missing in %s: %s",
                 basename(cog_path), paste(miss_bands, collapse = ", ")))
  }

  rt_errs <- vapply(extensive_cols, function(b) {
    v_ras <- sum(as.numeric(terra::values(r_chk[[b]], mat = FALSE)), na.rm = TRUE)
    v_tbl <- sum(as.numeric(dt[[b]]), na.rm = TRUE)
    denom <- max(abs(v_tbl), abs_floor)
    abs(v_ras - v_tbl) / denom
  }, numeric(1))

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
  sf_ext <- tryCatch(as.list(sf::sf_extSoftVersion()), error = function(e) list())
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
  md5_val <- tryCatch(unname(tools::md5sum(data_path)[1]), error = function(e) NA_character_)
  leg_md5 <- if (!is.null(legend_file) && file.exists(legend_file)) unname(tools::md5sum(legend_file)[1]) else NA_character_
  git_cmd <- function(...) tryCatch(system2("git", c(...), stdout = TRUE, stderr = FALSE)[1], error = function(e) NA_character_)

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
      file_bytes   = file.info(data_path)$size,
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
      git_commit    = git_cmd("rev-parse", "HEAD"),
      git_branch    = git_cmd("rev-parse", "--abbrev-ref", "HEAD"),
      config        = config_list
    ),
    uncertainty = list(
      mode = "declared_point_estimate",
      note = uncertainty_note
    ),
    validation = if (!is.null(validation_summary)) validation_summary else list(status = "see_run_report"),
    software   = ext_soft_versions(),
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
make_cellcode_1km <- make_grid_id_1km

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
    FTN         = "n_fert_kg_ha",
    IRGA        = "irri_water_mm",
    OCPD        = "soc_t_c_ha",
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

#' Deterministic file name resolvers shared by producer and consumer (Principle 13.2)
country_rds_path <- function(result_tag, domain, nuts0_id, year) {
  file.path("output", result_tag, sprintf("%s_%s_%s_%s.rds", domain, nuts0_id, year, result_tag))
}

country_fail_path <- function(result_tag, domain, nuts0_id, year) {
  file.path("output", result_tag, sprintf("FAILED_%s_%s_%s_%s.rds", domain, nuts0_id, year, result_tag))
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

if (file.exists("codes/support/fun_spatial_mapping.R")) {
  source("codes/support/fun_spatial_mapping.R")
}

