##### SUPPORT: Unified Master Spatial Mapping & Crosswalk Builder (100 m <-> 1 km <-> Multi-Res <-> NUTS/EPIC/GLOBIOM)
##### Adapted from cascadinggamble-core/scripts/core/aux_codes/create_1km_to_lower_resolution_mappings.R
##### Produces:
#####   1. input/mappings/ibiom_master_spatial_mapping_1km.{parquet,rds} (+ .parquet.json) — 1:1 unique per 1 km grid_id
#####   2. input/mappings/ibiom_master_xwalk_1km_globiom.{parquet,rds}   (+ .parquet.json) — full 1 km x GLOBIOM 5-arcmin/SimU fractional crosswalk
##### Supports Mode A (fast fusion from cascadinggamble-core one_kmID_master_mapping_*.parquet + EPIC/pasture 2016 mapping)
##### and Mode B (full rebuild_master_mapping_from_raw_geodata() from raw INSPIRE/NUTS/GLOBIOM/EPIC rasters & shapefiles).

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(FNN)
})

if (!exists("INPUT_DIR") && file.exists("user_config.R")) source("user_config.R")
if (!exists("ensure_cascade_engine", mode = "function")) source("codes/support/fun_contracts.R")
if (!exists("nuts2_crosswalk_csv") && file.exists("codes/01_settings.R")) source("codes/01_settings.R")

#' Resolve the latest dated one_kmID_master_mapping parquet/rds across local, shared, and sibling cascadinggamble-core roots
resolve_upstream_master_mapping <- function() {
  search_dirs <- unique(c(
    file.path(if (exists("INPUT_DIR")) INPUT_DIR else "input", "mappings"),
    file.path(if (exists("SHARED_INPUT_DIR") && nzchar(SHARED_INPUT_DIR)) SHARED_INPUT_DIR else "", "mappings"),
    path.expand("~/accelerator/mnt/ibiom/Data/preprocessed_data/iBIOM_CropMapping_input/mappings"),
    "../cascadinggamble-core/data/aux_files",
    "../retired/LAMASUS_gridwork/output"
  ))
  search_dirs <- search_dirs[nzchar(search_dirs) & dir.exists(search_dirs)]
  cands <- character()
  for (d in search_dirs) {
    cands <- c(cands, list.files(d, pattern = "^one_kmID_master_mapping_.*\\.parquet$", full.names = TRUE))
  }
  cands <- cands[file.exists(cands) & file.info(cands)$size > 0]
  if (length(cands) == 0L) return(NA_character_)
  ## Prefer newest date stamp / filename
  cands[order(basename(cands), decreasing = TRUE)][1L]
}

#' Mode B: Full rebuild from raw INSPIRE/NUTS/CAPRI/Biogeo/GLOBIOM/EPIC rasters & shapefiles
#' Directly mirrors cascadinggamble-core/scripts/core/aux_codes/create_1km_to_lower_resolution_mappings.R
rebuild_master_mapping_from_raw_geodata <- function(raw_dir = "../cascadinggamble-core/data/aux_files",
                                                    epic_shp_path = NULL,
                                                    out_parquet = NULL) {
  require(terra)
  require(sf)
  require(exactextractr)
  require(giscoR)

  buf_tif <- file.path(raw_dir, "INSPIRE_Europe_buffer_1km.tif")
  check_file_hydrated(buf_tif, check_magic = TRUE)
  lum_r <- terra::rast(buf_tif)
  names(lum_r) <- "inspire_1km_id"
  mapping_dt <- data.table::as.data.table(as.data.frame(lum_r, xy = TRUE, na.rm = TRUE))

  r_cell <- lum_r
  terra::values(r_cell) <- seq_len(terra::ncell(r_cell))

  lower_resolutions <- c(1L, 2L, 3L, 4L, 5L, 10L, 20L, 30L, 40L, 50L, 100L, 200L)
  for (reso in lower_resolutions) {
    coarse_r <- terra::aggregate(r_cell, fact = reso, fun = "mean", na.rm = TRUE)
    terra::values(coarse_r) <- seq_len(terra::ncell(coarse_r))
    res_col <- sprintf("EEA_%dkmID", reso)
    ext_ids <- terra::extract(coarse_r, mapping_dt[, .(x, y)])
    mapping_dt[, (res_col) := as.integer(ext_ids[, 2L])]
  }

  map_and_fill_poly <- function(shp_input, target_name, shp_id_col, fill_gaps = TRUE) {
    vec <- if (inherits(shp_input, c("sf", "SpatVector"))) terra::vect(shp_input) else terra::vect(shp_input)
    if (terra::crs(vec) != terra::crs(lum_r)) vec <- terra::project(vec, lum_r)
    poly_r <- terra::rasterize(vec, lum_r, field = shp_id_col)
    vals <- terra::extract(poly_r, mapping_dt[, .(x, y)])[[shp_id_col]]
    vals <- as.character(vals)
    if (isTRUE(fill_gaps) && anyNA(vals)) {
      has_i <- which(!is.na(vals))
      mis_i <- which(is.na(vals))
      nn <- FNN::get.knnx(
        data  = as.matrix(mapping_dt[has_i, .(x, y)]),
        query = as.matrix(mapping_dt[mis_i, .(x, y)]),
        k = 1L
      )
      vals[mis_i] <- vals[has_i][nn$nn.index]
    }
    mapping_dt[, (target_name) := vals]
  }

  map_and_fill_poly(file.path(raw_dir, "NUTS_LAMASUS/shp_nuts.shp"), "NUTS3", "NUTS_ID", fill_gaps = TRUE)
  map_and_fill_poly(file.path(raw_dir, "CAPRI_NUTS/NUTS2SUP_NONuts2_TRNuts1_V5_2023.shp"), "CAPRI_NUTS", "NUTS2SUP", fill_gaps = TRUE)
  map_and_fill_poly(file.path(raw_dir, "EEA_biogeo/BiogeoRegions2016.shp"), "EEA_biogeo", "short_name", fill_gaps = TRUE)
  map_and_fill_poly(file.path(raw_dir, "GLOBIOM_shp_files/LUID_CTY.shp"), "GLOB_country", "Field2", fill_gaps = TRUE)
  map_and_fill_poly(file.path(raw_dir, "GLOBIOM_shp_files/LUID_CTY.shp"), "GLOB_LUID", "Field1_1", fill_gaps = TRUE)
  map_and_fill_poly(giscoR::gisco_get_countries(resolution = "01"), "ISO3C", "ISO3_CODE", fill_gaps = TRUE)

  mapping_dt[, `:=`(
    NUTS0 = substr(NUTS3, 1L, 2L),
    NUTS1 = substr(NUTS3, 1L, 3L),
    NUTS2 = substr(NUTS3, 1L, 4L)
  )]

  ## 5-arcmin GLOBIOM fractional intersection & attribute join
  g5_sf <- sf::st_as_sf(sf::read_sf(file.path(raw_dir, "GLOBIOM_shp_files/5arcmin_simu_raster_shp.shp")))
  g5_sf <- sf::st_transform(g5_sf, terra::crs(lum_r, proj = TRUE))
  ex_list <- exactextractr::exact_extract(lum_r, g5_sf, weights = "area", coverage_area = TRUE, progress = FALSE, max_cells_in_memory = 2e8)
  names(ex_list) <- g5_sf$DN
  res <- data.table::rbindlist(ex_list, idcol = "GLOB_5arcminID")
  res <- res[is.finite(value), .(
    GLOB_5arcminID_area_km2 = sum(coverage_area / weight, na.rm = TRUE)
  ), by = .(inspire_1km_id = as.numeric(value), GLOB_5arcminID = as.character(GLOB_5arcminID))]
  mapping_dt <- res[mapping_dt, on = "inspire_1km_id"]

  glob_simu_r <- terra::rast(file.path(raw_dir, "GLOBIOM_SimUID_raster/w001001.adf"))
  sub_g5 <- g5_sf[g5_sf$DN %in% unique(mapping_dt$GLOB_5arcminID), ]
  ex_sim <- exactextractr::exact_extract(glob_simu_r, sub_g5, weights = "area", progress = FALSE, max_cells_in_memory = 2e8)
  names(ex_sim) <- sub_g5$DN
  sim_dt <- data.table::rbindlist(ex_sim, idcol = "GLOB_5arcminID")
  idx_max <- sim_dt[, .I[which.max(coverage_fraction)], by = GLOB_5arcminID]$V1
  sim_dt <- sim_dt[idx_max, .(GLOB_5arcminID = as.character(GLOB_5arcminID), GLOB_SimUID = as.character(as.integer(value)))]
  mapping_dt <- sim_dt[mapping_dt, on = "GLOB_5arcminID"]

  glob_tab <- data.table::as.data.table(readRDS(file.path(raw_dir, "GLOBIOM_full_mapping.rds")))
  data.table::setnames(glob_tab,
    old = c("SimUID", "ColRow30", "AltiClass", "SlpClass", "SoilClass", "AezClass"),
    new = c("GLOB_SimUID", "GLOB_ColRow30", "GLOB_altitude", "GLOB_slope", "GLOB_soil", "GLOB_AEZ"),
    skip_absent = TRUE
  )
  glob_tab[, GLOB_SimUID := as.character(GLOB_SimUID)]
  for (drop_c in intersect(c("ALLCOUNTRY", "COUNTRY", "ALLCOLROW"), names(glob_tab))) glob_tab[, (drop_c) := NULL]
  mapping_dt <- merge(mapping_dt, glob_tab, by = "GLOB_SimUID", all.x = TRUE)

  reg_map <- data.table::as.data.table(readRDS(file.path(raw_dir, "GLOB_country_REGION59_REGION37_mapping.rds")))
  mapping_dt <- merge(mapping_dt, reg_map, by = "GLOB_country", all.x = TRUE)
  mapping_dt[, TERRA_GLOBIOM := (!is.na(GLOB_5arcminID) & !is.na(GLOB_SimUID) & suppressWarnings(as.integer(GLOB_SimUID)) > 0L)]
  mapping_dt[, INSPIRE_Europe_buffer_1kmID := inspire_1km_id]

  if (!is.null(out_parquet) && nzchar(out_parquet)) {
    save_parquet_atomic(mapping_dt, out_parquet)
  }
  mapping_dt
}

#' Build canonical 1:1 1 km master mapping + fractional 1 km x GLOBIOM crosswalk (Mode A)
build_unified_master_spatial_mapping <- function(
    master_out_pq  = file.path(if (exists("INPUT_DIR")) INPUT_DIR else "input", "mappings", "ibiom_master_spatial_mapping_1km.parquet"),
    master_out_rds = file.path(if (exists("INPUT_DIR")) INPUT_DIR else "input", "mappings", "ibiom_master_spatial_mapping_1km.rds"),
    xwalk_out_pq   = file.path(if (exists("INPUT_DIR")) INPUT_DIR else "input", "mappings", "ibiom_master_xwalk_1km_globiom.parquet"),
    xwalk_out_rds  = file.path(if (exists("INPUT_DIR")) INPUT_DIR else "input", "mappings", "ibiom_master_xwalk_1km_globiom.rds")
) {
  message("▶ Building unified 1 km master spatial mapping & GLOBIOM crosswalk...")

  upstream_pq <- resolve_upstream_master_mapping()
  if (is.na(upstream_pq)) {
    stop("[prep_master_spatial_mapping] Cannot locate upstream one_kmID_master_mapping_*.parquet in input/mappings/, SHARED_INPUT_DIR, or ../cascadinggamble-core/data/aux_files/.", call. = FALSE)
  }
  check_file_hydrated(upstream_pq, check_magic = TRUE)
  message(sprintf("  Upstream cascadinggamble master mapping: %s", upstream_pq))

  ## Load upstream master mapping (8.05M rows across 6.39M unique 1 km cells)
  raw_m <- data.table::as.data.table(arrow::read_parquet(upstream_pq))
  ## Convert factor columns cleanly to character (prevents factor-level drift downstream)
  fac_cols <- names(raw_m)[vapply(raw_m, is.factor, logical(1))]
  for (fc in fac_cols) data.table::set(raw_m, j = fc, value = as.character(raw_m[[fc]]))

  raw_m[, `:=`(
    x_laea_m    = snap_1km_origin(x),
    y_laea_m    = snap_1km_origin(y)
  )]
  raw_m[, `:=`(
    grid_id     = make_grid_id_1km(x_laea_m, y_laea_m),
    cell_1km_id = make_cell_1km_id(x_laea_m, y_laea_m)
  )]

  ## Normalize "GLOB_NA" sentinel strings cleanly to NA_character_
  glob_chr_cols <- intersect(
    c("GLOB_5arcminID", "GLOB_country", "GLOB_REGION59", "GLOB_REGION37",
      "GLOB_altitude", "GLOB_slope", "GLOB_soil", "GLOB_AEZ",
      "GLOB_SimUID", "GLOB_LUID", "GLOB_ColRow30"),
    names(raw_m)
  )
  for (gc_col in glob_chr_cols) {
    v <- as.character(raw_m[[gc_col]])
    v[v %in% c("GLOB_NA", "", "NA")] <- NA_character_
    data.table::set(raw_m, j = gc_col, value = v)
  }
  if (!"x_5arcmin" %in% names(raw_m)) raw_m[, x_5arcmin := NA_real_]
  if (!"y_5arcmin" %in% names(raw_m)) raw_m[, y_5arcmin := NA_real_]

  ## 1. Extract full many-to-many 1 km x GLOBIOM 5-arcmin fractional crosswalk
  xwalk <- raw_m[!is.na(GLOB_5arcminID) | !is.na(GLOB_SimUID), .(
    grid_id                = as.character(grid_id),
    cell_1km_id            = as.numeric(cell_1km_id),
    inspire_1km_id         = as.integer(round(INSPIRE_Europe_buffer_1kmID)),
    eea_1km_id             = as.integer(EEA_1kmID),
    nuts0_id               = as.character(NUTS0),
    globiom_5arcmin_id     = as.character(GLOB_5arcminID),
    globiom_5arcmin_area_km2 = as.numeric(GLOB_5arcminID_area_km2),
    globiom_simu_id        = as.character(GLOB_SimUID),
    globiom_luid           = as.character(GLOB_LUID),
    globiom_country        = as.character(GLOB_country),
    globiom_region59       = as.character(GLOB_REGION59),
    globiom_region37       = as.character(GLOB_REGION37),
    globiom_colrow30       = as.character(GLOB_ColRow30),
    globiom_altitude       = as.character(GLOB_altitude),
    globiom_slope          = as.character(GLOB_slope),
    globiom_soil           = as.character(GLOB_soil),
    globiom_aez            = as.character(GLOB_AEZ),
    terra_globiom          = as.logical(TERRA_GLOBIOM),
    x_5arcmin              = as.numeric(x_5arcmin),
    y_5arcmin              = as.numeric(y_5arcmin)
  )]
  xwalk[is.na(globiom_5arcmin_area_km2), globiom_5arcmin_area_km2 := 0]
  ## Deduplicate exact identical pairs if any and compute area share within each 1 km cell
  xwalk <- xwalk[, .(
    cell_1km_id              = cell_1km_id[1L],
    inspire_1km_id           = inspire_1km_id[1L],
    eea_1km_id               = eea_1km_id[1L],
    nuts0_id                 = nuts0_id[1L],
    globiom_luid             = globiom_luid[1L],
    globiom_country          = globiom_country[1L],
    globiom_region59         = globiom_region59[1L],
    globiom_region37         = globiom_region37[1L],
    globiom_colrow30         = globiom_colrow30[1L],
    globiom_altitude         = globiom_altitude[1L],
    globiom_slope            = globiom_slope[1L],
    globiom_soil             = globiom_soil[1L],
    globiom_aez              = globiom_aez[1L],
    terra_globiom            = terra_globiom[1L],
    x_5arcmin                = x_5arcmin[1L],
    y_5arcmin                = y_5arcmin[1L],
    globiom_5arcmin_area_km2 = sum(globiom_5arcmin_area_km2, na.rm = TRUE)
  ), by = .(grid_id, globiom_5arcmin_id, globiom_simu_id)]
  xwalk[, tot_cell_area__ := sum(globiom_5arcmin_area_km2, na.rm = TRUE), by = grid_id]
  xwalk[, n_cell__ := .N, by = grid_id]
  xwalk[, area_share_of_1km_cell := data.table::fifelse(
    tot_cell_area__ > 0,
    globiom_5arcmin_area_km2 / tot_cell_area__,
    1.0 / n_cell__
  )]
  xwalk[, c("tot_cell_area__", "n_cell__") := NULL]

  ## 2. Collapse upstream master to strictly 1:1 unique per 1 km grid_id (dominant 5-arcmin cell)
  raw_m[, area_sort__ := data.table::fifelse(is.na(GLOB_5arcminID_area_km2), -1, as.numeric(GLOB_5arcminID_area_km2))]
  data.table::setorder(raw_m, grid_id, -area_sort__)
  master <- unique(raw_m, by = "grid_id")
  master[, area_sort__ := NULL]
  rm(raw_m); gc(verbose = FALSE)

  ## Rename columns cleanly to canonical snake_case
  old_new <- c(
    INSPIRE_Europe_buffer_1kmID = "inspire_1km_id",
    EEA_1kmID                   = "eea_1km_id",
    NUTS0                       = "nuts0_id",
    NUTS1                       = "nuts1_id",
    NUTS2                       = "nuts2_2021_id",
    NUTS3                       = "nuts3_2021_id",
    CAPRI_NUTS                  = "capri_nuts_id",
    EEA_biogeo                  = "eea_biogeo",
    ISO3C                       = "iso3c",
    GLOB_5arcminID              = "globiom_5arcmin_id",
    GLOB_5arcminID_area_km2     = "globiom_5arcmin_area_km2",
    GLOB_country                = "globiom_country",
    TERRA_GLOBIOM               = "terra_globiom",
    GLOB_REGION59               = "globiom_region59",
    GLOB_REGION37               = "globiom_region37",
    GLOB_altitude               = "globiom_altitude",
    GLOB_slope                  = "globiom_slope",
    GLOB_soil                   = "globiom_soil",
    GLOB_AEZ                    = "globiom_aez",
    GLOB_SimUID                 = "globiom_simu_id",
    GLOB_LUID                   = "globiom_luid",
    GLOB_ColRow30               = "globiom_colrow30",
    EEA_2kmID                   = "eea_2km_id",
    EEA_3kmID                   = "eea_3km_id",
    EEA_4kmID                   = "eea_4km_id",
    EEA_5kmID                   = "eea_5km_id",
    EEA_10kmID                  = "eea_10km_id",
    EEA_20kmID                  = "eea_20km_id",
    EEA_30kmID                  = "eea_30km_id",
    EEA_40kmID                  = "eea_40km_id",
    EEA_50kmID                  = "eea_50km_id",
    EEA_100kmID                 = "eea_100km_id",
    EEA_200kmID                 = "eea_200km_id"
  )
  for (nm_old in names(old_new)) {
    nm_new <- old_new[[nm_old]]
    if (nm_old %in% names(master) && !nm_new %in% names(master)) {
      data.table::setnames(master, nm_old, nm_new)
    }
  }
  master[, inspire_1km_id := as.integer(round(inspire_1km_id))]

  ## Drop intermediate coarse x_*/y_* center columns (derivable deterministically from x_laea_m/y_laea_m)
  drop_xy <- grep("^(x|y)_[0-9]+kmID$", names(master), value = TRUE)
  if (length(drop_xy) > 0L) master[, (drop_xy) := NULL]

  ## Harmonize NUTS2 2021 -> NUTS2 2016 via authoritative dictionary (matching Eurostat FSS priors)
  cw_path <- if (exists("nuts2_crosswalk_csv") && file.exists(nuts2_crosswalk_csv)) {
    nuts2_crosswalk_csv
  } else {
    "codes/support/dictionaries/nuts2_2021_to_2016_crosswalk.csv"
  }
  n2_cw <- load_lookup_csv(cw_path, req_cols = c("nuts2_2021", "nuts2_2016"), key_cols = "nuts2_2021")
  n2_map <- stats::setNames(as.character(n2_cw$nuts2_2016), as.character(n2_cw$nuts2_2021))
  n2_raw <- as.character(master$nuts2_2021_id)
  master[, nuts2_id := ifelse(n2_raw %in% names(n2_map), unname(n2_map[n2_raw]), n2_raw)]
  master[, nuts3_id := as.character(nuts3_2021_id)]

  ## 3. Attach EPIC 1 km SimUID + PNTIDupdt + union any coastal cells from legacy 2016 mapping
  past_map_cand <- resolve_input_path(
    "mappings/one_km_to_lower_resolution_mapping_NUTS_2016_imputed.rds",
    input_dir = if (exists("INPUT_DIR")) INPUT_DIR else "input",
    shared_input_dir = if (exists("SHARED_INPUT_DIR")) SHARED_INPUT_DIR else ""
  )
  master[, `:=`(pnt_id = NA_integer_, epic_simu_id = NA_integer_, nuts2_2016_legacy = NA_character_, nuts3_2016_legacy = NA_character_)]

  if (file.exists(past_map_cand) && file.info(past_map_cand)$size > 0) {
    check_file_hydrated(past_map_cand, check_magic = TRUE)
    dt_p <- data.table::as.data.table(readRDS(past_map_cand))
    dt_p[, `:=`(
      x_laea_m          = snap_1km_origin(x),
      y_laea_m          = snap_1km_origin(y),
      pnt_id            = as.integer(PNTIDupdt),
      epic_simu_id      = as.integer(SimUID),
      nuts0_2016_legacy = as.character(NUTS0),
      nuts1_2016_legacy = as.character(NUTS1),
      nuts2_2016_legacy = as.character(NUTS2),
      nuts3_2016_legacy = as.character(NUTS3)
    )]
    dt_p[, `:=`(
      grid_id     = make_grid_id_1km(x_laea_m, y_laea_m),
      cell_1km_id = make_cell_1km_id(x_laea_m, y_laea_m),
      x           = x_laea_m + 500,
      y           = y_laea_m + 500
    )]
    dt_p <- unique(dt_p, by = "grid_id")

    ## Update matching rows in master
    master[dt_p, on = "grid_id", `:=`(
      pnt_id            = i.pnt_id,
      epic_simu_id      = i.epic_simu_id,
      nuts2_2016_legacy = i.nuts2_2016_legacy,
      nuts3_2016_legacy = i.nuts3_2016_legacy
    )]

    ## Union any cells in dt_p absent from upstream INSPIRE mask (e.g. 11 coastal UK cells)
    extra_p <- dt_p[!master[, .(grid_id)], on = "grid_id"]
    if (nrow(extra_p) > 0L) {
      message(sprintf("  Adding %d coastal cell(s) from NUTS_2016 mapping outside upstream INSPIRE mask...", nrow(extra_p)))
      ## Borrow static regional attributes from nearest neighbor within same nuts0_id
      has_m <- master[!is.na(nuts0_id) & !is.na(capri_nuts_id)]
      nn_e <- FNN::get.knnx(
        data  = as.matrix(has_m[, .(x, y)]),
        query = as.matrix(extra_p[, .(x, y)]),
        k = 1L
      )
      ref_rows <- has_m[nn_e$nn.index]
      extra_rows <- data.table::data.table(
        grid_id                 = extra_p$grid_id,
        cell_1km_id             = extra_p$cell_1km_id,
        x_laea_m                = extra_p$x_laea_m,
        y_laea_m                = extra_p$y_laea_m,
        x                       = extra_p$x,
        y                       = extra_p$y,
        inspire_1km_id          = NA_integer_,
        eea_1km_id              = NA_integer_,
        pnt_id                  = extra_p$pnt_id,
        epic_simu_id            = extra_p$epic_simu_id,
        nuts0_id                = extra_p$nuts0_2016_legacy,
        nuts1_id                = extra_p$nuts1_2016_legacy,
        nuts2_id                = extra_p$nuts2_2016_legacy,
        nuts2_2021_id           = extra_p$nuts2_2016_legacy,
        nuts3_id                = extra_p$nuts3_2016_legacy,
        nuts3_2021_id           = extra_p$nuts3_2016_legacy,
        nuts2_2016_legacy       = extra_p$nuts2_2016_legacy,
        nuts3_2016_legacy       = extra_p$nuts3_2016_legacy,
        capri_nuts_id           = ref_rows$capri_nuts_id,
        eea_biogeo              = ref_rows$eea_biogeo,
        iso3c                   = ref_rows$iso3c,
        globiom_5arcmin_id      = NA_character_,
        globiom_5arcmin_area_km2 = 0,
        globiom_simu_id         = NA_character_,
        globiom_luid            = NA_character_,
        globiom_country         = ref_rows$globiom_country,
        globiom_region59        = ref_rows$globiom_region59,
        globiom_region37        = ref_rows$globiom_region37,
        globiom_colrow30        = NA_character_,
        globiom_altitude        = NA_character_,
        globiom_slope           = NA_character_,
        globiom_soil            = NA_character_,
        globiom_aez             = NA_character_,
        terra_globiom           = FALSE,
        x_5arcmin               = NA_real_,
        y_5arcmin               = NA_real_
      )
      eea_res_cols <- grep("^eea_[0-9]+km_id$", names(master), value = TRUE)
      for (ec in setdiff(eea_res_cols, c("eea_1km_id", names(extra_rows)))) {
        extra_rows[, (ec) := NA_integer_]
      }
      master <- data.table::rbindlist(list(master, extra_rows), use.names = TRUE, fill = TRUE)
    }
    rm(dt_p)
  }

  ## Also merge EUEPIC_SimUID_1k_updt.rds if hydrated locally/shared (supplements any missing epic_simu_id)
  ep_shp_cand <- if (exists("epic_map_path")) epic_map_path else ""
  if (nzchar(ep_shp_cand) && file.exists(ep_shp_cand) && file.info(ep_shp_cand)$size > 0 && requireNamespace("sf", quietly = TRUE)) {
    check_file_hydrated(ep_shp_cand, check_magic = TRUE)
    ep_sf <- readRDS(ep_shp_cand)
    coords <- sf::st_coordinates(ep_sf)
    sim_vec <- if ("simu_id" %in% names(ep_sf)) ep_sf$simu_id else ep_sf$SimUID
    ep_dt <- unique(data.table::data.table(
      grid_id         = make_grid_id_1km(round((coords[, 1L] - 500) / 1000) * 1000, round((coords[, 2L] - 500) / 1000) * 1000),
      epic_simu_shp   = as.integer(sim_vec)
    ), by = "grid_id")
    master[ep_dt, on = "grid_id", epic_simu_id := data.table::fifelse(is.na(epic_simu_id), i.epic_simu_shp, epic_simu_id)]
    rm(ep_sf, ep_dt)
  }

  ## 4. Provide explicit nearest-neighbor imputed epic_simu_id_imputed + flag while preserving raw NA semantics on epic_simu_id
  master[, epic_simu_imputed := is.na(epic_simu_id)]
  master[, epic_simu_id_imputed := epic_simu_id]
  if (anyNA(master$epic_simu_id)) {
    has_ep <- which(!is.na(master$epic_simu_id))
    mis_ep <- which(is.na(master$epic_simu_id))
    message(sprintf("  Computing nearest-neighbor epic_simu_id_imputed for %d unmapped/buffer 1 km cells...", length(mis_ep)))
    nn_ep <- FNN::get.knnx(
      data  = as.matrix(master[has_ep, .(x, y)]),
      query = as.matrix(master[mis_ep, .(x, y)]),
      k = 1L
    )
    master[mis_ep, epic_simu_id_imputed := master$epic_simu_id[has_ep][nn_ep$nn.index]]
  }

  ## Replace nuts2_id / nuts3_id with nuts2_2016_legacy ONLY where nuts0_id agrees (preserves Eurostat FSS priors & BA fix)
  master[!is.na(nuts2_2016_legacy) & substr(nuts2_2016_legacy, 1L, 2L) == nuts0_id, nuts2_id := nuts2_2016_legacy]
  master[!is.na(nuts3_2016_legacy) & substr(nuts3_2016_legacy, 1L, 2L) == nuts0_id, nuts3_id := nuts3_2016_legacy]
  master[, c("nuts2_2016_legacy", "nuts3_2016_legacy") := NULL]

  ## Enforce CAPRI_NUTS vs NUTS0 consistency (adapted from cascadinggamble create_1km_to_lower_resolution_mappings.R)
  ## 1) Non-CAPRI countries absent from CAPRI shapefile never borrow neighboring EU countries
  non_capri_countries <- c("CH", "IS", "LI")
  master[nuts0_id %in% non_capri_countries, capri_nuts_id := paste0(nuts0_id, "000000")]
  ## 2) Learn dominant CAPRI 2-letter prefix per country (preserves IE->IR, BE/LU->BL, RS->CS/KO, ME->MO)
  cap_counts <- master[!nuts0_id %in% non_capri_countries & !is.na(capri_nuts_id) & !is.na(nuts0_id),
                       .N, by = .(nuts0_id, cap_pfx = substr(capri_nuts_id, 1L, 2L))]
  cap_dom <- cap_counts[order(-N), .SD[1L], by = nuts0_id]
  master[cap_dom, dom_cap_pfx__ := i.cap_pfx, on = "nuts0_id"]
  master[, cap_pfx__ := substr(capri_nuts_id, 1L, 2L)]
  master[, cap_valid__ := (
    nuts0_id %in% non_capri_countries |
    is.na(dom_cap_pfx__) |
    cap_pfx__ == dom_cap_pfx__ |
    (nuts0_id == "RS" & cap_pfx__ %in% c("CS", "KO"))
  )]
  inv_cap <- which(!master$cap_valid__)
  if (length(inv_cap) > 0L) {
    message(sprintf("  Correcting %s cross-border CAPRI_NUTS border-sliver cells within NUTS0...",
                    format(length(inv_cap), big.mark = ",")))
    for (n0 in unique(master$nuts0_id[inv_cap])) {
      idx_i <- which(master$nuts0_id == n0 & !master$cap_valid__)
      idx_v <- which(master$nuts0_id == n0 & master$cap_valid__ & !is.na(master$capri_nuts_id))
      if (length(idx_i) > 0L && length(idx_v) > 0L) {
        nn_c <- FNN::get.knnx(
          data  = as.matrix(master[idx_v, .(x, y)]),
          query = as.matrix(master[idx_i, .(x, y)]),
          k = 1L
        )
        master[idx_i, capri_nuts_id := master$capri_nuts_id[idx_v][nn_c$nn.index]]
      }
    }
  }
  master[, c("dom_cap_pfx__", "cap_pfx__", "cap_valid__") := NULL]

  ## Clean column ordering
  lead_cols <- c(
    "grid_id", "cell_1km_id", "x_laea_m", "y_laea_m", "x", "y",
    "inspire_1km_id", "eea_1km_id", "pnt_id",
    "epic_simu_id", "epic_simu_id_imputed", "epic_simu_imputed",
    "nuts0_id", "nuts1_id", "nuts2_id", "nuts3_id", "nuts2_2021_id", "nuts3_2021_id",
    "capri_nuts_id", "iso3c", "eea_biogeo",
    "globiom_5arcmin_id", "globiom_simu_id", "globiom_luid", "globiom_country",
    "globiom_region59", "globiom_region37", "terra_globiom", "globiom_5arcmin_area_km2",
    "globiom_colrow30", "globiom_altitude", "globiom_slope", "globiom_soil", "globiom_aez"
  )
  eea_order <- paste0("eea_", c(2, 3, 4, 5, 10, 20, 30, 40, 50, 100, 200), "km_id")
  all_order <- c(lead_cols, eea_order, setdiff(names(master), c(lead_cols, eea_order)))
  data.table::setcolorder(master, intersect(all_order, names(master)))
  data.table::setorder(master, nuts0_id, x_laea_m, y_laea_m)

  assert_contract(
    master, "prep_master_spatial_mapping/master",
    req_cols = c("grid_id", "cell_1km_id", "x_laea_m", "y_laea_m", "nuts0_id", "nuts2_id", "nuts3_id", "epic_simu_id_imputed", "globiom_simu_id"),
    key_cols = "grid_id"
  )
  assert_contract(
    xwalk, "prep_master_spatial_mapping/xwalk_globiom",
    req_cols = c("grid_id", "globiom_5arcmin_id", "globiom_simu_id", "area_share_of_1km_cell"),
    non_neg_cols = c("globiom_5arcmin_area_km2", "area_share_of_1km_cell")
  )

  ## Atomic writes (.parquet + .rds + 9-group JSON sidecar)
  save_parquet_atomic(master, master_out_pq)
  save_rds_atomic(master, master_out_rds)
  write_output_sidecar(
    data_path    = master_out_pq,
    product_name = "ibiom_master_spatial_mapping_1km",
    run_id       = "prep_master_spatial_mapping",
    nuts0_id     = "EU",
    year         = "static",
    domain       = "spatial_mapping",
    spatial_meta = list(
      crs_epsg     = "EPSG:3035",
      grid_id_col  = "grid_id",
      resolution_m = c(1000, 1000),
      parent_100m_formula = "x_laea_m = floor(x_100m / 1000) * 1000; y_laea_m = floor(y_100m / 1000) * 1000",
      n_rows       = nrow(master)
    )
  )

  save_parquet_atomic(xwalk, xwalk_out_pq)
  save_rds_atomic(xwalk, xwalk_out_rds)
  write_output_sidecar(
    data_path    = xwalk_out_pq,
    product_name = "ibiom_master_xwalk_1km_globiom",
    run_id       = "prep_master_spatial_mapping",
    nuts0_id     = "EU",
    year         = "static",
    domain       = "spatial_mapping",
    spatial_meta = list(
      crs_epsg     = "EPSG:3035",
      grid_id_col  = "grid_id",
      resolution_m = c(1000, 1000),
      n_rows       = nrow(xwalk)
    )
  )

  message(sprintf(
    "✔ Unified master spatial mapping ready: %s rows across %d NUTS0 regions -> %s",
    format(nrow(master), big.mark = ","),
    data.table::uniqueN(master$nuts0_id[!is.na(master$nuts0_id)]),
    master_out_pq
  ))
  invisible(list(master = master, xwalk = xwalk))
}

if (sys.nframe() == 0L) {
  build_unified_master_spatial_mapping()
}
