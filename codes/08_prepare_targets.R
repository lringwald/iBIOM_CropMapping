##### CODE 08: prepare national area, production and irrigation targets (FAO / GLOBIOM, AQUASTAT)

fao_to_globiom <- crop_mapping %>%
  dplyr::distinct(FAO, GLOBIOM) %>%
  dplyr::filter(!is.na(FAO) & nzchar(FAO) & !is.na(GLOBIOM) & nzchar(GLOBIOM)) %>%
  { stats::setNames(.$GLOBIOM, .$FAO) }

if (isTRUE(GLOBIOM_targets)) {
  check_file_hydrated(globiom_target_path, check_magic = TRUE)
  glob_dt <- standardize_crop_columns(standardize_spatial_keys(readRDS(globiom_target_path)))
  if ("BaseArea" %in% names(glob_dt) && !"base_area_ha" %in% names(glob_dt)) {
    data.table::setnames(glob_dt, "BaseArea", "base_area_ha")
  }
  if ("production" %in% names(glob_dt) && !"production_t" %in% names(glob_dt)) {
    data.table::setnames(glob_dt, "production", "production_t")
  }
  if ("SPECIES" %in% names(glob_dt) && !"crop_code" %in% names(glob_dt)) {
    data.table::setnames(glob_dt, "SPECIES", "crop_code")
  }

  glob_sub <- glob_dt[substr(nuts_id, 1L, nchar(curr_nuts0)) == curr_nuts0, .(
    base_area_ha = sum(as.numeric(base_area_ha), na.rm = TRUE),
    production_t = sum(as.numeric(production_t), na.rm = TRUE)
  ), by = crop_code]

  targets_area <- dplyr::tibble(crop_code = as.character(glob_sub$crop_code), target_area_km2 = glob_sub$base_area_ha / 100)
  targets_prod <- dplyr::tibble(crop_code = as.character(glob_sub$crop_code), target_prod_kt = glob_sub$production_t / 1000)
} else {
  win_map <- c("2000" = "1998_2002", "2010" = "2008_2012", "2018" = "2016_2020")
  win_yrs <- list("2000" = as.character(1998:2002), "2010" = as.character(2008:2012), "2018" = as.character(2016:2020))
  yr_chr  <- as.character(curr_year)
  win_tag <- if (yr_chr %in% names(win_map)) unname(win_map[[yr_chr]]) else sprintf("%d_%d", as.integer(yr_chr) - 2L, as.integer(yr_chr) + 2L)
  yr_seq  <- if (yr_chr %in% names(win_yrs)) win_yrs[[yr_chr]] else as.character(seq(as.integer(yr_chr) - 2L, as.integer(yr_chr) + 2L))

  if (!exists(".FAOSTAT_CROP_CACHE", envir = .GlobalEnv)) {
    assign(".FAOSTAT_CROP_CACHE", new.env(parent = emptyenv()), envir = .GlobalEnv)
  }
  f_cache <- get(".FAOSTAT_CROP_CACHE", envir = .GlobalEnv)

  if (exists(win_tag, envir = f_cache, inherits = FALSE)) {
    fao_targets <- get(win_tag, envir = f_cache, inherits = FALSE)
  } else {
    cand_rds <- resolve_input_path(
      sprintf("targets/faostat_avg_%s.rds", win_tag),
      input_dir = INPUT_DIR,
      shared_input_dir = SHARED_INPUT_DIR
    )
    if (file.exists(cand_rds) && isTRUE(file.info(cand_rds)$size > 0)) {
      check_file_hydrated(cand_rds, check_magic = TRUE)
      fao_targets <- readRDS(cand_rds)
      assign(win_tag, fao_targets, envir = f_cache)
    } else {
      qcl_all_zip <- resolve_input_path("targets/pasture/faostat_raw/Production_Crops_Livestock_E_All_Data.zip",
                                        input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
      qcl_eur_zip <- if (exists("faostat_raw_dir", inherits = TRUE)) {
        file.path(faostat_raw_dir, "Production_Crops_Livestock_E_Europe.zip")
      } else {
        resolve_input_path("targets/pasture/faostat_raw/Production_Crops_Livestock_E_Europe.zip",
                           input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
      }
      qcl_zip <- if (file.exists(qcl_all_zip)) qcl_all_zip else qcl_eur_zip
      if (!file.exists(qcl_zip)) {
        stop(sprintf("[08_prepare_targets] Missing year-matched FAOSTAT crop targets '%s' and raw QCL ZIP '%s'.",
                     cand_rds, qcl_zip))
      }
      check_file_hydrated(qcl_zip, check_magic = TRUE)
      td <- tempfile("qcl_crop_")
      dir.create(td, recursive = TRUE, showWarnings = FALSE)
      fl <- utils::unzip(qcl_zip, list = TRUE)$Name
      csv_nm <- fl[grepl("^Production_Crops_Livestock_E_.*[.]csv$", fl) & !grepl("(NOFLAG|AreaCodes|Elements|Flags|ItemCodes)[.]csv$", fl)][1L]
      if (is.na(csv_nm)) {
        unlink(td, recursive = TRUE, force = TRUE)
        stop("[08_prepare_targets] Production_Crops_Livestock data CSV not found in ", qcl_zip)
      }
      utils::unzip(qcl_zip, files = csv_nm, exdir = td, overwrite = TRUE)
      hdr <- names(data.table::fread(file = file.path(td, csv_nm), nrows = 0L))
      ycols <- intersect(paste0("Y", yr_seq), hdr)
      if (length(ycols) == 0L) {
        unlink(td, recursive = TRUE, force = TRUE)
        stop(sprintf("[08_prepare_targets] Requested years (%s) absent in %s", paste(yr_seq, collapse = ","), qcl_zip))
      }
      qcl <- data.table::fread(file = file.path(td, csv_nm), select = c("Area", "Item", "Element", "Unit", ycols))
      unlink(td, recursive = TRUE, force = TRUE)
      qcl <- qcl[Element %in% c("Area harvested", "Production") & Item %in% names(fao_to_globiom)]
      m_mat <- as.matrix(qcl[, lapply(.SD, as.numeric), .SDcols = ycols])
      n_obs <- rowSums(!is.na(m_mat))
      qcl[, Mean_Value := ifelse(n_obs > 0L, rowMeans(m_mat, na.rm = TRUE), NA_real_)]
      fao_targets <- dplyr::as_tibble(qcl[!is.na(Mean_Value), .(Area, Item, Element, Unit, Mean_Value)])
      assign(win_tag, fao_targets, envir = f_cache)
      message(sprintf("  [08_prepare_targets] Built %d year-matched (%s) FAOSTAT crop target rows from %s.",
                      nrow(fao_targets), win_tag, basename(qcl_zip)))
    }
  }
  fao_targets$Area <- normalize_faostat_area_names(fao_targets$Area)
  fao_ctry <- fao_targets %>% dplyr::filter(Area == faostat_country)

  if (nrow(fao_ctry) == 0L) {
    stop(sprintf("[08_prepare_targets] No FAOSTAT crop target rows found for '%s' (%s, window %s). Re-run codes/support/prep_cropland_faostat_targets.R.",
                 faostat_country, curr_nuts0, win_tag))
  }

  targets_area <- fao_ctry %>%
    dplyr::filter(Element == "Area harvested") %>%
    dplyr::mutate(
      crop_code       = as.character(fao_to_globiom[Item]),
      target_area_km2 = as.numeric(Mean_Value) / 100
    ) %>%
    dplyr::filter(!is.na(crop_code), !is.na(target_area_km2)) %>%
    dplyr::group_by(crop_code) %>%
    dplyr::summarise(target_area_km2 = sum(target_area_km2, na.rm = TRUE), .groups = "drop")

  targets_prod <- fao_ctry %>%
    dplyr::filter(Element == "Production") %>%
    dplyr::mutate(
      crop_code      = as.character(fao_to_globiom[Item]),
      target_prod_kt = as.numeric(Mean_Value) / 1000
    ) %>%
    dplyr::filter(!is.na(crop_code), !is.na(target_prod_kt)) %>%
    dplyr::group_by(crop_code) %>%
    dplyr::summarise(target_prod_kt = sum(target_prod_kt, na.rm = TRUE), .groups = "drop")
}

## Zero out targets for crops with zero/missing yield across the whole country
which_pos_yld <- final_yields %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(sum_yld = sum(yield_t_ha, na.rm = TRUE), .groups = "drop") %>%
  dplyr::filter(!is.na(sum_yld), sum_yld > 0)
zero_crops_yld <- setdiff(targets_area$crop_code, which_pos_yld$crop_code)

pos_zero_area <- targets_area %>%
  dplyr::filter(crop_code %in% zero_crops_yld, target_area_km2 > 0)
pos_zero_prod <- targets_prod %>%
  dplyr::filter(crop_code %in% zero_crops_yld, target_prod_kt > 0)
affected_zero_crops <- sort(unique(c(pos_zero_area$crop_code, pos_zero_prod$crop_code)))
if (length(affected_zero_crops) > 0L) {
  tot_tgt_area <- sum(targets_area$target_area_km2, na.rm = TRUE)
  zeroed_area  <- sum(pos_zero_area$target_area_km2, na.rm = TRUE)
  warning(sprintf("[08_prepare_targets] Zeroing positive targets on %d crop(s) lacking positive yields (%s): %.3f km2",
                  length(affected_zero_crops), paste(affected_zero_crops, collapse = ","), zeroed_area))
  if (exists("curr_fallbacks", inherits = TRUE)) {
    curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
      stage = "08_prepare_targets", nuts0_id = curr_nuts0, year = curr_year,
      kind = "target_zeroed_missing_yield",
      requested = sprintf("%s (%.3f km2)", paste(affected_zero_crops, collapse = ","), zeroed_area),
      used = "0 km2 / 0 kt",
      affected_share = if (tot_tgt_area > 0) zeroed_area / tot_tgt_area else 0,
      reason = "Target crop(s) lacked positive EPIC/GLOBIOM yield in country"
    )
  }
}

targets_area$target_area_km2[targets_area$crop_code %in% zero_crops_yld] <- 0
targets_prod$target_prod_kt[targets_prod$crop_code %in% zero_crops_yld]   <- 0

## Replace near-empty spatial priors for crops with positive targets
col_sums <- as.numeric(col_sums_temp[1L, ])
names(col_sums) <- colnames(col_sums_temp)

to_correct <- targets_area %>%
  dplyr::filter(target_area_km2 > 0) %>%
  dplyr::filter(dplyr::coalesce(col_sums[crop_code], 0) < target_area_km2 / 100) %>%
  dplyr::pull(crop_code)

if (length(to_correct) > 0L && exists("curr_fallbacks", inherits = TRUE)) {
  tot_tgt_area <- sum(targets_area$target_area_km2, na.rm = TRUE)
  corr_area    <- sum(targets_area$target_area_km2[targets_area$crop_code %in% to_correct], na.rm = TRUE)
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "08_prepare_targets", nuts0_id = curr_nuts0, year = curr_year,
    kind = "near_empty_prior_replaced_by_yield",
    requested = paste(to_correct, collapse = ","),
    used = "area_km2 * mean_yield prior",
    affected_share = if (tot_tgt_area > 0) corr_area / tot_tgt_area else 0,
    reason = "Storm CAPRI prior sum < 1% of national target area; replaced by yield-weighted prior"
  )
}

for (jjj in to_correct) {
  mean_y <- final_yields %>%
    dplyr::filter(crop_code == jjj) %>%
    dplyr::group_by(grid_id) %>%
    dplyr::summarise(yield_t_ha = mean(yield_t_ha, na.rm = TRUE), .groups = "drop")
  update_prior <- crop_area %>%
    dplyr::select(grid_id, area_km2) %>%
    dplyr::left_join(mean_y, by = "grid_id") %>%
    dplyr::mutate(new_pri = area_km2 * yield_t_ha) %>%
    dplyr::select(grid_id, new_pri)
  colnames(update_prior)[2L] <- jjj
  save_priors <- save_priors %>%
    dplyr::select(-dplyr::any_of(jjj)) %>%
    dplyr::left_join(update_prior, by = "grid_id") %>%
    data.table::as.data.table()
}

if (length(to_correct) > 0L) {
  crop_cols_p <- setdiff(names(save_priors), "grid_id")
  save_priors[, total := rowSums(.SD, na.rm = TRUE), .SDcols = crop_cols_p]
  save_priors[total <= 0, OthAgr := 1]
  save_priors[total <= 0, total := 1]
  save_priors[, (crop_cols_p) := lapply(.SD, function(x) x / total), .SDcols = crop_cols_p]
  save_priors[, total := NULL]
}

## AQUASTAT irrigation targets via checked-in aquastat_crop_crosswalk.csv (direct + aggregate tiers)
aqua_targets <- if (exists("shared_aquastat_irri", inherits = TRUE) && !is.null(shared_aquastat_irri)) {
  shared_aquastat_irri
} else {
  check_file_hydrated(aquastat_irri_path, check_magic = FALSE)
  aq_tmp <- utils::read.csv(aquastat_irri_path, stringsAsFactors = FALSE)
  aq_tmp$Area <- normalize_faostat_area_names(aq_tmp$Area)
  aq_tmp
}

aqua_direct <- aquastat_crosswalk[mapping_tier == "direct", .(Item = aquastat_item, crop_code)]
aqua_agg    <- aquastat_crosswalk[mapping_tier == "aggregate", .(Item = aquastat_item, crop_code)]

yr_int <- suppressWarnings(as.integer(curr_year))
aqua_ctry <- aqua_targets %>% dplyr::filter(Area == faostat_country)
aqua_ctry_win <- if (!is.na(yr_int)) aqua_ctry %>% dplyr::filter(abs(suppressWarnings(as.integer(Year)) - yr_int) <= 5L) else aqua_ctry
if (nrow(aqua_ctry_win) > 0L && any(as.numeric(aqua_ctry_win$Value) > 0, na.rm = TRUE)) {
  aqua_ctry_use <- aqua_ctry_win
} else {
  if (nrow(aqua_ctry) > 0L && any(as.numeric(aqua_ctry$Value) > 0, na.rm = TRUE)) {
    yrs_used <- paste(sort(unique(aqua_ctry$Year)), collapse = ",")
    message(sprintf("  [08_prepare_targets] No positive AQUASTAT records within +/-5y of %s for %s; using all available AQUASTAT years (%s).",
                    curr_year, curr_nuts0, yrs_used))
    if (exists("curr_fallbacks", inherits = TRUE)) {
      curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
        stage = "08_prepare_targets", nuts0_id = curr_nuts0, year = curr_year,
        kind = "aquastat_all_years_fallback",
        requested = sprintf("AQUASTAT +/-5y around %s", curr_year),
        used = sprintf("all available AQUASTAT years (%s)", yrs_used),
        affected_share = NA_real_,
        reason = "No positive AQUASTAT irrigated records inside +/-5 year window"
      )
    }
  }
  aqua_ctry_use <- aqua_ctry
}

reported_items <- aqua_ctry_use %>%
  dplyr::filter(Value != 0) %>%
  dplyr::mutate(Item = sub("Harvested irrigated temporary crop area: ", "", Variable)) %>%
  dplyr::pull(Item)

covered_crops <- aqua_direct %>%
  dplyr::filter(Item %in% reported_items) %>%
  dplyr::pull(crop_code)

aqua_map_use <- dplyr::bind_rows(
  dplyr::as_tibble(aqua_direct),
  dplyr::as_tibble(aqua_agg) %>% dplyr::filter(!crop_code %in% covered_crops)
) %>%
  dplyr::distinct(Item, crop_code)

targets_irri <- aqua_ctry_use %>%
  dplyr::mutate(
    Item  = sub("Harvested irrigated temporary crop area: ", "", Variable),
    value = as.numeric(Value) * 10
  ) %>%
  dplyr::left_join(aqua_map_use, by = "Item") %>%
  dplyr::left_join(targets_area %>% dplyr::select(crop_code, target_area_km2), by = "crop_code") %>%
  dplyr::filter(!is.na(crop_code), !is.na(value), !is.na(target_area_km2), target_area_km2 > 0) %>%
  dplyr::group_by(Item, Year) %>%
  dplyr::mutate(
    share = target_area_km2 / sum(target_area_km2, na.rm = TRUE),
    value = value * share
  ) %>%
  dplyr::ungroup() %>%
  dplyr::group_by(crop_code) %>%
  dplyr::summarise(target_irri_km2 = mean(value, na.rm = TRUE), .groups = "drop") %>%
  dplyr::left_join(targets_area %>% dplyr::select(crop_code, target_area_km2), by = "crop_code")

capped_ir <- targets_irri %>% dplyr::filter(target_irri_km2 > 0.8 * target_area_km2)
if (nrow(capped_ir) > 0L && exists("curr_fallbacks", inherits = TRUE)) {
  curr_fallbacks[[length(curr_fallbacks) + 1L]] <- new_fallback_entry(
    stage = "08_prepare_targets", nuts0_id = curr_nuts0, year = curr_year,
    kind = "aquastat_irri_capped_80pct",
    requested = sprintf("%s (sum %.2f km2)", paste(capped_ir$crop_code, collapse = ","), sum(capped_ir$target_irri_km2, na.rm = TRUE)),
    used = sprintf("capped at 80%% of target_area (sum %.2f km2)", sum(0.8 * capped_ir$target_area_km2, na.rm = TRUE)),
    affected_share = sum(capped_ir$target_irri_km2 - 0.8 * capped_ir$target_area_km2, na.rm = TRUE) / max(1e-9, sum(targets_irri$target_irri_km2, na.rm = TRUE)),
    reason = "AQUASTAT irrigated crop area exceeded 80% of total crop area target"
  )
}

targets_irri <- targets_irri %>%
  dplyr::mutate(target_irri_km2 = pmin(target_irri_km2, 0.8 * target_area_km2)) %>%
  dplyr::select(crop_code, target_irri_km2)
