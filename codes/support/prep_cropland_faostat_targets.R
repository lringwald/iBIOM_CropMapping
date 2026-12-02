##### SUPPORT: prepare reproducible year-matched 5-year centered FAOSTAT cropland targets
##### Windows: 2000 -> 1998-2002 | 2010 -> 2008-2012 | 2018 -> 2016-2020
##### Source: Production_Crops_Livestock_E_All_Data.zip (fallback: Europe + Asia ZIPs)
##### Exports faostat_avg_<window>.rds under input/targets/ covering all EU-27 + UK (incl. Cyprus).

library(data.table)

if (!exists("INPUT_DIR")) {
  if (!file.exists("user_config.R")) stop("user_config.R not found; run from repo root.")
  source("user_config.R")
  source("codes/support/fun_contracts.R")
  source("codes/01_settings.R")
}

canonical_fao_items <- c(
  "Barley", "Beans, dry", "Chick peas, dry", "Cotton seed",
  "Groundnuts, excluding shelled", "Maize (corn)", "Millet", "Potatoes",
  "Rape or colza seed", "Rice", "Rye", "Sorghum", "Soya beans",
  "Sugar beet", "Sugar cane", "Sunflower seed", "Sweet potatoes", "Wheat"
)

if (exists("crop_mapping_csv_path", inherits = TRUE) && file.exists(crop_mapping_csv_path)) {
  crop_mapping <- data.table::fread(file = crop_mapping_csv_path)
  fao_items <- sort(unique(crop_mapping$FAO[!is.na(crop_mapping$FAO) & nzchar(crop_mapping$FAO)]))
} else {
  warning("[prep_cropland_faostat_targets] crop_mapping_csv_path not found; using built-in canonical_fao_items list.", call. = FALSE)
  fao_items <- canonical_fao_items
}

country_lkp <- load_lookup_csv(country_lookup_csv, req_cols = c("nuts0_id", "faostat_name", "in_eu28_lum"), key_cols = "nuts0_id")
eu28_fao    <- sort(unique(as.character(country_lkp[as.logical(in_eu28_lum) == TRUE]$faostat_name)))

read_qcl_zip <- function(zip_path, fao_items) {
  check_file_hydrated(zip_path, check_magic = TRUE)
  td <- tempfile("qcl_crop_targets_")
  dir.create(td, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)

  fl <- utils::unzip(zip_path, list = TRUE)$Name
  csv_nm <- fl[grepl("^Production_Crops_Livestock_E_.*[.]csv$", fl) & !grepl("(NOFLAG|AreaCodes|Elements|Flags|ItemCodes)[.]csv$", fl)][1L]
  if (is.na(csv_nm)) stop("[prep_cropland_faostat_targets] Data CSV not found inside ", zip_path)
  utils::unzip(zip_path, files = csv_nm, exdir = td, overwrite = TRUE)
  dt <- data.table::fread(file = file.path(td, csv_nm))
  dt[Element %in% c("Area harvested", "Production") & Item %in% fao_items]
}

all_zip  <- file.path(faostat_raw_dir, "Production_Crops_Livestock_E_All_Data.zip")
eur_zip  <- file.path(faostat_raw_dir, "Production_Crops_Livestock_E_Europe.zip")
asia_zip <- file.path(faostat_raw_dir, "Production_Crops_Livestock_E_Asia.zip")

if (file.exists(all_zip)) {
  message("  [prep_cropland_faostat_targets] Reading global archive: ", basename(all_zip))
  qcl_all <- read_qcl_zip(all_zip, fao_items)
} else if (file.exists(eur_zip) && file.exists(asia_zip)) {
  warning("[prep_cropland_faostat_targets] Production_Crops_Livestock_E_All_Data.zip missing; falling back to Europe + Asia archives.", call. = FALSE)
  qcl_all <- unique(data.table::rbindlist(list(read_qcl_zip(eur_zip, fao_items), read_qcl_zip(asia_zip, fao_items)), use.names = TRUE, fill = TRUE))
} else {
  stop("[prep_cropland_faostat_targets] Missing ", all_zip, " (or combined Europe + Asia QCL archives required for Cyprus).")
}

windows <- list(
  "1998_2002" = as.character(1998:2002),
  "2008_2012" = as.character(2008:2012),
  "2016_2020" = as.character(2016:2020)
)
out_dir <- dirname(faostat_crop_targets_path)

for (wtag in names(windows)) {
  ycols <- intersect(paste0("Y", windows[[wtag]]), names(qcl_all))
  if (length(ycols) == 0L) stop("[prep_cropland_faostat_targets] Missing year columns for window ", wtag)
  m_mat <- as.matrix(qcl_all[, lapply(.SD, as.numeric), .SDcols = ycols])
  n_obs <- rowSums(!is.na(m_mat))
  dt_w  <- qcl_all[, .(Area, Item, Element, Unit)]
  dt_w[, Mean_Value := ifelse(n_obs > 0L, rowMeans(m_mat, na.rm = TRUE), NA_real_)]
  dt_w <- dt_w[!is.na(Mean_Value)]
  data.table::setorder(dt_w, Area, Item, Element, Unit)

  eu_cov <- dt_w[, .(Area_norm = normalize_faostat_area_names(Area), Element, Mean_Value)]
  miss_area <- setdiff(eu28_fao, unique(eu_cov[Element == "Area harvested" & Mean_Value > 0]$Area_norm))
  miss_prod <- setdiff(eu28_fao, unique(eu_cov[Element == "Production" & Mean_Value > 0]$Area_norm))
  if (length(miss_area) > 0L || length(miss_prod) > 0L) {
    stop(sprintf("[prep_cropland_faostat_targets] Incomplete EU-27+UK coverage in window %s (missing Area harvested: %s; Production: %s)",
                 wtag, paste(miss_area, collapse = ", "), paste(miss_prod, collapse = ", ")))
  }

  out_rds <- file.path(out_dir, sprintf("faostat_avg_%s.rds", wtag))
  save_rds_atomic(dplyr::as_tibble(dt_w), out_rds)
  message(sprintf("  [prep_cropland_faostat_targets] Wrote %d rows (%d areas, all 28 EU-27+UK incl. Cyprus) -> %s",
                  nrow(dt_w), data.table::uniqueN(dt_w$Area), out_rds))
}

