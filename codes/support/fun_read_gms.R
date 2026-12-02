# file_path <- "input/mappings/SimUID_map.gms"
# header.line = 30
# data.lines = c(32, 212738)

extract_set_columns <- function(set_string) {
  # Use regex to extract the part inside parentheses
  match <- regmatches(set_string, regexpr("\\((.*?)\\)", set_string))

  # Remove parentheses and split by comma
  columns <- unlist(strsplit(gsub("[()]", "", match), ","))

  # Trim any whitespace
  columns <- trimws(columns)

  return(columns)
}


read_gms_data <- function(file_path, header.line=1, data.lines=c(2,length(lines))) {
  # Read all lines from the file
  lines <- readLines(file_path)

  header <- lines[header.line]
  lines <- lines[c((data.lines[1]:data.lines[2]))]



  # Remove header and trailing '/' (filtering valid data lines)
  lines <- lines[!grepl("SET|/", lines)]

  # Trim leading and trailing whitespaces
  lines <- trimws(lines)

  # Remove empty lines
  lines <- lines[lines != ""]

  data_list <- strsplit(lines, "[\\.]+")


  # Convert to a data frame
  df <- do.call(rbind, data_list)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  # Apply gsub to remove all spaces
  df <- data.frame(lapply(df, function(x) gsub(" ", "", x)))


  # Rename columns
  colnames(df) <- extract_set_columns(header)

  # Remove dots from variable values
  df[] <- lapply(df, function(x) gsub("^\\.", "", x))

  return(df)
}

#' Shared loader for GLOBIOM data_crops.gdx joined to SimU mapping and deduplicated by cell multiplicity
load_globiom_crop_gdx <- function(input_dir = INPUT_DIR,
                                  shared_input_dir = SHARED_INPUT_DIR,
                                  simu_map_file = simu_map_path) {
  if (!exists("GAMS_PATH") || !nzchar(GAMS_PATH)) {
    stop("[load_globiom_crop_gdx] GAMS_PATH must be set (via env var GAMS_PATH or user_config.R) to read .gdx files.")
  }
  requireNamespace("gdxrrw", quietly = TRUE)
  gdxrrw::igdx(GAMS_PATH)

  glob_dir <- resolve_input_path("GLOBIOM", input_dir = input_dir, shared_input_dir = shared_input_dir)
  crop_files <- sort(list.files(glob_dir, pattern = "[.]gdx$", full.names = TRUE))
  if (length(crop_files) == 0L) stop("[load_globiom_crop_gdx] No .gdx file found in ", glob_dir)
  pref_gdx <- crop_files[basename(crop_files) == "data_crops.gdx"]
  target_gdx <- if (length(pref_gdx) == 1L) pref_gdx else {
    if (length(crop_files) > 1L) {
      warning(sprintf("[load_globiom_crop_gdx] Multiple .gdx files in %s; using %s", glob_dir, basename(crop_files[1L])), call. = FALSE)
    }
    crop_files[1L]
  }
  check_file_hydrated(target_gdx, check_magic = FALSE)

  crop_dat <- gdxrrw::rgdx.param(target_gdx, symName = "CROP_DATA") %>%
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character))

  crop_dat_proc <- crop_dat %>%
    dplyr::filter(SPECIES == ALLITEM | ALLITEM == "BaseArea", nchar(ALLTECH) == 2L) %>%
    dplyr::mutate(ALLITEM = ifelse(ALLITEM == "BaseArea", "BaseArea", "Yield")) %>%
    tidyr::pivot_wider(names_from = ALLITEM, values_from = CROP_DATA, values_fill = 0) %>%
    dplyr::mutate(BaseArea = BaseArea * 1000)

  full_map <- readRDS(simu_map_file) %>%
    dplyr::rename("AllColRow" = "ALLCOLROW", "ANYREGION" = "ALLCOUNTRY", "AEZCLASS" = "AezClass") %>%
    dplyr::select(-dplyr::any_of("ColRow30")) %>%
    standardize_spatial_keys() %>%
    as.data.frame()

  join_cols <- intersect(names(crop_dat_proc), names(full_map))
  if (length(join_cols) == 0L) stop("[load_globiom_crop_gdx] No shared join keys between CROP_DATA and simu_map.")
  crop_dat_proc <- crop_dat_proc %>% dplyr::left_join(full_map, by = join_cols)

  n_unmapped_simu <- sum(is.na(crop_dat_proc$simu_id))
  if (n_unmapped_simu > 0L) {
    message(sprintf("[load_globiom_crop_gdx] %d CROP_DATA rows did not match any simu_id in %s.",
                    n_unmapped_simu, basename(simu_map_file)))
  }

  dup_keys <- c("ANYREGION", "AllColRow", "AltiClass", "SlpClass", "SoilClass", "AEZCLASS", "SPECIES", "ALLTECH")
  dup_chk <- crop_dat_proc %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(dup_keys))) %>%
    dplyr::summarise(duplication_factor = dplyr::n(), .groups = "drop")

  crop_dat_proc <- crop_dat_proc %>%
    dplyr::left_join(dup_chk, by = dup_keys) %>%
    dplyr::mutate(BaseArea = BaseArea / duplication_factor)

  list(raw_crop_dat = crop_dat, crop_dat_proc = crop_dat_proc)
}
