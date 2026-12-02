##### SUPPORT: SimU -> ColRow / LU / AEZ mapping from GLOBIOM .gms set files

source("./codes/support/fun_read_gms.R")

lu_map <- read_gms_data(file.path(mapping_dir, "SimUID_map.gms"), header.line = 30, data.lines = c(32, 212738))
lu_map <- dplyr::filter(lu_map, !grepl("_Any", AltiClass))

aez_map <- read_gms_data(file.path(mapping_dir, "set_simuAEZmap.gms"), header.line = 1, data.lines = c(3, 211672)) %>%
  dplyr::rename("ALLCOUNTRY" = "COUNTRY", "ColRow30" = "AllColRow")
aez_join_cols <- intersect(names(lu_map), names(aez_map))
if (length(aez_join_cols) == 0L || !"SimUID" %in% aez_join_cols) {
  stop("[prep_simu_cr_lu_map] No valid shared join keys between lu_map and aez_map.")
}
final_simu <- dplyr::left_join(lu_map, aez_map, by = aez_join_cols)

luid_map <- read_gms_data(file.path(mapping_dir, "SimUIDlu_map.gms"), header.line = 31, data.lines = c(33, 425446))
luid_map <- dplyr::filter(luid_map, !grepl("_Any", AltiClass)) %>%
  dplyr::rename("AllColRow" = "ALLCOLROW", "ANYREGION" = "ALLCOUNTRY")
luid_join_cols <- intersect(names(final_simu), names(luid_map))
if (length(luid_join_cols) == 0L || !"SimUID" %in% luid_join_cols) {
  stop("[prep_simu_cr_lu_map] No valid shared join keys between final_simu and luid_map.")
}

final_simu <- dplyr::left_join(final_simu, luid_map, by = luid_join_cols)
save_rds_atomic(final_simu, simu_map_path)
