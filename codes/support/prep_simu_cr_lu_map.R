##### SUPPORT: SimU -> ColRow / LU / AEZ mapping from GLOBIOM .gms set files

source("./codes/support/fun_read_gms.R")

lu_map <- read_gms_data(file.path(mapping_dir, "SimUID_map.gms"), header.line = 30, data.line = c(32, 212738))
lu_map <- dplyr::filter(lu_map, !grepl("_Any", AltiClass))

aez_map <- read_gms_data(file.path(mapping_dir, "set_simuAEZmap.gms"), header.line = 1, data.line = c(3, 211672))
final_simu <- dplyr::left_join(lu_map, dplyr::rename(aez_map, "ALLCOUNTRY" = "COUNTRY", "ColRow30" = "AllColRow"))

luid_map <- read_gms_data(file.path(mapping_dir, "SimUIDlu_map.gms"), header.line = 31, data.line = c(33, 425446))
luid_map <- dplyr::filter(luid_map, !grepl("_Any", AltiClass)) %>%
  dplyr::rename("AllColRow" = "ALLCOLROW", "ANYREGION" = "ALLCOUNTRY")

final_simu <- dplyr::left_join(final_simu, luid_map)
save_rds_atomic(final_simu, simu_map_path)
