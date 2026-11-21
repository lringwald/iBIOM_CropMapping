##### SUPPORT: EPIC 1 km point map (simu_id) from shapefile to rds

shp_path <- resolve_input_path("EPIC/MAP/EUEPIC_SimUID_1k_updt.shp",
                               input_dir = INPUT_DIR, shared_input_dir = SHARED_INPUT_DIR)
check_file_hydrated(shp_path, check_magic = FALSE)

epic_shp <- sf::read_sf(shp_path)
if ("SimUID" %in% names(epic_shp) && !"simu_id" %in% names(epic_shp)) {
  names(epic_shp)[names(epic_shp) == "SimUID"] <- "simu_id"
}
save_rds_atomic(epic_shp, epic_map_path)
