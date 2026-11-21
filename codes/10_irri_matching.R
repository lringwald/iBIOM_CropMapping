##### CODE 10: irrigation matching — binned irrigated-area likelihood (Bonn layer)

check_file_hydrated(irri_raster_path, check_magic = TRUE)
irri_rast <- terra::rast(irri_raster_path)
irri_rast <- terra::crop(irri_rast, terra::ext(temp_eea))

## Extract raster values using cell centroids for aligned 1x1 km grids
if (all(c("grid_id", "x_laea_m", "y_laea_m") %in% names(crop_area))) {
  pts_dt <- unique(data.table::as.data.table(crop_area)[, .(grid_id, x_c = x_laea_m + 500, y_c = y_laea_m + 500)], by = "grid_id")
  temp_irri <- terra::extract(irri_rast, as.matrix(pts_dt[, .(x_c, y_c)]))
  temp_irri$grid_id <- pts_dt$grid_id
} else {
  pts <- sf::st_centroid(temp_eea)
  temp_irri <- terra::extract(irri_rast, terra::vect(pts))
  temp_irri$grid_id <- temp_eea$grid_id
}
temp_irri$ID <- NULL
temp_irri <- data.table::as.data.table(temp_irri)
val_col <- setdiff(names(temp_irri), "grid_id")[1L]
data.table::setnames(temp_irri, val_col, "irri_cell_ha")
temp_irri <- temp_irri[grid_id %in% unique_grid_ids]

## Binned likelihood classes from irrigated area per 1 km2 cell (0-100 ha)
temp_irri <- temp_irri[!is.na(irri_cell_ha) & irri_cell_ha > 0]
temp_irri[, ir_class := paste0("Class_", pmin(ceiling(pmin(irri_cell_ha, 100) / 10), 10L))]

classes <- paste0("Class_", 10:1)
if (nrow(temp_irri) > 0L) {
  temp_irri <- data.table::dcast(
    data.table::copy(temp_irri)[, irri_share := irri_cell_ha / 100],
    grid_id ~ ir_class,
    value.var = "irri_share",
    fill = 0
  )
} else {
  temp_irri <- data.table::data.table(grid_id = character())
}
for (cl in setdiff(classes, names(temp_irri))) temp_irri[, (cl) := numeric()]

temp_irri[, Class_rest := pmax(0, 1 - rowSums(.SD, na.rm = TRUE)), .SDcols = classes]

irri_res <- dplyr::inner_join(dplyr::as_tibble(area_alloc), dplyr::as_tibble(temp_irri), by = "grid_id")
classes <- c(classes, "Class_rest")

allocate_irri <- function(df, target) {
  df$irrigated <- 0
  if (length(target) == 0L || is.na(target)) target <- 0
  remaining <- target

  for (cl in classes) {
    if (!cl %in% names(df)) next
    avail <- sum(df$area_km2 * df[[cl]], na.rm = TRUE)
    if (avail <= 0) next
    if (remaining <= 0) break

    if (remaining >= avail) {
      df$irrigated <- df$irrigated + df$area_km2 * df[[cl]]
      remaining <- remaining - avail
    } else {
      frac <- remaining / avail
      df$irrigated <- df$irrigated + df$area_km2 * df[[cl]] * frac
      remaining <- 0
      break
    }
  }
  df
}

if (nrow(irri_res) > 0L) {
  result_irri <- irri_res %>%
    dplyr::group_by(crop_code) %>%
    dplyr::group_modify(~{
      target <- targets_irri$target_irri_km2[match(.y$crop_code, targets_irri$crop_code)]
      allocate_irri(.x, target)
    }) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(crop_code, grid_id) %>%
    dplyr::summarise(irri_area_km2 = sum(irrigated), .groups = "drop")

  class_cols <- grep("^Class_", names(irri_res), value = TRUE)
  max_irri <- irri_res %>%
    dplyr::mutate(max_irri_km2 = area_km2 * rowSums(dplyr::across(dplyr::all_of(class_cols)), na.rm = TRUE)) %>%
    dplyr::group_by(crop_code) %>%
    dplyr::summarise(max_irri_km2 = sum(max_irri_km2, na.rm = TRUE), .groups = "drop")
} else {
  result_irri <- dplyr::tibble(crop_code = character(), grid_id = character(), irri_area_km2 = numeric())
  max_irri <- dplyr::tibble(crop_code = unique(area_alloc$crop_code), max_irri_km2 = 0)
}

overview_irri <- max_irri %>%
  dplyr::left_join(targets_irri %>% dplyr::select(crop_code, target_irri_km2), by = "crop_code") %>%
  dplyr::left_join(
    result_irri %>%
      dplyr::group_by(crop_code) %>%
      dplyr::summarise(actual_irri_km2 = sum(irri_area_km2, na.rm = TRUE), .groups = "drop"),
    by = "crop_code"
  )
