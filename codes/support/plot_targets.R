##### SUPPORT: Plot EU regional cropland targets across EU-27 + UK (no runtime package installs)

rm(list = ls())
gc()

if (!file.exists("user_config.R")) stop("user_config.R not found.")
source("user_config.R")
source("./codes/support/fun_contracts.R")
source("./codes/01_settings.R")

library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(giscoR)

dir.create("output/plot", recursive = TRUE, showWarnings = FALSE)

country_lookup <- load_lookup_csv(
  country_lookup_csv,
  req_cols = c("nuts0_id", "country_label", "faostat_name", "globiom_region", "in_eu28_lum"),
  key_cols = "nuts0_id"
)
country_grid <- standardize_spatial_keys(readRDS(country_grid_path)) %>%
  dplyr::arrange(dplyr::desc(year), nuts0_id) %>%
  dplyr::filter(year %in% as.integer(RUN_YEARS))

crop_mapping <- data.table::fread(crop_mapping_csv_path)
names(crop_mapping)[1L] <- "CAPRI"
fao_to_crop <- crop_mapping %>%
  distinct(FAO, GLOBIOM) %>%
  filter(!is.na(FAO) & !is.na(GLOBIOM)) %>%
  { setNames(.$GLOBIOM, .$FAO) }

faostat_aliases <- c(
  "United Kingdom of Great Britain and Northern Ireland" = "Great-Britain",
  "Netherlands (Kingdom of the)"                         = "Netherlands"
)

all_targets_area <- data.frame()
all_targets_prod <- data.frame()

for (JOB in seq_len(nrow(country_grid))) {
  nuts0 <- as.character(country_grid$nuts0_id[JOB])
  fao_country <- country_lookup[nuts0_id == nuts0, faostat_name][1L]
  message(sprintf("Processing target for nuts0_id: %s (%s)", nuts0, fao_country))

  if (isTRUE(GLOBIOM_targets)) {
    glob_targets <- standardize_spatial_keys(standardize_crop_columns(readRDS(globiom_target_path))) %>%
      as_tibble() %>%
      filter(substr(nuts_id, 1, nchar(nuts0)) == nuts0) %>%
      group_by(crop_code) %>%
      summarise(
        base_area_ha = sum(if ("base_area_ha" %in% names(.)) base_area_ha else BaseArea, na.rm = TRUE),
        production_t = sum(if ("production_t" %in% names(.)) production_t else production, na.rm = TRUE),
        .groups = "drop"
      )
    t_area <- glob_targets %>% transmute(crop_code, area_km2 = base_area_ha / 100, nuts0_id = nuts0)
    t_prod <- glob_targets %>% transmute(crop_code, prod_kt = production_t / 1000, nuts0_id = nuts0)
  } else {
    fao_targets <- readRDS(faostat_crop_targets_path)
    idx_m <- fao_targets$Area %in% names(faostat_aliases)
    fao_targets$Area[idx_m] <- faostat_aliases[fao_targets$Area[idx_m]]

    t_area <- fao_targets %>%
      filter(Area == fao_country, Element == "Area harvested") %>%
      mutate(crop_code = unname(fao_to_crop[Item]), area_km2 = Mean_Value / 100) %>%
      filter(!is.na(crop_code), !is.na(area_km2)) %>%
      group_by(crop_code) %>%
      summarise(area_km2 = sum(area_km2, na.rm = TRUE), .groups = "drop") %>%
      mutate(nuts0_id = nuts0)

    t_prod <- fao_targets %>%
      filter(Area == fao_country, Element == "Production") %>%
      mutate(crop_code = unname(fao_to_crop[Item]), prod_kt = Mean_Value / 1000) %>%
      filter(!is.na(crop_code), !is.na(prod_kt)) %>%
      group_by(crop_code) %>%
      summarise(prod_kt = sum(prod_kt, na.rm = TRUE), .groups = "drop") %>%
      mutate(nuts0_id = nuts0)
  }

  if (nrow(t_area) > 0L) all_targets_area <- bind_rows(all_targets_area, t_area)
  if (nrow(t_prod) > 0L) all_targets_prod <- bind_rows(all_targets_prod, t_prod)
}

eu28 <- country_lookup[as.logical(in_eu28_lum) == TRUE, nuts0_id]
eu_map <- giscoR::gisco_get_countries(region = "Europe") %>% filter(CNTR_ID %in% eu28)

plot_data_area <- expand_grid(nuts0_id = eu28, crop_code = unique(all_targets_area$crop_code)) %>%
  left_join(all_targets_area, by = c("nuts0_id", "crop_code")) %>%
  { left_join(eu_map, ., by = c("CNTR_ID" = "nuts0_id")) } %>%
  mutate(area_km2 = ifelse(area_km2 < 1, NA, area_km2))

plot_data_prod <- expand_grid(nuts0_id = eu28, crop_code = unique(all_targets_prod$crop_code)) %>%
  left_join(all_targets_prod, by = c("nuts0_id", "crop_code")) %>%
  { left_join(eu_map, ., by = c("CNTR_ID" = "nuts0_id")) } %>%
  mutate(prod_kt = ifelse(prod_kt < 1, NA, prod_kt))

target_theme <- theme_minimal() +
  theme(
    legend.position  = "bottom",
    legend.key.width = unit(4, "cm"),
    panel.grid.major = element_blank(),
    axis.text        = element_blank(),
    axis.ticks       = element_blank(),
    plot.title       = element_text(face = "bold", size = 16),
    strip.text       = element_text(face = "bold")
  )

p_area <- ggplot(plot_data_area) +
  geom_sf(aes(fill = area_km2), color = "gray30", linewidth = 0.2) +
  facet_wrap(~ crop_code, nrow = 3) +
  scale_fill_viridis_b(option = "plasma", name = "Target area (km2 = 100 ha)", trans = "log2",
                       labels = scales::comma, na.value = "grey80", n.breaks = 9) +
  coord_sf(xlim = c(-12, 35), ylim = c(35, 70), expand = FALSE) +
  target_theme +
  labs(title = "Regional crop area targets")

p_prod <- ggplot(plot_data_prod) +
  geom_sf(aes(fill = prod_kt), color = "gray30", linewidth = 0.2) +
  facet_wrap(~ crop_code, nrow = 3) +
  scale_fill_viridis_b(option = "viridis", name = "Target production (kt)", trans = "log2",
                       labels = scales::comma, na.value = "grey80", n.breaks = 9) +
  coord_sf(xlim = c(-12, 35), ylim = c(35, 70), expand = FALSE) +
  target_theme +
  labs(title = "Regional crop production targets")

ggsave("output/plot/target_maps_area_facetted.png", plot = p_area, width = 10, height = 8, dpi = 300, bg = "white")
ggsave("output/plot/target_maps_prod_facetted.png", plot = p_prod, width = 10, height = 8, dpi = 300, bg = "white")
message("Saved EU target facet maps under output/plot/.")
