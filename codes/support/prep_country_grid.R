##### SUPPORT: define the country x year grid the pipeline loops over

if (!exists("country_lookup_csv") && file.exists("codes/support/dictionaries/country_nuts0_lookup.csv")) {
  country_lookup_csv <- "codes/support/dictionaries/country_nuts0_lookup.csv"
}
if (!exists("load_lookup_csv", mode = "function") && file.exists("codes/support/fun_contracts.R")) {
  source("codes/support/fun_contracts.R")
}
if (!exists("country_grid_path") && file.exists("codes/01_settings.R")) {
  if (!exists("INPUT_DIR") && file.exists("user_config.R")) source("user_config.R")
  source("codes/01_settings.R")
}

country_lkp <- load_lookup_csv(
  country_lookup_csv,
  req_cols = c("nuts0_id", "country_label", "in_eu28_lum"),
  key_cols = "nuts0_id"
)
eu_ctry <- country_lkp[in_eu28_lum == TRUE, .(nuts0_id = as.character(nuts0_id), country_label = as.character(country_label))]

yrs_avail <- unique(as.character(c(
  if (exists("RUN_YEARS", inherits = TRUE)) RUN_YEARS else character(),
  if (exists("PASTURE_RUN_YEARS", inherits = TRUE)) PASTURE_RUN_YEARS else character(),
  c("2018", "2010", "2000")
)))
yrs_avail <- yrs_avail[nzchar(yrs_avail)]

country_grid <- as.data.frame(data.table::CJ(
  year     = yrs_avail,
  nuts0_id = eu_ctry$nuts0_id,
  sorted   = FALSE
))
country_grid <- merge(country_grid, as.data.frame(eu_ctry), by = "nuts0_id", all.x = TRUE, sort = FALSE)
country_grid <- country_grid[order(-suppressWarnings(as.integer(country_grid$year)), country_grid$nuts0_id),
                             c("year", "nuts0_id", "country_label"), drop = FALSE]
rownames(country_grid) <- NULL

out_cg_path <- if (exists("country_grid_path", inherits = TRUE)) country_grid_path else country.grid.path
dir.create(dirname(out_cg_path), recursive = TRUE, showWarnings = FALSE)
save_rds_atomic(country_grid, out_cg_path)
