##### SUPPORT: prepare Eurostat NUTS2 spatial priors & EW-MFA external benchmark
##### Uses country_nuts0_lookup.csv and nuts2_2021_to_2016_crosswalk.csv + canonical snake_case schema

library(data.table)
library(eurostat)

if (!exists("INPUT_DIR")) {
  if (!file.exists("user_config.R")) stop("user_config.R not found; run from repo root.")
  source("user_config.R")
  source("codes/support/fun_contracts.R")
  source("codes/01_settings.R")
  source("codes/support/fun_pasture_contracts.R")
}

country_lkp <- load_lookup_csv(country_lookup_csv, req_cols = c("nuts0_id", "in_eu28_lum"), key_cols = "nuts0_id")
eu28_codes  <- as.character(country_lkp[in_eu28_lum == TRUE]$nuts0_id)

fetch_eurostat_dt <- function(id, filters) {
  df <- eurostat::get_eurostat(id = id, filters = filters, cache = FALSE, keepFlags = FALSE)
  dt <- as.data.table(df)
  dt[, values := as.numeric(values)]
  if (!"flags" %in% names(dt)) dt[, flags := NA_character_]
  dt[, year_src := as.integer(format(as.Date(time), "%Y"))]
  dt[, nuts0_id := substr(geo, 1L, 2L)]
  dt
}

fss_waves <- c("2005", "2007", "2010", "2013", "2016", "2020")
base_flt <- list(statinfo = "TOTAL", fodder = "TOTAL", lsu = "TOTAL", uaarea = "TOTAL", unit = "HD", time = fss_waves)

cat("  Fetching Eurostat FSS NUTS2 livestock (ef_lsk_bovine, ef_lsk_sheep, ef_lsk_goats)...\n")
bov <- fetch_eurostat_dt("ef_lsk_bovine", c(base_flt, list(animals = c("A2000", "A2300F"))))
shp <- fetch_eurostat_dt("ef_lsk_sheep",  c(base_flt, list(animals = "A4100")))
got <- fetch_eurostat_dt("ef_lsk_goats",  c(base_flt, list(animals = "A4200")))

lsk_all <- rbindlist(list(bov, shp, got), fill = TRUE)
lsk_all <- lsk_all[nuts0_id %in% eu28_codes & nchar(geo) == 4L & !grepl("ZZ$", geo)]
lsk_all[, nuts2_id := harmonize_nuts2_2021_to_2016(geo, nuts2_crosswalk_csv)]

lsk_w <- dcast(
  lsk_all,
  nuts0_id + nuts2_id + year_src ~ animals,
  value.var = "values",
  fun.aggregate = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
)
lsk_flg <- dcast(
  lsk_all,
  nuts0_id + nuts2_id + year_src ~ animals,
  value.var = "flags",
  fun.aggregate = function(x) paste(unique(na.omit(x)), collapse = ";")
)

n_na_dairy_bov <- sum(!is.na(lsk_w$A2000) & is.na(lsk_w$A2300F))
n_neg_nd_bov   <- sum(!is.na(lsk_w$A2000) & !is.na(lsk_w$A2300F) & lsk_w$A2000 < lsk_w$A2300F)
if (n_na_dairy_bov > 0L || n_neg_nd_bov > 0L) {
  message(sprintf("  [prep_eurostat_priors] Bovine reconciliation: %d row(s) had NA dairy A2300F treated as 0; %d row(s) clamped where A2000 < A2300F.",
                  n_na_dairy_bov, n_neg_nd_bov))
}

lsk_sp <- rbindlist(list(
  lsk_w[, .(nuts0_id, nuts2_id, year_src, species = "dairy_cattle",     heads_fss = A2300F)],
  lsk_w[, .(nuts0_id, nuts2_id, year_src, species = "non_dairy_cattle", heads_fss = fifelse(is.na(A2000), NA_real_, pmax(0, A2000 - fifelse(is.na(A2300F), 0, A2300F))))],
  lsk_w[, .(nuts0_id, nuts2_id, year_src, species = "sheep",            heads_fss = A4100)],
  lsk_w[, .(nuts0_id, nuts2_id, year_src, species = "goats",            heads_fss = A4200)]
))

flg_sp <- rbindlist(list(
  lsk_flg[, .(nuts0_id, nuts2_id, year_src, species = "dairy_cattle",     fss_flag = A2300F)],
  lsk_flg[, .(nuts0_id, nuts2_id, year_src, species = "non_dairy_cattle", fss_flag = ifelse(nzchar(A2000), A2000, A2300F))],
  lsk_flg[, .(nuts0_id, nuts2_id, year_src, species = "sheep",            fss_flag = A4100)],
  lsk_flg[, .(nuts0_id, nuts2_id, year_src, species = "goats",            fss_flag = A4200)]
))
lsk_sp <- merge(lsk_sp, flg_sp, by = c("nuts0_id", "nuts2_id", "year_src", "species"), all.x = TRUE)
lsk_sp[fss_flag == "", fss_flag := NA_character_]

target_years <- c(2000L, 2010L, 2018L)
wave_pref <- list(
  "2000" = c(2005L, 2007L, 2010L),
  "2010" = c(2010L, 2013L, 2007L),
  "2018" = c(2016L, 2020L, 2013L)
)

lsk_targets_list <- list()
fss_log_list <- list()

for (ty in target_years) {
  prefs <- wave_pref[[as.character(ty)]]
  for (reg in eu28_codes) {
    for (sp in c("dairy_cattle", "non_dairy_cattle", "sheep", "goats")) {
      sub <- lsk_sp[nuts0_id == reg & species == sp & !is.na(heads_fss)]
      chosen_wave <- NA_integer_
      for (w in prefs) {
        if (nrow(sub[year_src == w]) > 0L && sum(sub[year_src == w]$heads_fss, na.rm = TRUE) > 0) {
          chosen_wave <- w
          break
        }
      }
      if (is.na(chosen_wave)) {
        fss_log_list[[length(fss_log_list) + 1L]] <- data.table(
          nuts0_id = reg, year = as.character(ty), species = sp,
          fss_wave = NA_integer_, year_gap = NA_integer_,
          n_nuts2 = 0L, status = "missing_fallback_to_national"
        )
        next
      }
      sel <- copy(sub[year_src == chosen_wave])
      tot_h <- sum(sel$heads_fss, na.rm = TRUE)
      sel[, `:=`(
        year        = as.character(ty),
        fss_wave    = chosen_wave,
        year_gap    = abs(chosen_wave - ty),
        nuts2_share = if (tot_h > 0) heads_fss / tot_h else NA_real_
      )]
      lsk_targets_list[[length(lsk_targets_list) + 1L]] <- sel[, .(
        nuts0_id, year, nuts2_id, species, heads_fss, nuts2_share, fss_wave, year_gap, fss_flag
      )]
      fss_log_list[[length(fss_log_list) + 1L]] <- data.table(
        nuts0_id = reg, year = as.character(ty), species = sp,
        fss_wave = chosen_wave, year_gap = abs(chosen_wave - ty),
        n_nuts2 = nrow(sel), status = "matched"
      )
    }
  }
}

nuts2_livestock <- rbindlist(lsk_targets_list)
fss_mapping_log <- rbindlist(fss_log_list)
assert_contract(
  nuts2_livestock, "prep_eurostat_priors/nuts2_livestock",
  req_cols     = c("nuts0_id", "year", "nuts2_id", "species", "heads_fss", "nuts2_share", "fss_wave"),
  key_cols     = c("nuts0_id", "year", "nuts2_id", "species"),
  non_neg_cols = c("heads_fss", "nuts2_share")
)

cat("  Fetching Eurostat agr_r_milkpr (NUTS2 cow milk)...\n")
mk <- fetch_eurostat_dt("agr_r_milkpr", list(time = as.character(target_years)))
mk <- mk[nuts0_id %in% eu28_codes & nchar(geo) == 4L & !grepl("ZZ$", geo)]
mk[, nuts2_id := harmonize_nuts2(geo)]
mk <- mk[, .(
  milk_cow_t_eurostat = if (all(is.na(values))) NA_real_ else sum(values * 1000, na.rm = TRUE),
  milk_flag = paste(unique(na.omit(flags)), collapse = ";")
), by = .(nuts0_id, year = as.character(year_src), nuts2_id)]
mk[milk_flag == "", milk_flag := NA_character_]
assert_contract(mk, "prep_eurostat_priors/nuts2_milk",
                req_cols = c("nuts0_id", "year", "nuts2_id", "milk_cow_t_eurostat"),
                key_cols = c("nuts0_id", "year", "nuts2_id"))

cat("  Fetching Eurostat env_ac_mfa (MF1221, MF1222)...\n")
consts <- load_pasture_constants(pasture_constants_csv)
dm_f <- consts[["mfa_15pct_moisture_to_dm"]]
mfa <- fetch_eurostat_dt("env_ac_mfa", list(
  material  = c("MF1221", "MF1222"),
  indic_env = "DE",
  unit      = "THS_T",
  geo       = eu28_codes,
  time      = as.character(target_years)
))
mfa_w <- dcast(
  mfa[, .(nuts0_id = geo, year = as.character(year_src), material, val_dm_t = values * 1000 * dm_f)],
  nuts0_id + year ~ material,
  value.var = "val_dm_t"
)
setnames(mfa_w, c("MF1221", "MF1222"), c("mfa_fodder_crops_dm_t", "mfa_grazed_biomass_dm_t"))
assert_contract(mfa_w, "prep_eurostat_priors/nat_mfa",
                req_cols = c("nuts0_id", "year", "mfa_fodder_crops_dm_t", "mfa_grazed_biomass_dm_t"),
                key_cols = c("nuts0_id", "year"))

out <- list(
  nuts2_livestock = nuts2_livestock,
  nuts2_milk      = mk,
  nat_mfa         = mfa_w,
  fss_mapping_log = fss_mapping_log,
  created_utc     = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
)
save_parquet_atomic(nuts2_livestock, eurostat_priors_lsk_pq_path)
save_parquet_atomic(mk, eurostat_priors_milk_pq_path)
save_parquet_atomic(mfa_w, eurostat_priors_mfa_pq_path)
write_output_sidecar(
  data_path = eurostat_priors_lsk_pq_path, product_name = "eurostat_priors_nuts2_livestock",
  run_id = "raw_ingest", domain = "pasture",
  spatial_meta = list(unit_id = "nuts0_id x year x nuts2_id x species"),
  validation_summary = list(n_rows = nrow(nuts2_livestock), fss_waves = paste(sort(unique(nuts2_livestock$fss_wave)), collapse = ","))
)
write_output_sidecar(
  data_path = eurostat_priors_milk_pq_path, product_name = "eurostat_priors_nuts2_milk",
  run_id = "raw_ingest", domain = "pasture",
  spatial_meta = list(unit_id = "nuts0_id x year x nuts2_id"),
  validation_summary = list(n_rows = nrow(mk))
)
write_output_sidecar(
  data_path = eurostat_priors_mfa_pq_path, product_name = "eurostat_priors_nat_mfa",
  run_id = "raw_ingest", domain = "pasture",
  spatial_meta = list(unit_id = "nuts0_id x year"),
  validation_summary = list(n_rows = nrow(mfa_w))
)
message(sprintf("  [prep_eurostat_priors] Saved NUTS2 livestock (%d rows), milk (%d rows), EW-MFA (%d rows) to Parquet + %s",
                nrow(nuts2_livestock), nrow(mk), nrow(mfa_w), eurostat_priors_rds_path))
