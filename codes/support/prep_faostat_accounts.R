##### SUPPORT: prepare FAOSTAT 5-year centered average national ruminant accounts & per-head coefficients
##### Windows: 2000 -> 1998-2002 | 2010 -> 2008-2012 | 2018 -> 2016-2020
##### Exports per window:
#####   - faostat_livestock_avg_<window>.{rds,csv,parquet} (+ .parquet.json) matching cropland faostat_avg_1998_2002 schema
#####   - faostat_livestock_<year>.{rds,csv} single-year snapshot matching cropland faostat_2000 schema
##### Exports combined model table:
#####   - faostat_national_accounts.{rds,parquet} (+ .parquet.json) derived from the 5-year centered Mean_Value totals

library(data.table)
library(countrycode)

if (!exists("INPUT_DIR")) {
  if (!file.exists("user_config.R")) stop("user_config.R not found; run from repo root.")
  source("user_config.R")
  source("codes/support/fun_contracts.R")
  source("codes/01_settings.R")
  source("codes/support/fun_pasture_contracts.R")
}

country_lkp <- load_lookup_csv(country_lookup_csv, req_cols = c("nuts0_id", "faostat_name", "in_eu28_lum"), key_cols = "nuts0_id")
eu28_lkp    <- country_lkp[in_eu28_lum == TRUE]
eu28_codes  <- as.character(eu28_lkp$nuts0_id)
fao_to_nuts0 <- stats::setNames(as.character(eu28_lkp$nuts0_id), as.character(eu28_lkp$faostat_name))

year_windows <- list(
  "2000" = list(years = as.character(1998:2002), tag = "1998_2002"),
  "2010" = list(years = as.character(2008:2012), tag = "2008_2012"),
  "2018" = list(years = as.character(2016:2020), tag = "2016_2020")
)
yrs_keep <- as.character(sort(unique(unlist(lapply(year_windows, `[[`, "years")))))

collapse_flag <- function(x) {
  u <- unique(stats::na.omit(x[nzchar(x)]))
  if (length(u) == 0L) NA_character_ else paste(u, collapse = ";")
}

read_faostat_zip_csv <- function(zip_path, csv_pattern, yrs) {
  check_file_hydrated(zip_path, check_magic = TRUE)
  td <- tempfile("faostat_")
  dir.create(td, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  fl <- utils::unzip(zip_path, list = TRUE)$Name
  target_csv <- fl[grepl(csv_pattern, fl)][1]
  if (is.na(target_csv)) stop(sprintf("[prep_faostat_accounts] Pattern '%s' not found in %s", csv_pattern, zip_path))
  utils::unzip(zip_path, files = target_csv, exdir = td, overwrite = TRUE)
  dt <- fread(file.path(td, target_csv))

  dt[, Area_norm := normalize_faostat_area_names(Area)]
  dt[, nuts0_id := unname(fao_to_nuts0[Area_norm])]
  dt <- dt[nuts0_id %in% eu28_codes]
  missing_eu28 <- setdiff(eu28_codes, unique(dt$nuts0_id))
  if (length(missing_eu28) > 0L) {
    warning(sprintf("[prep_faostat_accounts] Missing %d EU-28 countries in %s: %s",
                    length(missing_eu28), basename(zip_path), paste(missing_eu28, collapse = ", ")), call. = FALSE)
  }

  id_cols  <- intersect(c("nuts0_id", "Area", "Item", "Element", "Source", "Unit"), names(dt))
  val_cols <- intersect(paste0("Y", yrs), names(dt))
  flg_cols <- intersect(paste0("Y", yrs, "F"), names(dt))
  if (length(val_cols) == 0L) stop(sprintf("[prep_faostat_accounts] None of requested years found in %s", basename(zip_path)))

  v_long <- melt(
    dt[, c(id_cols, val_cols), with = FALSE],
    id.vars = id_cols, measure.vars = val_cols,
    variable.name = "ycol", value.name = "value", variable.factor = FALSE
  )
  v_long[, year := as.character(sub("^Y", "", ycol))]
  v_long[, ycol := NULL]

  if (length(flg_cols) > 0L) {
    f_long <- melt(
      dt[, c(id_cols, flg_cols), with = FALSE],
      id.vars = id_cols, measure.vars = flg_cols,
      variable.name = "fcol", value.name = "flag", variable.factor = FALSE
    )
    f_long[, year := as.character(sub("^Y([0-9]+)F$", "\\1", fcol))]
    f_long[, fcol := NULL]
    res <- merge(v_long, f_long, by = c(id_cols, "year"), all.x = TRUE)
  } else {
    res <- v_long[, flag := NA_character_]
  }
  res[, value := as.numeric(value)]
  res
}

average_faostat_windows <- function(dt_long, domain_label, default_source = domain_label) {
  d <- copy(dt_long)
  if (!"Source" %in% names(d)) d[, Source := default_source]
  d[, Domain := domain_label]
  out_list <- vector("list", length(year_windows))
  names(out_list) <- names(year_windows)
  for (ty in names(year_windows)) {
    w_spec <- year_windows[[ty]]
    sub <- d[year %in% w_spec$years]
    agg <- sub[, .(
      Mean_Value  = if (all(is.na(value))) NA_real_ else mean(value, na.rm = TRUE),
      N_Years_Obs = as.integer(sum(!is.na(value))),
      Flag        = collapse_flag(flag)
    ), by = .(nuts0_id, Area, Domain, Item, Element, Source, Unit)]
    agg[, `:=`(Year_Target = ty, Year_Window = w_spec$tag)]
    out_list[[ty]] <- agg
  }
  rbindlist(out_list, use.names = TRUE)
}

## 1. GLE: species stocks + CH4/N2O emissions
sp_map <- c(
  "Cattle, dairy"     = "dairy_cattle",
  "Cattle, non-dairy" = "non_dairy_cattle",
  "Sheep"             = "sheep",
  "Goats"             = "goats"
)
gle_specs <- list(
  list("Stocks", "FAO TIER 1", "heads", 1),
  list("Stocks", "UNFCCC", "heads_unfccc", 1),
  list("Enteric fermentation (Emissions CH4)", "FAO TIER 1", "ch4_enteric_t", 1000),
  list("Enteric fermentation (Emissions CH4)", "UNFCCC", "ch4_enteric_unfccc_t", 1000),
  list("Manure management (Emissions CH4)", "FAO TIER 1", "ch4_manure_mgt_t", 1000),
  list("Manure management (Emissions CH4)", "UNFCCC", "ch4_manure_mgt_unfccc_t", 1000),
  list("Manure management (Direct emissions N2O)", "FAO TIER 1", "n2o_manure_mgt_direct_t", 1000),
  list("Manure management (Direct emissions N2O)", "UNFCCC", "n2o_manure_mgt_direct_unfccc_t", 1000),
  list("Manure management (Indirect emissions N2O)", "FAO TIER 1", "n2o_manure_mgt_indirect_t", 1000),
  list("Manure left on pasture (Direct emissions N2O)", "FAO TIER 1", "n2o_pasture_prp_direct_t", 1000),
  list("Manure left on pasture (Indirect emissions N2O)", "FAO TIER 1", "n2o_pasture_prp_indirect_t", 1000),
  list("Manure applied to soils (Direct emissions N2O)", "FAO TIER 1", "n2o_manure_applied_direct_t", 1000),
  list("Manure applied to soils (Indirect emissions N2O)", "FAO TIER 1", "n2o_manure_applied_indirect_t", 1000)
)
gle_elems <- unique(vapply(gle_specs, `[[`, character(1), 1L))

gle_zip <- file.path(faostat_raw_dir, "Emissions_livestock_E_Europe.zip")
gle_raw <- read_faostat_zip_csv(gle_zip, "^Emissions_livestock_E_Europe[.]csv$", yrs_keep)
gle_raw <- gle_raw[Item %in% names(sp_map) & Element %in% gle_elems & Source %in% c("FAO TIER 1", "UNFCCC")]
assert_contract(gle_raw, "prep_faostat_accounts/GLE_annual",
                req_cols = c("nuts0_id", "year", "Item", "Element", "Source", "Unit", "value"),
                key_cols = c("nuts0_id", "year", "Item", "Element", "Source"))
gle_avg <- average_faostat_windows(gle_raw, domain_label = "GLE")
gle_avg[, species := unname(sp_map[Item])]

## 2. EMN: N excretion & pathways (kg N)
emn_specs <- list(
  list("Amount excreted in manure (N content)", "n_excreted_total_kg"),
  list("Manure left on pasture (N content)", "n_left_on_pasture_kg"),
  list("Manure management (manure treated, N content)", "n_treated_mms_kg"),
  list("Manure applied to soils (N content)", "n_applied_soils_kg")
)
emn_elems <- vapply(emn_specs, `[[`, character(1), 1L)

emn_zip <- file.path(faostat_raw_dir, "Environment_LivestockManure_E_Europe.zip")
emn_raw <- read_faostat_zip_csv(emn_zip, "^Environment_LivestockManure_E_Europe[.]csv$", yrs_keep)
emn_raw <- emn_raw[Item %in% names(sp_map) & Element %in% emn_elems]
assert_contract(emn_raw, "prep_faostat_accounts/EMN_annual",
                req_cols = c("nuts0_id", "year", "Item", "Element", "value"),
                key_cols = c("nuts0_id", "year", "Item", "Element"))
emn_avg <- average_faostat_windows(emn_raw, domain_label = "EMN", default_source = "FAOSTAT EMN")
emn_avg[, species := unname(sp_map[Item])]

## 3. EK: official FAOSTAT Livestock Units (LSU)
ek_zip <- file.path(faostat_raw_dir, "Environment_LivestockPatterns_E_Europe.zip")
ek_raw <- read_faostat_zip_csv(ek_zip, "^Environment_LivestockPatterns_E_Europe[.]csv$", yrs_keep)
ek_raw <- ek_raw[Element == "Stocks" & Unit == "LSU" & Item %in% c("Cattle", "Sheep", "Goats")]
assert_contract(ek_raw, "prep_faostat_accounts/EK_annual",
                req_cols = c("nuts0_id", "year", "Item", "value"),
                key_cols = c("nuts0_id", "year", "Item"))
ek_avg <- average_faostat_windows(ek_raw, domain_label = "EK", default_source = "FAOSTAT EK")

## 4. QCL: milk and meat production (tonnes)
qcl_items <- c(
  "Raw milk of cattle", "Raw milk of sheep", "Raw milk of goats",
  "Meat of cattle with the bone, fresh or chilled",
  "Meat of sheep, fresh or chilled",
  "Meat of goat, fresh or chilled"
)
qcl_zip <- file.path(faostat_raw_dir, "Production_Crops_Livestock_E_Europe.zip")
qcl_raw <- read_faostat_zip_csv(qcl_zip, "^Production_Crops_Livestock_E_Europe[.]csv$", yrs_keep)
qcl_raw <- qcl_raw[Element == "Production" & Unit == "t" & Item %in% qcl_items]
assert_contract(qcl_raw, "prep_faostat_accounts/QCL_annual",
                req_cols = c("nuts0_id", "year", "Item", "value"),
                key_cols = c("nuts0_id", "year", "Item"))
qcl_avg <- average_faostat_windows(qcl_raw, domain_label = "QCL", default_source = "FAOSTAT QCL")

## Export reference 5-year centered averages + single-year snapshots matching cropland faostat_avg_1998_2002 structure
tag_dom <- function(dt, dom, src) {
  d <- copy(dt)
  if (!"Source" %in% names(d)) d[, Source := src]
  d[, Domain := dom]
  d
}
all_annual_ref <- rbindlist(list(
  tag_dom(gle_raw, "GLE", "FAOSTAT GLE"),
  tag_dom(emn_raw, "EMN", "FAOSTAT EMN"),
  tag_dom(ek_raw,  "EK",  "FAOSTAT EK"),
  tag_dom(qcl_raw, "QCL", "FAOSTAT QCL")
), use.names = TRUE)

all_avg_ref <- rbindlist(list(
  gle_avg[, -"species"],
  emn_avg[, -"species"],
  ek_avg,
  qcl_avg
), use.names = TRUE)

## Build species-level faostat_national_accounts from the 5-year centered Mean_Value totals
pull_gle_avg <- function(elem_name, src_name, out_col, mult = 1) {
  sub <- gle_avg[Element == elem_name & Source == src_name,
                 .(nuts0_id, year = Year_Target, species, val = Mean_Value * mult, flg = Flag)]
  setnames(sub, c("val", "flg"), c(out_col, paste0(out_col, "_flag")))
  sub
}

base_keys <- unique(gle_avg[Source == "FAO TIER 1", .(nuts0_id, year = Year_Target, year_window = Year_Window, species)])
acc <- copy(base_keys)

for (sp in gle_specs) {
  d <- pull_gle_avg(sp[[1]], sp[[2]], sp[[3]], sp[[4]])
  acc <- merge(acc, d, by = c("nuts0_id", "year", "species"), all.x = TRUE)
}

keep_flags <- c("heads_flag", "ch4_enteric_t_flag", "ch4_enteric_unfccc_t_flag")
drop_flags <- setdiff(grep("_flag$", names(acc), value = TRUE), keep_flags)
if (length(drop_flags) > 0L) acc[, (drop_flags) := NULL]

add_na_safe <- function(a, b) {
  data.table::fifelse(is.na(a) & is.na(b), NA_real_, data.table::fcoalesce(as.numeric(a), 0) + data.table::fcoalesce(as.numeric(b), 0))
}
acc[, `:=`(
  n2o_manure_mgt_total_t     = add_na_safe(n2o_manure_mgt_direct_t, n2o_manure_mgt_indirect_t),
  n2o_pasture_prp_total_t    = add_na_safe(n2o_pasture_prp_direct_t, n2o_pasture_prp_indirect_t),
  n2o_manure_applied_total_t = add_na_safe(n2o_manure_applied_direct_t, n2o_manure_applied_indirect_t)
)]

for (sp in emn_specs) {
  sub <- emn_avg[Element == sp[[1]], .(nuts0_id, year = Year_Target, species, val = Mean_Value)]
  setnames(sub, "val", sp[[2]])
  acc <- merge(acc, sub, by = c("nuts0_id", "year", "species"), all.x = TRUE)
}

ek_wide <- dcast(ek_avg, nuts0_id + Year_Target ~ Item, value.var = "Mean_Value")
setnames(ek_wide, "Year_Target", "year")
acc <- merge(acc, ek_wide, by = c("nuts0_id", "year"), all.x = TRUE)

cattle_heads_ek <- acc[species %in% c("dairy_cattle", "non_dairy_cattle"),
                       .(cattle_tot_heads_ek = sum(heads, na.rm = TRUE)),
                       by = .(nuts0_id, year)]
acc <- merge(acc, cattle_heads_ek, by = c("nuts0_id", "year"), all.x = TRUE)

## LSU Harmonization Convention
## Active convention (FAOSTAT_EK): FAOSTAT EK ("Livestock Patterns") assigns a single
## regional LSU/head factor across all cattle (0.90 in EU-15 / Western Europe; 0.60 in
## Eastern Europe + MT; 0.10 for sheep and goats everywhere). Dividing FAOSTAT EK Cattle
## LSU by total GLE cattle heads (Cattle / cattle_tot_heads_ek) and applying that single
## consistent factor to both dairy_cattle and non_dairy_cattle conserves FAOSTAT EK total
## Cattle LSU identically and eliminates the negative/zero residuals caused by subtracting
## Eurostat's 1.00 dairy cow factor from FAOSTAT's 0.60 Eastern factor (e.g. BG/HR 2000).
##
## Documented alternative (Eurostat_LSU — Reg. (EC) 1200/2009 / (EU) 2018/1091): apply
## uniform EU-wide Eurostat coefficients to GLE heads:
##   dairy_cattle     = heads * consts[["LSU_dairy_cow_eurostat"]]  # 1.00 LSU/head
##   non_dairy_cattle = heads * non_dairy_lsu_eurostat               # ~0.55-0.70 from FSS ef_lsk_bovine (LSU/HD), fallback 0.65
##   sheep            = heads * consts[["LSU_sheep_eurostat"]]       # 0.10 LSU/head
##   goats            = heads * consts[["LSU_goat_eurostat"]]        # 0.10 LSU/head
## That alternative removes the 0.90 vs. 0.60 East/West step and weights dairy above calves/beef.
acc[, cattle_ek_lsu_per_head := fifelse(
  !is.na(cattle_tot_heads_ek) & cattle_tot_heads_ek > 0,
  Cattle / cattle_tot_heads_ek,
  NA_real_
)]
acc[, lsu := fcase(
  species %in% c("dairy_cattle", "non_dairy_cattle"), heads * cattle_ek_lsu_per_head,
  species == "sheep",                                 Sheep,
  species == "goats",                                 Goats
)]
acc[, `:=`(
  lsu_per_head = fifelse(!is.na(heads) & heads > 0, lsu / heads, NA_real_),
  Cattle = NULL, Sheep = NULL, Goats = NULL,
  cattle_tot_heads_ek = NULL, cattle_ek_lsu_per_head = NULL
)]

qcl_w <- dcast(qcl_avg, nuts0_id + Year_Target ~ Item, value.var = "Mean_Value")
setnames(qcl_w, "Year_Target", "year")
qcl_f <- dcast(qcl_avg, nuts0_id + Year_Target ~ Item, value.var = "Flag")
setnames(qcl_f, "Year_Target", "year")
f_item_cols <- setdiff(names(qcl_f), c("nuts0_id", "year"))
setnames(qcl_f, f_item_cols, paste0(f_item_cols, "__flag"))

acc <- merge(acc, qcl_w, by = c("nuts0_id", "year"), all.x = TRUE)
acc <- merge(acc, qcl_f, by = c("nuts0_id", "year"), all.x = TRUE)

cattle_tot_dt <- acc[species %in% c("dairy_cattle", "non_dairy_cattle"),
                     .(cattle_tot_heads = sum(heads, na.rm = TRUE)),
                     by = .(nuts0_id, year)]
acc <- merge(acc, cattle_tot_dt, by = c("nuts0_id", "year"), all.x = TRUE)

acc[, milk_t := fcase(
  species == "dairy_cattle",     `Raw milk of cattle`,
  species == "non_dairy_cattle", 0,
  species == "sheep",            `Raw milk of sheep`,
  species == "goats",            `Raw milk of goats`
)]
acc[, milk_flag := fcase(
  species == "dairy_cattle",     `Raw milk of cattle__flag`,
  species == "non_dairy_cattle", "fixed_zero",
  species == "sheep",            `Raw milk of sheep__flag`,
  species == "goats",            `Raw milk of goats__flag`
)]
acc[, meat_t := fcase(
  species %in% c("dairy_cattle", "non_dairy_cattle"),
    fifelse(cattle_tot_heads > 0,
            `Meat of cattle with the bone, fresh or chilled` * (heads / cattle_tot_heads),
            NA_real_),
  species == "sheep", `Meat of sheep, fresh or chilled`,
  species == "goats", `Meat of goat, fresh or chilled`
)]
acc[, meat_flag := fcase(
  species %in% c("dairy_cattle", "non_dairy_cattle"), `Meat of cattle with the bone, fresh or chilled__flag`,
  species == "sheep", `Meat of sheep, fresh or chilled__flag`,
  species == "goats", `Meat of goat, fresh or chilled__flag`
)]

qcl_drop <- grep("^(Raw milk|Meat of )|__flag$|^cattle_tot_heads$", names(acc), value = TRUE)
acc[, (qcl_drop) := NULL]

acc[, `:=`(
  milk_t_head                      = fifelse(!is.na(heads) & heads > 0, milk_t / heads, NA_real_),
  meat_t_head                      = fifelse(!is.na(heads) & heads > 0, meat_t / heads, NA_real_),
  ch4_enteric_t_head               = fifelse(!is.na(heads) & heads > 0, ch4_enteric_t / heads, NA_real_),
  ch4_manure_mgt_t_head            = fifelse(!is.na(heads) & heads > 0, ch4_manure_mgt_t / heads, NA_real_),
  n2o_manure_mgt_dir_t_head        = fifelse(!is.na(heads) & heads > 0, n2o_manure_mgt_direct_t / heads, NA_real_),
  n2o_manure_mgt_ind_t_head        = fifelse(!is.na(heads) & heads > 0, n2o_manure_mgt_indirect_t / heads, NA_real_),
  n2o_pasture_prp_dir_t_head       = fifelse(!is.na(heads) & heads > 0, n2o_pasture_prp_direct_t / heads, NA_real_),
  n2o_pasture_prp_ind_t_head       = fifelse(!is.na(heads) & heads > 0, n2o_pasture_prp_indirect_t / heads, NA_real_),
  n2o_manure_apl_dir_t_head        = fifelse(!is.na(heads) & heads > 0, n2o_manure_applied_direct_t / heads, NA_real_),
  n2o_manure_apl_ind_t_head        = fifelse(!is.na(heads) & heads > 0, n2o_manure_applied_indirect_t / heads, NA_real_),
  n_excreted_kg_head               = fifelse(!is.na(heads) & heads > 0, n_excreted_total_kg / heads, NA_real_),
  n_left_on_pasture_kg_head        = fifelse(!is.na(heads) & heads > 0, n_left_on_pasture_kg / heads, NA_real_),
  n_treated_mms_kg_head            = fifelse(!is.na(heads) & heads > 0, n_treated_mms_kg / heads, NA_real_),
  n_applied_soils_kg_head          = fifelse(!is.na(heads) & heads > 0, n_applied_soils_kg / heads, NA_real_),
  ch4_enteric_unfccc_t_head        = fifelse(!is.na(heads) & heads > 0 & !is.na(ch4_enteric_unfccc_t), ch4_enteric_unfccc_t / heads, NA_real_),
  ch4_manure_mgt_unfccc_t_head     = fifelse(!is.na(heads) & heads > 0 & !is.na(ch4_manure_mgt_unfccc_t), ch4_manure_mgt_unfccc_t / heads, NA_real_),
  n2o_manure_mgt_dir_unfccc_t_head = fifelse(!is.na(heads) & heads > 0 & !is.na(n2o_manure_mgt_direct_unfccc_t), n2o_manure_mgt_direct_unfccc_t / heads, NA_real_)
)]

setorder(acc, nuts0_id, year, species)
bad_lsu <- acc[!is.na(heads) & heads > 0 & (is.na(lsu) | lsu <= 0 | is.na(lsu_per_head) | lsu_per_head <= 0)]
if (nrow(bad_lsu) > 0L) {
  stop(sprintf("[prep_faostat_accounts] Non-positive/NA LSU despite positive heads for: %s",
               paste(sprintf("%s_%s_%s", bad_lsu$nuts0_id, bad_lsu$year, bad_lsu$species), collapse = ", ")))
}
cat_chk <- merge(
  acc[species %in% c("dairy_cattle", "non_dairy_cattle"), .(sum_cattle_lsu = sum(lsu, na.rm = TRUE)), by = .(nuts0_id, year)],
  ek_wide[, .(nuts0_id, year, ek_cattle_lsu = Cattle)],
  by = c("nuts0_id", "year"), all.x = TRUE
)
bad_ek <- cat_chk[!is.na(ek_cattle_lsu) & ek_cattle_lsu > 0 &
                    abs(sum_cattle_lsu - ek_cattle_lsu) / ek_cattle_lsu > 1e-6]
if (nrow(bad_ek) > 0L) {
  stop(sprintf("[prep_faostat_accounts] FAOSTAT EK cattle LSU conservation failed for: %s",
               paste(sprintf("%s_%s", bad_ek$nuts0_id, bad_ek$year), collapse = ", ")))
}

assert_contract(
  acc, "prep_faostat_accounts/out",
  req_cols = c("nuts0_id", "year", "year_window", "species", "heads", "lsu", "lsu_per_head",
               "milk_t", "meat_t", "ch4_enteric_t", "ch4_manure_mgt_t",
               "n2o_manure_mgt_total_t", "n2o_pasture_prp_total_t", "n2o_manure_applied_total_t",
               "n_excreted_total_kg"),
  key_cols = c("nuts0_id", "year", "species"),
  non_neg_cols = c("heads", "lsu")
)

meta <- list(
  created_utc    = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  averaging      = "centered_5yr_window",
  lsu_convention = "FAOSTAT_EK",
  year_windows   = lapply(year_windows, function(w) w$tag),
  zip_md5        = unname(tools::md5sum(c(gle_zip, emn_zip, ek_zip, qcl_zip))),
  zip_files      = basename(c(gle_zip, emn_zip, ek_zip, qcl_zip))
)

save_parquet_atomic(acc, faostat_accounts_pq_path)
write_output_sidecar(
  data_path    = faostat_accounts_pq_path,
  product_name = "faostat_national_accounts",
  run_id       = "raw_ingest_5yr_avg",
  domain       = "pasture",
  spatial_meta = list(
    unit_id        = "nuts0_id x year x species",
    lsu_convention = "FAOSTAT_EK",
    year_windows   = "2000=1998_2002; 2010=2008_2012; 2018=2016_2020"
  ),
  validation_summary = list(
    n_rows         = nrow(acc),
    n_countries    = uniqueN(acc$nuts0_id),
    lsu_convention = "FAOSTAT_EK",
    zip_files      = meta$zip_files,
    zip_md5        = meta$zip_md5
  )
)
message(sprintf("  [prep_faostat_accounts] Saved %d 5-yr centered (nuts0_id x year x species) rows across %d countries to %s",
                nrow(acc), uniqueN(acc$nuts0_id), faostat_accounts_pq_path))
