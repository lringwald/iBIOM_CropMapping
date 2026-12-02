# Pasture & Ruminant Livestock Disaggregation Module (`main_pasture.R`)

Self-contained, non-GLOBIOM spatial downscaling pipeline for European pasture productivity, ruminant livestock populations, milk/meat production, nitrogen flows, and livestock + pasture soil GHG emissions at **1 km EEA resolution (`EPSG:3035`, `grid_id`)** and **EPIC Simulation Unit (`simu_id`)** level.

---

## 1. Architecture Overview

The module shares the LAMASUS 100 m Land Use and Management (`LUM`) raster, 1 km EEA master grid mapping, and checked-in dictionaries (`codes/support/dictionaries/`) with the cropland pipeline (`main.R`), while replacing GLOBIOM targets and feed coefficients with 5-year centered national accounting (`2000` -> `1998–2002`, `2010` -> `2008–2012`, `2018` -> `2016–2020`) from **FAOSTAT (`QCL`, `GLE`, `EMN`, `EK`)** (`faostat_livestock_avg_<window>.{rds,csv,parquet}` matching `faostat_avg_1998_2002`, plus `faostat_national_accounts.{parquet,rds}`) and spatial priors from **Eurostat (`ef_lsk_bovine`, `ef_lsk_sheep`, `ef_lsk_goats`, `agr_r_milkpr`)** plus an external EW-MFA benchmark (`env_ac_mfa`).

All inputs resolve across multi-root paths without hardcoded machine paths: `LUM` rasters resolve across `/mnt/wdrv/iBIOM_Explorer/Land_use_and_management` (WKUBE), `~/accelerator/mnt/ibiom/iBIOM_Explorer/Land_use_and_management` (`accli mount start ibiom`), and local `input/LUM_data/`; non-LUM inputs resolve across local `input/` and `SHARED_INPUT_DIR` (`/mnt/wdrv/Data/preprocessed_data/iBIOM_CropMapping_input`). See [`SOURCES.md`](SOURCES.md) and [`PIPELINE_LINEAGE.md`](PIPELINE_LINEAGE.md).

### Four Ruminant Species & Grassland LUM Classes (`codes/support/dictionaries/lum_grass_classes.csv`)

Species: `dairy_cattle`, `non_dairy_cattle`, `sheep`, `goats`. The pipeline filters `LUM` rasters strictly to `lum_grass_map <- 15:25` (excluding `26`, unmanaged grassland, and arable temporary leys in `2001:2005`): `15`–`18` and `23`–`25` (`direct_pasture`), and `19`–`22` (`mown_grassland`), allowing synthetic mineral N only on `15`–`22`. The 1 km master spatial mapping (`ibiom_master_spatial_mapping_1km.parquet`) is built via `codes/support/prep_master_spatial_mapping.R` from the region-consistent `2026-11-27c` upstream mapping (keeping `NUTS0`/`NUTS2`/`NUTS3` strict to level-3 NUTS polygons and non-EU border buffers free of cross-border country leaks).

---

## 2. Mathematical Methodology

1. **Pasture Area & Forage Biomass (`p05`, `p07`):** 100 m LUM pixels in `15:25` are mapped to 1 km `grid_id` (`x_laea_m`, `y_laea_m` in `EPSG:3035`) and joined by `(simu_id, lum_class)` to EPIC-IIASA Grassland yields (`forage_dm_t = area_ha * yldf_t_dm_ha`). Missing `(simu_id, lum_class)` records fall back cleanly to country or EU `lum_class` means and are logged in `fallbacks_log.csv`.
2. **Endogenous Grazing Feed Coefficient & 2D IPF (`p09`):** By default (`GAMMA_LEVEL = "nuts0"`), $\gamma_c = \sum B_{i,m} / \text{LSU}_c$ serves strictly as a national spatial carrying-capacity proxy estimating how many ruminant LSU a pixel can sustain proportionally to EPIC pasture forage (`lsu_total = forage_dm_t / gamma_c`) — rather than a comprehensive physiological feed-requirement parameter (non-pasture maize silage, arable fodder/temporary leys, concentrates, and imported feed are implicitly absorbed nationally). Because `LUM 15–25` stays strictly on permanent managed grassland, arable-ley/silage-dominated systems with very small permanent-pasture footprints (notably Finland in Accelerator `ibiom_LUM`) exhibit correspondingly low endogenous `gamma_c` and high per-hectare `lsu_ha` on those permanent-pasture pixels. Setting `GAMMA_LEVEL = "nuts2"` enables optional **Part A** (`gamma_r` calibrated per `NUTS2` using Eurostat FSS harmonized to `FAOSTAT_EK` via `nuts2_legacy_to_2016_crosswalk.csv`, clamped to `[0.25, 4.0] x gamma_c`, minimum `1e-4` forage share with `nuts0` fallback for unmatched/tiny-sliver regions, and renormalized to exact national FAOSTAT totals; exported to `nuts2_gamma_summary.{csv,parquet}`); **Part B** remains shelved in [`docs/future_dev_subnational_feed_balance.md`](docs/future_dev_subnational_feed_balance.md). Cell-class totals are disaggregated across species via `cascadecore::fienberg()` (`solve_ipf_2d`, `tol.margin = 1e-9`, `rel_tol` <= `1e-4` check) seeded by Eurostat NUTS2 livestock shares (`USE_EUROSTAT_PRIORS = TRUE`).
3. **Milk & Carcass Meat (`p10`):** Disaggregated per head and modulated for `dairy_cattle` across `nuts2_id` using Eurostat `agr_r_milkpr / ef_lsk_bovine`, reconciled 100% to FAOSTAT `QCL`.
4. **Livestock & Pasture Soil GHG Budget (`p11`):** Livestock `ch4` and `n2o` (`ch4_enteric_t`, `ch4_manure_mgt_t`, `n2o_manure_mgt_total_t`, `n2o_pasture_prp_total_t`, `n2o_manure_applied_total_t`) come per head from FAOSTAT `GLE`/`EMN`. Land-level `co2_soc_t = -docpd_t_c_ha_yr * area_ha * 44/12` and synthetic mineral `n2o_synth_fert_total_t` (`LUM 15`–`22` residual N above organic `fco_kg_c_ha / 12`) are evaluated strictly **once per `(grid_id, lum_class)`** before joining livestock totals (`1:1`).

---

## 3. Referenced Constants (`codes/support/dictionaries/pasture_reference_constants.csv`)

Stoichiometric `C_to_CO2` (`44/12`), `N2O_N_to_N2O` (`44/28`), IPCC 100-yr GWPs (`AR6: 27/273`, `AR5: 28/265`, `AR4: 25/298`), IPCC 2019 Tier 1 N2O emission/volatilization/leaching factors (`EF1 = 0.010`, `Frac_GASF = 0.11`, `EF4 = 0.010`, `Frac_LEACH = 0.24`, `EF5 = 0.011`), `manure_CN_ratio_default = 12.0`, and `mfa_15pct_moisture_to_dm = 0.85`.

---

## 4. Configuration & Execution

1. Copy [`user_config_TEMPLATE.R`](user_config_TEMPLATE.R) to `user_config.R`.
2. Verify dependencies, GDAL drivers (`GPKG`, `COG`, `arrow`), and resolved paths:
   ```bash
   Rscript codes/pasture/p00_check_env.R
   ```
3. Run standalone (`Rscript main_pasture.R`) or via unified WKUBE entrypoint:
   ```bash
   TASK=trial bash entrypoint.sh              # AT, NL, ES 2018
   TASK=pasture YEARS=2018 bash entrypoint.sh
   TASK=all TRIAL=1 bash entrypoint.sh      # Both pasture + cropland trial
   ```
4. Regenerate plots/reports standalone after a completed run:
   ```bash
   Rscript codes/pasture/p14_plot_results.R
   Rscript codes/pasture/p16_run_report.R
   ```

---

## 5. Output Directory Layout (`output/<PASTURE_RESULT_TAG>/`)

By default (`OUTPUT_RESOLUTION = "1km"`, `KEEP_INTERMEDIATES = "0"`), final outputs retain only unified EU-wide single-band COGs, Parquet tables, and summaries/reports (per-country intermediates and duplicate `.rds` bundles are pruned automatically after reporting unless `KEEP_INTERMEDIATES=1`):

* `output/<tag>/pasture_band_catalogue.csv`: Distributable 28-band metadata legend (`snake_case` band names with symmetric `*_lsu` and `*_heads` species layers, `FLT4S`, `NAflag = -9999`).
* `output/<tag>/raster_res/1km/` (each with 9-group `.json` sidecar):
  * `<tag>_pasture_<band>_europe_1km_<year>.tif`: 28 single-band `EPSG:3035` `FLT4S` COGs.
  * `<tag>_livestock_{lsu,heads}_hierarchy_europe_1km_<year>.tif`: 4-level dual-hierarchy COGs (`livestock_total_{lsu,heads}` -> species -> semantic `system_label` [`pasture_vhi`..`seminatural_grass`] -> system x species).
* `output/<tag>/aggregated/`: 7 canonical EU Parquets (`<tag>_pasture_*.parquet`, including `system_label` on `lum_all` & `species_alloc`) + `.json` sidecars.
* `output/<tag>/simu_res/`: `<tag>_pasture_simu_{lum,total}.parquet` & `<tag>_pasture_globiom_simu.parquet` + `.json` sidecars.
* `output/<tag>/report/`: `pasture_performance_summary.rds`, benchmark CSV/Parquet tables, `fig/*.png`, `<tag>_pasture_run_report.md`, and `<tag>_pasture_run_report.html`.
* `output/<tag>/pasture_run_manifest.json` (+ `entrypoint_manifest.json`; `.rds` also written when `KEEP_INTERMEDIATES=1` or `SKIP_EXISTING=1`).

---

## 6. IIASA Accelerator WKUBE Routine (`ibiom`)

1. Rebuild generated knobs/schema and `.build_id`:
   ```bash
   Rscript tools/gen_config.R
   sh tools/build_id.sh . > .build_id
   ```
2. Stage canonical inputs and raw archives onto `/mnt/wdrv`:
   ```bash
   accli mount start ibiom
   bash tools/stage_wkube_inputs.sh
   ```
3. Dispatch via [`wkube.py`](wkube.py) (`check`, `trial`, `trial_nuts2`, `pasture`, `pasture_2000_nuts2`, `pasture_2010_nuts2`, `pasture_2018_nuts2`, `pasture_all_years`, `cropland`, `cropland_2018`, `all_2000`, `all_2010`, `all_2018`).
