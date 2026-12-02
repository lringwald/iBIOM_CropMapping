# iBIOM CropMapping & Pasture-Livestock Downscaling System

**Title: Downscaled EU-27 + UK Cropland, Pasture & Ruminant Livestock Maps at 1 km (`EPSG:3035`)**

## Abstract
Agricultural land use and management have profound impacts on soils, biodiversity, air quality, and greenhouse gas balances. This repository integrates two harmonized R pipelines sharing canonical LAMASUS 100 m Land Use and Management (`LUM`) inputs, single-source-of-truth lookup dictionaries (`codes/support/dictionaries/`), atomic I/O contracts (`codes/support/fun_contracts.R`), and the vendored `external/cascade-core` solver engine (`cascadecore::downscale()` and `cascadecore::fienberg()`):

1. **Cropland Distribution Downscaling (`main.R`, `codes/01`–`16`)**: Downscales national FAO/GLOBIOM crop area, production, and AQUASTAT irrigation targets to the 1 km EEA grid (`grid_id`, `EPSG:3035`) across rainfed management intensity classes (`M1.rf`–`M5.rf`) and irrigated management (`M5.ir`), carrying yield, N fertilizer, irrigation water, topsoil SOC stock, and SOC change.
2. **Pasture & Ruminant Livestock Disaggregation (`main_pasture.R`, `codes/pasture/p00`–`p16`)**: Pairs `LUM` classes `15`–`25` with EPIC-IIASA Grassland parameters, solves species shares (`dairy_cattle`, `non_dairy_cattle`, `sheep`, `goats`) via 2D IPF (`cascadecore::fienberg()`), reconciles FAOSTAT milk/meat/emissions accounts, and computes pasture soil GHG fluxes without species double counting (see [`README_pasture.md`](README_pasture.md)).

See [`docs/rename_manifest.csv`](docs/rename_manifest.csv) for the full crosswalk of harmonized script names, `snake_case` columns, dictionaries, and standardized output file contracts.

---

## 1. Cropland Results Overview

Full-run EU-27 + UK figures (written to `images/` during full runs by `codes/16_run_report.R`):

![EU overview of the downscaled crop map](images/results_00_eu_overview.png)
![Irrigation water and soil carbon](images/results_09_eu_water_soil_carbon.png)
![Regional Crop Area Targets](images/target_maps_area_facetted.png)
![Regional Crop Production Targets](images/target_maps_prod_facetted.png)
![Target fulfilment](images/results_01_target_fulfilment.png)
![Irrigation target fulfilment](images/results_07_map_irrigation_fulfilment.png)
![Yield shifter](images/results_08_map_yield_shifter.png)

---

## 2. Repository Structure & Workflow

Copy [`user_config_TEMPLATE.R`](user_config_TEMPLATE.R) to `user_config.R` (never commit `user_config.R`) and run either pipeline standalone or both together via `entrypoint.sh` / WKUBE:

```text
├── main.R                            Cropland downscaling pipeline orchestrator (01-16)
├── main_pasture.R                    Pasture & livestock downscaling orchestrator (p02-p16)
├── entrypoint.sh & wkube.py          Unified CLI / WKUBE container routing (trial | pasture | cropland | all | check)
├── config/knobs.json                 Single knob registry -> generated config & docs/routine_config.schema.json
├── external/cascade-core/            Vendored C++/R solver package (cascadecore::downscale, fienberg)
├── docs/rename_manifest.csv          Harmonized script, column, config & file naming crosswalk
└── codes/
    ├── 01_settings.R                 Centralized path, dictionary & variable registry
    ├── 02_prepare_inputs.R           Conditional preparation via codes/support/prep_*.R
    ├── 03_load_shared_inputs.R       Loads country_grid, snapped EPIC points, SimU polygons
    ├── 04_initialize_country.R       Resolves country/year rasters, EEA grid & authoritative dictionaries
    ├── 05_prepare_startmap.R         Aggregates 100 m LUM cropland (2001-2005) onto 1 km grid_id cells
    ├── 06_prepare_priors.R           Extracts CAPRI suitability priors via dictionaries/storm_prior_bands.csv
    ├── 07_load_epic.R                Maps EPIC + legacy GLOBIOM yields and per-ha variables + proxy crosswalk
    ├── 08_prepare_targets.R          Prepares national FAO/GLOBIOM area, production & AQUASTAT irrigation targets
    ├── 09_area_matching.R            Constrained spatial allocation via cascadecore::downscale() + KL diagnostic
    ├── 10_irri_matching.R            Binned irrigation likelihood placement (Bonn irrigated-area layer)
    ├── 11_production_matching.R      Yield shifter reconciliation + area balance & monotonicity checks
    ├── 12_country_outputs.R          In-memory 100 m summary + opt-in per-country GPKG / 1 km / 100 m exports
    ├── 13_summarise.R                EU-wide single-band & 4-level semantic hierarchy COGs + 3 canonical Parquets
    ├── 14_plot_results.R             Target fulfilment plots (output/<tag>/plot/cropland_target_comparison.png)
    ├── 15_aggregate_simu_lu.R        Pure-R SimU & GLOBIOM LU boundary aggregation (no gdxrrw)
    ├── 16_run_report.R               Markdown & non-self-contained HTML report with KL & COG verification
    ├── pasture/                      p00_check_env.R .. p16_run_report.R (pasture & ruminant livestock module)
    └── support/
        ├── fun_contracts.R           Shared atomic I/O, hydration guards, COG/Parquet/sidecar & adapters
        ├── fun_pasture_contracts.R   Pasture 2D IPF solver wrapper & reference constant/GWP helpers
        ├── dictionaries/             11 authoritative CSV dictionaries & crosswalks
        └── prep_*.R                  Standalone raw-to-prepared processors (lowercase snake_case)
```

### Prepared Cropland Support Scripts (`codes/02_prepare_inputs.R`)
To force re-generation of any prepared input, list its step name in `FORCE_PREP`:

| Step (`FORCE_PREP`) | Support Script | Output |
| :--- | :--- | :--- |
| `country_grid` | `codes/support/prep_country_grid.R` | `output/country_grid.rds` |
| `epic_map` | `codes/support/prep_epic_map.R` | `EPIC/MAP/EUEPIC_SimUID_1k_updt.rds` |
| `simu_cr_lu_map` | `codes/support/prep_simu_cr_lu_map.R` | `mappings/SimU_CR_LU_map.rds` |
| `epic_yields` | `codes/support/prep_epic_yields.R` | `EPIC/EPIC_yields.rds` |
| `epic_vars` | `codes/support/prep_epic_vars.R` | `EPIC/EPIC_vars.rds` |
| `globiom_old_crops` | `codes/support/prep_globiom_old_crops.R` | `EPIC/cropyieldsOLD_GLOBIOM.rds`, `EPIC/cropvarsOLD_GLOBIOM.rds` (needs `GAMS_PATH`) |
| `globiom_targets` | `codes/support/prep_globiom_targets.R` | `targets/croptargets_GLOBIOM.rds` (only when `GLOBIOM_targets = TRUE`) |

---

## 3. Canonical Cropland Output Contracts (`output/<RESULT_TAG>/`)

By default (`OUTPUT_RESOLUTION = "1km"`, `KEEP_INTERMEDIATES = "0"`), final outputs retain only unified EU-wide single-band & hierarchy COGs, Parquet tables, and summaries/reports (per-country `.rds`, `country_res/` intermediates, and duplicate `.rds` bundles are pruned automatically after reporting unless `KEEP_INTERMEDIATES=1` or `SKIP_EXISTING=1`; per-country `.gpkg`, 1 km multiband COGs, and 100 m Parquets/COGs are opt-in via `EXPORT_COUNTRY_*` / `EXPORT_CROPLAND_100M_PER_CROP` / `OUTPUT_RESOLUTION`).

All internal tables use lowercase `snake_case` columns (`grid_id`, `x_laea_m`, `y_laea_m`, `nuts0_id`, `nuts_id`, `simu_id`, `crop_code`, `mgmt_class`, `year`, `area_km2`, `area_ha = area_km2 * 100`, `yield_t_ha`, `n_fert_kg_ha`, `irri_water_mm`, `soc_t_c_ha`, `soc_flux_t_c_ha_yr`):

* `output/<tag>/cropland_layer_catalogue.csv`: Distributable indicator catalogue and band metadata.
* `output/<tag>/raster_res/1km/` (each with 9-group `.json` sidecar):
  * `<tag>_cropland_<layer>_europe_1km_<year>.tif`: 6 single-band `EPSG:3035` `FLT4S` COGs (`layer` in `area_ha`, `yield_t_ha`, `n_fert_kg_ha`, `irri_water_mm`, `soc_t_c_ha`, `soc_flux_t_c_ha_yr`).
  * `<tag>_cropland_area_ha_hierarchy_europe_1km_<year>.tif` & `<tag>_cropland_production_t_hierarchy_europe_1km_<year>.tif`: 4-level semantic dual-hierarchy COGs (`Cropland` -> `mgmt_class` -> `crop_code` -> `mgmt_class x crop_code`).
  * `<tag>_cropland_<layer>_by_crop_europe_1km_<year>.tif`: Per-crop EU intensive indicator COGs (`yield_t_ha`, `n_fert_kg_ha`, `irri_water_mm`, `soc_t_c_ha`, `soc_flux_t_c_ha_yr`).
* `output/<tag>/aggregated/`: Canonical EU Parquets (`<tag>_cropland_{alloc,crop_summary,irri_summary}.parquet` + `.json` sidecars).
* `output/<tag>/simu_res/`: Simulation Unit (`SimU`) & GLOBIOM boundary Parquets (`<tag>_cropland_simu_summary.parquet` and `<tag>_cropland_globiom_lu.parquet` + `.json` sidecars; preserves upstream `M3.rf -> HI` per `lum_crop_classes.csv`).
* `output/<tag>/report/` & `output/<tag>/plot/`: CSV/benchmark tables, `fig/*.png`, `cropland_target_comparison.png`, `<tag>_cropland_run_report.md`, and `<tag>_cropland_run_report.html`.
* `output/<tag>/cropland_run_manifest.json` (+ `entrypoint_manifest.json`; `.rds` also written when `KEEP_INTERMEDIATES=1` or `SKIP_EXISTING=1`).

---

## 4. Per-Ha Variables, Soil Crosswalk & Upstream Fixes

* **Scaled variables (`scale_vars`):** `n_fert_kg_ha`, `irri_water_mm`, and `soc_flux_t_c_ha_yr` scale uniformly by the per-crop production shifter `adj_factor`, while topsoil organic C stock `soc_t_c_ha` remains unscaled.
* **Soil crosswalk (`codes/support/dictionaries/crop_crosswalk_epic.csv`):** Crops outside 1 km EPIC simulations inherit `soc_t_c_ha` and `soc_flux_t_c_ha_yr` from their closest EPIC proxy in the same cell and management class (`Srgh/Mill/SugC <- Corn`, `BeaD/ChkP/Gnut <- Soya`, `Cott <- Sunf`, `Cass/SwPo <- Pota`).
* **Unified WKUBE execution:** Configure `TASK` in `{trial, pasture, cropland, all, check}` (plus `TRIAL=1` for fast `AT,NL,ES` 2018 checks on any task) via `bash entrypoint.sh` or `wkube.py`.

---

## 5. Verification Tests

Run the full 4-suite offline unit, spatial, and end-to-end contract test harness from the repository root:

```bash
Rscript tests/run_all_tests.R
```
