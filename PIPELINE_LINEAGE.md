# Pipeline Lineage (`PIPELINE_LINEAGE.md`)

Provenance and control-flow lineage for `iBIOM_CropMapping` (unified Cropland & Pasture-Livestock downscaling repository). See [`docs/rename_manifest.csv`](docs/rename_manifest.csv) for all harmonized identifiers and [`SOURCES.md`](SOURCES.md) for raw dataset provenance.

---

## 1. Shared Control-Flow DAG

```text
  codes/support/fun_contracts.R     Atomic I/O, hydration checks, COG (FLT4S, NA=-9999), Parquet, 9-group JSON
         │                          sidecars, boundary adapters, non-self-contained HTML rendering, cascade-core loader
         ▼
  codes/01_settings.R               Multi-root path resolution, 11 dictionaries (codes/support/dictionaries/*.csv)
         │
         ├──▶ [Cropland: main.R]
         │      02_prepare_inputs.R -> 03_load_shared_inputs.R -> per (nuts0_id x year):
         │      04 (init) -> 05 (LUM startmap) -> 06 (Storm priors) -> 07 (EPIC/GLOBIOM + crosswalk)
         │      -> 08 (targets) -> 09 (cascadecore::downscale + KL) -> 10 (Bonn irri)
         │      -> 11 (yield shifter + checks) -> 12 (FLT4S COG + GPKG + Parquet + COG-vs-table <= 1e-4)
         │      -> 13 (explicit aggregation + 3 Parquets) -> 14 (plots) -> 15 (SimU & GLOBIOM LU) -> 16 (report)
         │
         └──▶ [Pasture & Livestock: main_pasture.R]
                p00_check_env.R -> p02_prepare_pasture_inputs.R -> p03_load_shared_pasture.R -> per (nuts0_id x year):
                p04 (init) -> p05 (LUM 15..25) -> p07 (EPIC Grass) -> p09 (gamma_c + cascadecore::fienberg + KL)
                -> p10 (milk/meat) -> p11 (GLE/EMN livestock + land CO2_SOC / N2O) -> p12 (24-band COG + GPKG + Parquet)
                -> p13 (explicit aggregation + 6 Parquets) -> p15 (SimU agg) -> p13b (5 external benchmarks)
                -> p14 (plots) -> pasture_run_manifest.{rds,json} -> p16 (non-self-contained report)
```

---

## 2. Pre-Refactor Baseline Reference (`52b4e23`, Pasture Trial `AT/NL/ES 2018`, Hosted `ibiom_LUM_europe_100m_2018.tif`)

Recorded pre-harmonization baseline totals (`output/pasture_v1/report/country_summary.csv` at commit `52b4e23`, used to verify strict numerical & CRS invariance across the `snake_case` refactor):

| `nuts0_id` | `year` | `pasture_area_ha` | `forage_dm_t` | `lsu_total` | `ghg_livestock_co2e_t` | `ghg_pasture_soil_co2e_t` | `ghg_total_co2e_t` |
| :--- | :---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `AT` | `2018` | `969,673` | `2,898,335.88` | `1,771,317.0` | `5,533,154.1` | `-780,746.07` | `4,752,408.03` |
| `ES` | `2018` | `5,577,821` | `9,756,998.23` | `7,721,263.0` | `22,085,232.9` | `-3,970,706.40` | `18,114,526.50` |
| `NL` | `2018` | `730,948` | `4,875,803.44` | `3,447,100.0` | `12,014,912.7` | `-795,162.55` | `11,219,750.15` |

---

## 3. Canonical Artifact Registry (`codes/support/dictionaries/`)

* `country_nuts0_lookup.csv` (`32` countries, `in_eu28_lum`)
* `crop_lookup.csv` (`20` canonical crop codes + `OthAgr`)
* `crop_crosswalk_epic.csv` (`9` EPIC proxy mappings)
* `aquastat_crop_crosswalk.csv` (`38` direct + aggregate AQUASTAT items)
* `lum_crop_classes.csv` (`M1.rf`..`M5.rf`, `M5.ir`, `OthAgr` incl. `M3.rf -> HI`)
* `storm_prior_bands.csv` (`26` CAPRI prior band indices)
* `cropland_layer_catalogue.csv` (`6` cropland raster layers, `FLT4S`, `NAflag = -9999`)
* `lum_grass_classes.csv` (`12` grassland LUM classes `15`..`26`)
* `pasture_band_catalogue.csv` (`24` canonical `snake_case` pasture COG bands, `FLT4S`, `NAflag = -9999`)
* `pasture_reference_constants.csv` (`18` IPCC / stoichiometry constants)
* `nuts2_2021_to_2016_crosswalk.csv` (`12` NUTS 2021 -> 2016 mappings)

---

## 4. Traced Unified Spatial Mapping & Shared-Drive Trial Run (`b009b01`, `2026-11-21`)

Executed via `TASK=trial bash entrypoint.sh` (`2026-11-21T12:29:26Z` to `2026-11-21T12:34:09Z`, Build ID `0bed0435a2e2`, `cascadecore` `0.1.0` vendored at `external/cascade-core`) after staging the unified master mappings and prepared non-LUM inputs onto the mounted `ibiom` Accelerator drive (`/Users/leopoldringwald/accelerator/mnt/ibiom/Data/preprocessed_data/iBIOM_CropMapping_input`).

### 4.1 Effective Inputs & Spatial Crosswalks Traced

| Stage / Role | Component | Effective Source Traced | Match / Status |
| :--- | :--- | :--- | :--- |
| LUM 100 m Start Raster | Hosted BigTIFF COG (`2018`) | `/Users/leopoldringwald/accelerator/mnt/ibiom/iBIOM_Explorer/Land_use_and_management/2018/ibiom_LUM_europe_100m_2018.tif` | Matches WKUBE `/mnt/wdrv/iBIOM_Explorer/Land_use_and_management` |
| Unified 1 km Grid Mapping | Master spatial table (`6,387,095` cells) | `input/mappings/ibiom_master_spatial_mapping_1km.parquet` (`MD5 552b59d7dafe88879dde37ce97754907`; staged copy `223M` on `SHARED_INPUT_DIR`) | Unified (`use_unified_spatial_map = TRUE`) |
| 1 km x GLOBIOM Crosswalk | Fractional 5-arcmin `globiom_simu_id` map | `input/mappings/ibiom_master_xwalk_1km_globiom.parquet` (`169M`; staged onto `SHARED_INPUT_DIR`) | Used in `p15_aggregate_simu_lu.R` (`2,595` rows) |
| EPIC Grassland Params | Prepared `LUM15..26` biophysical table | `input/EPIC/EPIC_grass_params.parquet` (`MD5 b5fa68c78c69c3c3d3bfa9e44de9fb6e`; staged onto `SHARED_INPUT_DIR`) | Synced |
| FAOSTAT & Eurostat Priors | National livestock accounts & NUTS2 priors | `input/targets/pasture/{faostat_national_accounts,eurostat_priors_*}.parquet` (staged onto `SHARED_INPUT_DIR`) | `100%` NUTS2 prior coverage |

### 4.2 Traced Conservation Totals (`output/pasture_v1/report/country_summary.csv`)

Across `65` ledger rows in `output/pasture_v1/report/conservation_ledger.csv`, the maximum absolute relative deviation is `9.92e-14`, and all `20` extensive `FLT4S` COG bands (`1km`) match `cell_summary` within `1.30e-09`:

| `nuts0_id` | `year` | `pasture_area_ha` | `forage_dm_t` | `lsu_total` | `ghg_livestock_co2e_t` | `ghg_pasture_soil_co2e_t` | `ghg_total_co2e_t` | `ipf_iterations` | `cog_vs_tbl` |
| :--- | :---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `AT` | `2018` | `975,858` | `2,905,335.29` | `1,771,317.0` | `5,533,154.10` | `-796,546.25` | `4,736,607.85` | `23` | `6.26e-10` |
| `ES` | `2018` | `5,597,638` | `9,803,184.48` | `7,721,263.0` | `22,085,232.90` | `-4,000,297.68` | `18,084,935.22` | `31` | `6.10e-10` |
| `NL` | `2018` | `733,296` | `4,896,263.76` | `3,447,100.0` | `12,014,912.70` | `-799,527.23` | `11,215,385.47` | `51` | `1.30e-09` |

### 4.3 Refreshed Output Artifacts (`output/pasture_v1/`)

* **Country Atomic Bundles:** `pasture_{AT,ES,NL}_2018_pasture_v1.rds`
* **Country Spatial Outputs (`1km` + 9-group JSON sidecars):** `country_res/pasture_v1_pasture_1km_{AT,ES,NL}_2018.{tif,gpkg,parquet}` (+ `.json`)
* **EU Aggregated Bundle & Parquets:** `aggregated/pasture_v1_pasture_aggregated.rds`, `pasture_v1_pasture_{cell_all,lum_all,species_alloc,country_summary,nuts2_summary,species_summary}.parquet` (+ `.json`)
* **EPIC & GLOBIOM SimU Aggregations:** `simu_res/pasture_v1_pasture_simu_res.rds`, `pasture_v1_pasture_{simu_lum,simu_total,globiom_simu}.parquet` (+ `.json`)
* **Benchmarks, Manifests & Report:** `pasture_run_manifest.{rds,json}`, `entrypoint_manifest.json`, `report/pasture_v1_pasture_run_report.{html,md}`, `report/{country_summary,species_targets_fulfilment,conservation_ledger,fallbacks_log}.csv`, `report/performance_*.{csv,parquet}` (`pasture_performance_summary.rds`, `pasture_report_objects.rds`)

---

## 5. Traced 5-Year Centered FAOSTAT Reference Run (`b009b01`, `2026-11-22`)

Executed via `TASK=trial bash entrypoint.sh` (`2026-11-22T09:32:04Z` to `2026-11-22T09:36:53Z`, Build ID `bd6843944ea5`, `cascadecore` `0.1.0` vendored at `external/cascade-core`) after switching [`codes/support/prep_faostat_accounts.R`](codes/support/prep_faostat_accounts.R) to 5-year centered FAOSTAT averaging (`2000` -> `1998–2002`, `2010` -> `2008–2012`, `2018` -> `2016–2020`) matching cropland `faostat_avg_1998_2002.{rds,csv}` (`MD5 4e1bab52d5058ed856ce8eb6b16785f3` on `faostat_national_accounts.parquet`).

### 5.1 Reference Files Written & Staged

* `input/targets/pasture/faostat_livestock_avg_{1998_2002,2008_2012,2016_2020}.{rds,csv,parquet}` (`2,072` rows each across `27` EU-27+UK countries excluding `CY`, domains `EK`, `EMN`, `GLE`, `QCL`, + `.parquet.json` sidecars)
* `input/targets/pasture/faostat_livestock_{2000,2010,2018}.{rds,csv}` single-year snapshots
* `input/targets/pasture/faostat_national_accounts.{parquet,rds}` (`324` rows = `27` countries × `3` target years × `4` species, carrying `year_window`), staged onto `/Users/leopoldringwald/accelerator/mnt/ibiom/Data/preprocessed_data/iBIOM_CropMapping_input/targets/pasture/`

### 5.2 Traced Conservation Totals (`output/pasture_v1/report/country_summary.csv`, `2016–2020` 5-Year Means)

Across all `65` checks in `output/pasture_v1/report/conservation_ledger.csv`, the maximum absolute relative deviation is `8.06e-14`, and COG-vs-table deviations remain `<= 9.38e-10`:

| `nuts0_id` | `year` (`window`) | `pasture_area_ha` | `forage_dm_t` | `lsu_total` | `ghg_livestock_co2e_t` | `ghg_pasture_soil_co2e_t` | `ghg_total_co2e_t` | `ipf_iterations` | `cog_vs_tbl` |
| :--- | :---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `AT` | `2018` (`2016–2020`) | `975,858` | `2,905,335.29` | `1,768,177.1` | `5,521,637.34` | `-796,546.25` | `4,725,091.09` | `160` | `5.30e-10` |
| `ES` | `2018` (`2016–2020`) | `5,597,638` | `9,803,184.48` | `7,703,009.2` | `21,982,908.00` | `-4,000,297.68` | `17,982,610.32` | `43` | `6.10e-10` |
| `NL` | `2018` (`2016–2020`) | `733,296` | `4,896,263.76` | `3,630,934.0` | `12,655,814.34` | `-799,527.23` | `11,856,287.11` | `38` | `9.38e-10` |
