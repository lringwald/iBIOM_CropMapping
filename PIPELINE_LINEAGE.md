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
