# Data Source Cards (`SOURCES.md`)

Provenance registry for all raw exogenous datasets shared across `iBIOM_CropMapping`. Raw files reside read-only under `input/` or `SHARED_INPUT_DIR`.

---

## 1. LAMASUS / iBIOM 100 m Land Use and Management (LUM) Rasters

| Field | Value |
| :--- | :--- |
| **Name / Provider** | LAMASUS Land Use and Management (LUM) 100 m Geodatabase — `ibiom_LUM_europe_100m_<year>.tif` v1.0.0 (`DOI: 10.5281/zenodo.21787459`, IIASA / LAMASUS Horizon Europe) |
| **Access / Origin** | **Primary (IIASA Accelerator `ibiom` storage):** `iBIOM_Explorer/Land_use_and_management/<year>/ibiom_LUM_europe_100m_<year>.tif` (`/mnt/wdrv/...` in WKUBE; `~/accelerator/mnt/ibiom/...` via `accli mount start ibiom`).<br>**Local fallback:** `input/LUM_data/LUM_<year>.tif`. |
| **Coverage** | Europe (`[-55.5, 24.5, 61.0, 72.1]`, `EPSG:3035` extent `[918900, 916700, 6552100, 5440900]`); snapshots `2000`, `2010`, `2018`; 100 m pixel (`1 ha = 0.01 km2`) |
| **CRS & Format** | ETRS89-extended / LAEA Europe (`EPSG:3035`); BigTIFF Cloud-Optimized GeoTIFF (`II+`, `0x49 0x49 0x2b 0x00`) |
| **Definitions** | Categorical land-use/management classes: pasture/grassland `15..25` (`G1..G11`), unmanaged grassland `26` (`G12`), arable energy levels `2001..2005` (`A1..A5`), permanent crops `3001..3005` (`P1..P5`), heterogeneous grassland `4012..4013` (`C1/C2`), leftover grassland `40000`. |
| **Files** | Hosted COGs (`iBIOM_Explorer/Land_use_and_management/`): `ibiom_LUM_europe_100m_{2000,2010,2018}.tif` (`189M` / `192M` / `192M`), plus `.yaml` and `.qml`; local fallback `input/LUM_data/LUM_{2000,2010,2018}.tif` (`99M`–`101M`) & `LUMClasses.xlsx`. |

---

## 2. EPIC-IIASA Grassland Forage Yield, Soil Externalities & Reference Tables

| Field | Value |
| :--- | :--- |
| **Name / Provider** | EPIC-IIASA Grassland Simulations for LAMASUS (IIASA, Juraj Balkovic et al.) |
| **Access / Origin** | Staged under `input/EPIC/Grassland/` (processed standalone via [`codes/support/prep_epic_grass.R`](codes/support/prep_epic_grass.R) into canonical Apache Parquet + `.json` sidecars) |
| **Coverage** | `352,845` EU Simulation Units (`simu_id`); `12` grassland LUM classes (`15`..`26`, `4,234,140` rows) + `REF` scenario + `GRS_LUM_AreaHa_BySimUID.txt` (`X15`..`X26`, `GRS.Area`) |
| **Definitions** | `yldf_t_dm_ha` (`t DM/ha/yr`), `ocpd_t_c_ha` (`t C/ha`), `docpd_t_c_ha_yr` (`t C/ha/yr`), `nfert_kg_ha` (`kg N/ha/yr`), `fco_kg_c_ha` (`kg C/ha/yr`), `rsdc_kg_c_ha` (`kg C/ha/yr`), `epic_area_ha`, plus `REF` benchmark (`EPIC_grass_simu_ref.parquet`). |

---

## 3. 1 km EEA Reference Grid to `simu_id` & NUTS Mapping

| Field | Value |
| :--- | :--- |
| **Name / Provider** | LAMASUS 1 km Grid to SimUID & NUTS 2016 Imputed Mapping (IIASA WP5) |
| **Access / Origin** | `input/mappings/` (`one_km_to_lower_resolution_mapping_NUTS_2016_imputed.rds`, `LAMA_NUTS_EPIC_SimUID.rds`, `NUTS2021-NUTS2024.xlsx`) |
| **Coverage & CRS** | `4,927,404` unique 1 km cells (`grid_id`, `EPSG:3035`, `x_laea_m`, `y_laea_m`); covers 27 of 28 EU-27 + UK countries (Cyprus `CY` has 0 rows in pasture 1 km grid mapping; Malta `MT` has `315` rows). |

---

## 4. FAOSTAT Bulk Europe Datasets (Livestock, Production, Manure & Emissions)

| Field | Value |
| :--- | :--- |
| **Name / Provider** | FAOSTAT (Food and Agriculture Organization of the United Nations) — Domains `QCL`, `GLE`, `EMN`, `EK` |
| **Access / Licence** | Bulk Europe downloads (`https://bulks-faostat.fao.org/production/*.zip`), archived read-only in `input/targets/pasture/faostat_raw/` (CC BY-NC-SA 3.0 IGO), processed via [`codes/support/prep_faostat_accounts.R`](codes/support/prep_faostat_accounts.R). |
| **Temporal Averaging** | 5-year centered reference windows matching cropland `faostat_avg_1998_2002`: `2000` (`1998–2002`, note `BE`/`LU` average over available `2000–2002` post-union split), `2010` (`2008–2012`), and `2018` (`2016–2020`). Single-year snapshots `faostat_livestock_{2000,2010,2018}.{rds,csv}` are exported alongside `faostat_livestock_avg_{1998_2002,2008_2012,2016_2020}.{rds,csv,parquet}` (`Area, Item, Element, Unit, Mean_Value, ...`) and the `324`-row model accounting table `faostat_national_accounts.{parquet,rds}` (cattle LSU harmonized consistently to FAOSTAT `EK`: `0.90` EU-15 / `0.60` Eastern EU + MT; `0.10` sheep & goats). Cropland 5-year centered targets `faostat_avg_{1998_2002,2008_2012,2016_2020}.{rds,csv}` are reproducibly generated via [`codes/support/prep_cropland_faostat_targets.R`](codes/support/prep_cropland_faostat_targets.R) from `Production_Crops_Livestock_E_All_Data.zip` so all 28 EU-27+UK countries (including Cyprus, which UN geoscheme places in Western Asia) have year-matched targets. |
| **Files** | `Production_Crops_Livestock_E_All_Data.zip`, `Production_Crops_Livestock_E_Europe.zip`, `Emissions_livestock_E_Europe.zip`, `Environment_LivestockManure_E_Europe.zip`, `Environment_LivestockPatterns_E_Europe.zip`. |

---

## 5. Eurostat Spatial Priors & EW-MFA Benchmark (via `eurostat` API)

| Field | Value |
| :--- | :--- |
| **Name / Provider** | Eurostat (`ef_lsk_bovine`, `ef_lsk_sheep`, `ef_lsk_goats`, `agr_r_milkpr`, `env_ac_mfa`) via [`codes/support/prep_eurostat_priors.R`](codes/support/prep_eurostat_priors.R) |
| **Access / Licence** | Eurostat Dissemination API (`eurostat` R package `4.0.0`, CC BY 4.0), cached to `input/targets/pasture/eurostat_priors_nuts2.rds` & `.parquet` tables. |
| **Crosswalk** | NUTS2021 codes (`HR02/05/06`, `PL91/92`, `LT01/02`, `HU11/12`, `NO08/09/0A`) harmonized explicitly to `NUTS 2016` via `codes/support/dictionaries/nuts2_2021_to_2016_crosswalk.csv`. |
