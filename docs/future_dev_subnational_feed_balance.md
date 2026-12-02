# Future Development Extension: Sub-National (`NUTS2`) Feed Balance, Maize Silage & Imported Feed Reliance

> **Status:**
> - **Part A (`GAMMA_LEVEL = "nuts2"`, regional $\gamma_r$):** **Implemented as an optional comparison mode** (`GAMMA_LEVEL = "nuts0"` remains the default baseline; see `config/knobs.json`, `codes/pasture/p09_livestock_disaggregation.R`, and `wkube.py` presets `trial_nuts2`, `pasture_2000_nuts2`, `pasture_2010_nuts2`, `pasture_2018_nuts2`).
> - **Part B (3-part `NUTS2` maize silage & imported feed balance):** **Shelved / Potential Future Extension** (not active in current production runs).

---

## 1. Current Baseline Interpretation (`gamma_c` Spatial Proxy)

In the active pasture module ([`codes/pasture/p09_livestock_disaggregation.R`](../codes/pasture/p09_livestock_disaggregation.R)), national grazing ruminant Livestock Units (`LSU_c`, harmonized to `FAOSTAT_EK` across `dairy_cattle`, `non_dairy_cattle`, `sheep`, and `goats`) are distributed across managed grassland pixels (`LUM 15:25`) using a single national endogenous coefficient:

$$\gamma_c = \frac{\sum_{i, m \in 15:25} B_{i,m}}{\text{LSU}_c} \quad [\text{t DM / LSU / yr}]$$

$$\text{lsu\_total}_{i,m} = \frac{B_{i,m}}{\gamma_c}$$

**Methodological scope:** $\gamma_c$ is strictly a **spatial carrying-capacity proxy** quantifying how many ruminant LSU a grassland pixel can sustain proportionally to its EPIC-modeled pasture forage supply ($B_{i,m} = \text{area}_{i,m} \times \text{YLDF}_{i,m}$), rather than a comprehensive physiological feed-requirement parameter. All non-pasture feed streams — including arable silage maize, temporary grasses, concentrates, domestic inter-regional grain/forage transfers, and imported feed — are implicitly absorbed at the national (`NUTS0`) level rather than explicitly balanced at `NUTS2` or pixel level.

---

## 2. Extension Part A — Sub-National (`NUTS2`) Carrying-Capacity Parameter (`gamma_r`)

### Concept
Replace the country-level scalar $\gamma_c$ with a `NUTS2`-specific coefficient $\gamma_r$:

$$\gamma_r = \frac{B_{\text{pasture}, r}}{\text{LSU}_r} \quad [\text{t DM / LSU / yr}]$$

where:
- $B_{\text{pasture}, r} = \sum_{i \in r,\, m \in 15:25} B_{i,m}$ is total EPIC pasture forage biomass inside `NUTS2` region $r$, and
- $\text{LSU}_r$ is the `NUTS2` total ruminant LSU derived from Eurostat Farm Structure Survey priors (`ef_lsk_bovine`, `ef_lsk_sheep`, `ef_lsk_goats`) harmonized to the `FAOSTAT_EK` cattle coefficient (`0.90` EU-15 / `0.60` East+MT) and scaled to match the national `FAOSTAT_EK` total $\sum_r \text{LSU}_r = \text{LSU}_c$.

### Implemented Safeguards (`GAMMA_LEVEL = "nuts2"`)
1. **Historical `NUTS2` crosswalk & missing-prior fallback:** Legacy NUTS 2006/2010/2013 FSS codes (`FR`, `EL`, `IT`, `PL`, `SI`, `DE`, `UK`) absent from the NUTS 2016 map are harmonized on the fly via [`codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv`](../codes/support/dictionaries/nuts2_legacy_to_2016_crosswalk.csv). Remaining unmatched `NUTS2` regions cleanly fall back to national $\gamma_c$ (logged in `fallbacks_log.csv`).
2. **Urban / tiny-pasture `NUTS2` clamping & minimum forage share:** Regions contributing `< 1e-4` (`0.01%`) of national pasture forage fall back to national $\gamma_c$; matched `NUTS2` ratios are clamped to `[0.25, 4.0] x gamma_c` (bounding regional stocking density spikes in urban/city-state `NUTS2` regions) and globally renormalized so $\sum_{i,m} \text{lsu\_total}_{i,m} = \text{LSU}_c$ to machine precision, with region-level audit diagnostics exported to `nuts2_gamma_summary.{csv,parquet}`.
3. **2D IPF consistency:** With `GAMMA_LEVEL = "nuts2"`, pixel-level carrying capacities `lsu_total = forage_dm_t / gamma_r_eff` embed Eurostat `NUTS2` livestock density differences before 2D IPF (`cascadecore::fienberg`) reconciles exact national species totals and sub-national species composition.

---

## 3. Extension Part B — Regional (`NUTS2`) 3-Part Ruminant Feed-Source Balance (Maize Silage & Imported Feed)

Combining EPIC grassland supply with regional Eurostat crop statistics allows decomposing each `NUTS2` region's ruminant feed balance into **local pasture**, **local maize silage / arable green fodder**, and a **residual concentrate / net-imported feed gap**.

### Data Sources
| Spatial Level | Source & Codes | Coverage & Role | Status |
|---|---|---|---|
| **National (`NUTS0`) benchmark** | Eurostat `env_ac_mfa` (`MF1221` fodder crops incl. green/silage maize & fodder roots; `MF1222` grazed biomass; converted from 15% moisture via `× 0.85` to `t DM`) | External check showing national reliance on arable fodder vs. grazing. For example, in `2018`, `MF1221 / (MF1221 + MF1222)` reaches `92.6%` (`DE`), `87.8%` (`IT`), `85.8%` (`AT`), `85.1%` (`DK`), `78.2%` (`NL`), and `66.2%` (`BE`), vs. `22.3%` (`ES`), `25.4%` (`FR`), and `32.8%` (`IE`). | **Already fetched** in [`codes/support/prep_eurostat_priors.R`](../codes/support/prep_eurostat_priors.R) (`nat_mfa`) and reported in `country_summary.csv`. |
| **Regional (`NUTS2`) fodder supply** | Eurostat `apro_cpshr` (*Crop production in EU standard humidity by NUTS 2 region*): **`G3000`** (*Green maize / silage maize*, 65% standard moisture -> `× 0.35` to `t DM`) and **`G0000`** (*Plants harvested green from arable land*, incl. `G1000` temporary grasses and `G2000` green legumes) | Harvested area (`1000 ha`), yield, and production (`1000 t`) by `NUTS2` and year. Distinguishes arable silage systems from grassland-only systems. | **Not yet fetched**; would be added to `prep_eurostat_priors.R` via `eurostat::get_eurostat("apro_cpshr")`. |
| **National (`NUTS0`) trade context (optional)** | FAOSTAT Food Balance Sheets / Eurostat Comext (soybean cake, maize grain, compound feed trade) | Contrasts cross-border feed imports at country level with regional deficits. | Optional external context; no official `NUTS2` imported-feed dataset exists in Eurostat. |

### 3-Part `NUTS2` Decomposition
Using a physiological ruminant dry-matter intake benchmark $D_{\text{req}}$ (e.g., $\approx 4.5\text{ t DM / LSU / yr}$, or a species-weighted IPCC Tier 2 DM intake function of milk/meat yield):

1. **Permanent grassland / pasture supply:**
   $$B_{\text{pasture}, r} = \sum_{i \in r,\, m \in 15:25} \text{forage\_dm\_t}_{i,m}$$
2. **Local arable maize silage & green fodder supply:**
   $$B_{\text{silage}, r} = 0.35 \times \text{Prod}_{r}(\text{G3000}), \qquad B_{\text{fodder}, r} = \text{DM}_{r}(\text{G0000})$$
3. **Residual concentrate & net-imported feed gap:**
   $$\text{ResidualFeedGap}_r = \max\!\left(0,\; D_{\text{req}} \cdot \text{LSU}_r - B_{\text{pasture}, r} - B_{\text{fodder}, r}\right)$$
   with derived regional diagnostics:
   - **Pasture self-sufficiency share:** $\min\!\left(1,\; \gamma_r / D_{\text{req}}\right)$
   - **Total non-pasture feed gap:** $\max\!\left(0,\; D_{\text{req}} \cdot \text{LSU}_r - B_{\text{pasture}, r}\right)$
   - **Silage maize share of local roughage / demand:** $B_{\text{silage}, r} / (D_{\text{req}} \cdot \text{LSU}_r)$

This cleanly classifies regions into:
- **Grass-based systems** (high $B_{\text{pasture}, r} / (D_{\text{req}} \cdot \text{LSU}_r)$, e.g., Alpine `AT`, `IE`, western `FR`),
- **Maize-silage-intensive systems** (low pasture share, high `G3000` share, e.g., Bavaria/Lower Saxony `DE`, Lombardy/Veneto `IT`, `DK`), and
- **Concentrate / import-dependent intensive hubs** (large positive $\text{ResidualFeedGap}_r$ even after summing local grassland and local arable fodder, e.g., `NL`, Flanders `BE`).

---

## 4. Known Scope Boundaries & Caveats

- **Domestic inter-regional transfers vs. international imports:** $\text{ResidualFeedGap}_r$ measures the **net local roughage deficit** (concentrates + inter-regional domestic grain/forage shipments + international feed imports). Separating international soy/maize imports from domestic transfers requires coupling with `NUTS0` FAOSTAT FBS or Eurostat Comext trade balances.
- **Grazing ruminants only:** Our `LSU_r` inventory covers cattle, sheep, and goats. Monogastrics (pigs and poultry) — major consumers of imported EU soymeal and cereals — remain outside `main_pasture.R`.
- **2000 `apro_cpshr` coverage:** `2010` and `2018` are well populated across `NUTS2` regions, whereas `2000` contains regional reporting gaps and legacy `NUTS2` codes. Consequently, `G3000`/`G0000` metrics should be implemented as **reporting diagnostics** (`NA` or `MF1221` national fallback where missing), never as hard gating constraints on pixel livestock disaggregation.
