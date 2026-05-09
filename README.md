# eBird Alberta — Travel Cost Valuation of Birdwatching Sites

Replication code for a discrete choice travel cost study estimating birders'
willingness-to-pay (WTP) for species richness, at-risk species, and park access
at Alberta hotspots using eBird citizen science data (2009–2020).

## Authors

- Tharaka Jayalath (University of Saskatchewan)
- E. Wettewa (University of Saskatchewan)

## Overview

We apply the random utility model (RUM) travel cost method to eBird trip data
for Alberta, Canada. Birders choose among 1,227 hotspots within a travel-time
consideration set. Site attributes include species richness, species at risk,
and park type (national, provincial, outside). Models are estimated using the
[Apollo](http://www.apollochoicemodelling.com/) discrete choice package.

**Key results:**
- Positive WTP for non-risk species richness (quadratic, peaks at ~72 species)
- Positive WTP for at-risk species presence
- National park premium over non-protected areas
- Individual-level heterogeneity confirmed via POE test

## Data Sources

| Dataset | Source |
|---------|--------|
| eBird observation records | Cornell Lab of Ornithology — [eBird](https://ebird.org/data/download) |
| Postal code coordinates | Statistics Canada — 2016 Census |
| Postal code income | Statistics Canada — 2016 Census |
| Alberta Parks shapefile | Alberta Environment and Parks |
| Species at risk | Committee on the Status of Endangered Wildlife in Canada (COSEWIC) |
| Canadian Recreation Survey | Parks Canada / Natural Resources Canada |

Raw data files are not included in this repository due to size and licensing
restrictions. Contact the authors for access.

## Project Structure

```
src/               R scripts (pipeline, in numeric order)
data/
  base/            Raw input data (not versioned)
  processed/       Intermediate and model-ready datasets
  clean/           External datasets (RecData, etc.)
output/            Apollo model output files (.csv, .rds)
parks_and_protected_areas_alberta/   Alberta Parks shapefile
docs/              Manuscript drafts
```

## Pipeline

Run scripts in numeric order. Scripts 01–04 build the core variables; 05
constructs the Apollo-format dataset; 06–07 estimate the models; 08–14 produce
diagnostics, descriptive statistics, and robustness checks; 15–27 implement
sensitivity analyses (wage rate, marginal cost, POE test).

### Stage 1 — Build Variables

| Script | Purpose |
|--------|---------|
| `01_travel_cost.R` | Compute round-trip travel costs (1/2 wage rate) |
| `02_number_of_species.R` | Aggregate species richness per hotspot-month |
| `03_clean_travel_data.R` | Filter person-trips to valid consideration set |
| `04_number_of_spe_risk.R` | Count at-risk species per hotspot |

### Stage 2 — Build Apollo Dataset

| Script | Purpose |
|--------|---------|
| `05_Model_site_choice_all.R` | Main dataset (nalt=500, average cost) |
| `05_Model_site_choice_all_new.R` | Alternative dataset (nalt=1000, no inflation adj.) |

### Stage 3 — Model Estimation

| Script | Model |
|--------|-------|
| `06_MNL_basic_model.R` | MNL: TC + SR (baseline check) |
| `06_MNL_model_1.R` | Model 1: TC + SR, delta-method MWTP |
| `06_MNL_model_2.R` | Model 2: TC + non-risk SR + at-risk species |
| `06_MNL_model_3.R` | Model 3: TC + NRSR + NRSR² + ES (quadratic) |
| `06_MNL_model_4.R` | Model 4 (primary): + seasonal interactions + park types |
| `06_MNL_model_individual.R` | Individual MNL (≥30 trips), WTP heterogeneity plot |
| `06_MNL_full.R` | Full model on non-marginal-cost dataset |
| `06_MNL_SR.R` | Exploratory MNL with seasonal SR (small test dataset) |
| `07_RPM.R` | Mixed Logit (RPL): random normal SR, 50 Halton draws |
| `07_rpl_log_sr.R` | RPL with log(SR+1) transformation |
| `07_rpl_logitr.R` | Cross-validation via logitr / mlogit packages |

### Stage 4 — Diagnostics and Descriptives

| Script | Purpose |
|--------|---------|
| `08_graph_summary_stat.R` | Summary statistics, parameter stability plots |
| `09_AB_park.R` | Spatial join: hotspots → Alberta park types |
| `10_park_percentage.R` | Park type shares (hotspot and trip counts) |
| `11_Filter_data_na.R` | Remove observers with missing travel cost data |
| `12_remove_endan_species_from_total.R` | Compute non-risk species richness |
| `13_obs283574.R` | Outlier observer diagnostic |
| `14_rec_data_comparison.R` | Compare eBird trip counts vs. Recreation Survey |
| `15_trips_cluster.R` | K-means clustering of trip frequency distributions |
| `CreateLocateData.R` | Extract postal code and hotspot coordinates |

### Stage 5 — Wage Rate Sensitivity (Average Cost)

| Script | Wage rate assumption |
|--------|---------------------|
| `18_Model_site_choice_1_3_wage_rate.R` | Build dataset — 1/3 wage rate |
| `19_MNL_basic_1_3_wage_rate.R` | Estimate MNL — 1/3 wage rate |
| `20_Model_site_choice_fullwage_rate.R` | Build dataset — full wage rate |
| `21_MNL_basic_fullwage_rate.R` | Estimate MNL — full wage rate |
| `22_M0del_site_choice_1_2_wage_rate.R` | Build dataset — 1/2 wage rate (baseline) |

### Stage 6 — Marginal Cost Sensitivity

| Script | Purpose |
|--------|---------|
| `25_Model_site_choice_1_2_wage_rate+mc.R` | Marginal cost + 1/2 WR dataset (primary) |
| `25_Model_site_choice_1_3_wage_rate+mc.R` | Marginal cost + 1/3 WR dataset |
| `25_Model_site_choice_full_wage_rate.R` | Marginal cost + full WR dataset |
| `26_MNL_model_4_mc.R` | Model 4 estimated on marginal cost dataset |

### Stage 7 — Wage Rate Sensitivity (MNL Model 1)

| Script | Purpose |
|--------|---------|
| `06_MNL_model_1_onethirdWR.R` | Model 1 — 1/3 wage rate |
| `06_MNL_model_1_fullWR.R` | Model 1 — full wage rate |
| `06_MNL_model_4_onethirdWR.R` | Model 4 — 1/3 wage rate |

### Stage 8 — POE Test (Preference Heterogeneity)

| Script | Purpose |
|--------|---------|
| `23_DataExtract_IndividualChoice_POE_test.R` | Individual MNL (≥30 trips) for POE |
| `24_DataExtract_MNL_POE_test.R` | Trip-weighted aggregate MNL for POE |
| `25_Poe_test_simulation.R` | POE test simulation (1,000 draws) |
| `27_MNL_model_individual_15trips.R` | Individual MNL robustness (≥15-trip threshold) |

### Diagnostic / Exploratory (not in main analysis)

| Script | Purpose |
|--------|---------|
| `15_single_birder_RPM.R` | RPL convergence diagnostic (2 observers) |
| `17_RPM_apolloSearch.R` | RPL with apollo_searchStart |

## R Dependencies

```r
install.packages(c(
  "tidyverse", "lubridate", "apollo", "furrr", "progressr",
  "logitr", "mlogit", "priceR", "car", "MASS", "mded",
  "factoextra", "NbClust", "ggExtra", "hrbrthemes", "viridis",
  "sf", "rgdal", "sp", "spatialEco", "GISTools",
  "rlist", "data.table"
))
```

Apollo must be installed separately:

```r
install.packages("apollo", repos = "http://www.apollochoicemodelling.com/")
```

## Reproducibility

Set `n_workers` in the data-building scripts to match available CPU cores.
All random sampling uses `furrr_options(seed = TRUE)`. Inflation adjustments
use `priceR::adjust_for_inflation()` with base year 2015 (Bank of Canada CPI).

## License

Code: MIT License. Data: subject to eBird data use policy and Statistics Canada
open data license. See individual data source terms for redistribution rights.
