# Climatic heterogeneity in dengue seasonality across Peru

**A 26-year nationwide epidemiological analysis, 2000–2025**

## Overview

This repository contains the R code developed for the nationwide analysis of dengue seasonality across predominant climatic regimes in Peru between 2000 and 2025. The study uses 1,065,274 confirmed and probable dengue notifications from 662 districts and examines seasonal timing and interannual consistency across five climatic regimes: rainy, very rainy, semidry, arid, and semiarid.

The workflow includes data quality assessment, spatial climatic classification, descriptive epidemiological analysis, harmonic regression, bootstrap confidence intervals, circular statistics, sensitivity analyses, and figure generation.

## Repository structure

```text
dengue-seasonality-peru/
├── scripts/
│   ├── 01_data_import_quality_control.R
│   ├── 02_spatial_climate_classification.R
│   ├── 03_descriptive_epidemiological_analysis.R
│   ├── 04_harmonic_regression_bootstrap.R
│   ├── 05_circular_statistics.R
│   ├── 06_sensitivity_analyses.R
│   └── 07_figures.R
├── data/
│   ├── raw/
│   │   ├── cdc/
│   │   ├── senamhi/
│   │   └── ign/
│   └── processed/
├── outputs/
│   ├── tables/
│   └── figures/
├── qgis/
├── sessionInfo.txt
├── .gitignore
└── README.md
```

Raw and intermediate datasets are excluded from version control. The directory tree shows the expected local working structure; empty directories may not be present in a Git clone.

## Data sources

The analysis uses secondary data from Peruvian government institutions. Obtain the source files separately and preserve their original filenames and shapefile components.

| Dataset | Institution | Source | Local path |
|---|---|---|---|
| Dengue epidemiological surveillance | CDC Peru, Ministry of Health | [National Open Data Platform](https://www.datosabiertos.gob.pe/dataset/vigilancia-epidemiol%C3%B3gica-de-dengue) | `data/raw/cdc/datos_abiertos_vigilancia_dengue.csv` |
| National climatic classification | SENAMHI | [Spatial Data Infrastructure](https://idesep.senamhi.gob.pe/portalidesep/) · [Metadata record](https://idesep.senamhi.gob.pe/geonetwork/srv/spa/catalog.search#/metadata/9f18b911-64af-4e6b-bbef-272bb20195e4) | `data/raw/senamhi/05_01_001_03_001_512_2021_00_00.shp` |
| District administrative boundaries | IGN | [Dataset page](https://www.datosabiertos.gob.pe/dataset/limites-departamentales) · [District boundaries ZIP](https://www.datosabiertos.gob.pe/sites/default/files/DISTRITOS_LIMITES.zip) | `data/raw/ign/DISTRITOS.shp` |

The climatic classification is based on the SENAMHI adaptation of the Thornthwaite methodology for the 1981–2010 reference period. See the [SENAMHI climatic classification publication](https://www.gob.pe/institucion/senamhi/informes-publicaciones/2158106-climas-del-peru-mapa-de-clasificacion-climatica).

Extract the complete shapefile archives into their respective directories, retaining all accompanying files (including `.dbf`, `.shx`, `.prj`, and `.cpg` where supplied). Do not rename individual shapefile components.

The surveillance dataset is subject to updates. The study snapshot covers 2000–2025 and contains 1,065,274 notifications. A later download may differ from the study snapshot; exact reproduction requires the same source versions. Source data remain subject to their respective providers' terms and licenses. The code license does not extend to third-party datasets or basemaps.

## Software requirements

The analyses were developed using R 4.5.3 on 64-bit Windows 11. The following packages are required:

| Package | Version used |
|---|---|
| data.table | 1.18.6.1 |
| sf | 1.1-4 |
| dplyr | 1.2.1 |
| tidyr | 1.3.2 |
| ggplot2 | 4.0.3 |
| patchwork | 1.3.2 |
| scales | 1.4.0 |
| digest | 0.6.39 |
| tibble | 3.3.1 |
| ragg | 1.5.2 |
| s2 | 1.1.13 |

The spatial environment used GEOS 3.14.1, GDAL 3.12.1, and PROJ 9.7.1. Full session information is provided in `sessionInfo.txt`. Arial was used for the R figures. QGIS 3.44.9 was used for manuscript cartography.

## Reproduction instructions

1. Clone or download the repository.
2. Open R or RStudio and set the working directory to the repository root.
3. Install any missing dependencies.

```r
packages <- c("data.table", "sf", "dplyr", "tidyr", "ggplot2",
              "patchwork", "scales", "digest", "tibble", "ragg", "s2")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing)
```

This command installs available package versions, not necessarily the exact versions listed above. Consult `sessionInfo.txt` when reconstructing the original software environment.

4. Create the required directories and place the source datasets in the locations specified above.

```r
for (p in c("data/raw/cdc", "data/raw/senamhi", "data/raw/ign",
            "data/processed", "outputs/tables", "outputs/figures")) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}
```

5. Execute the scripts sequentially from the repository root.

```r
source("scripts/01_data_import_quality_control.R")
source("scripts/02_spatial_climate_classification.R")
source("scripts/03_descriptive_epidemiological_analysis.R")
source("scripts/04_harmonic_regression_bootstrap.R")
source("scripts/05_circular_statistics.R")
source("scripts/06_sensitivity_analyses.R")
source("scripts/07_figures.R")
```

The spatial intersections and repeated bootstrap analyses are computationally intensive. Runtime depends on hardware and software configuration. Intermediate RDS files are saved in `data/processed/` and are used by subsequent scripts.

## Analytical workflow

| Script | Description |
|---|---|
| 01 | Imports surveillance records, preserves geographical identifiers as character strings, and assesses data quality, including exact row matches. Original notifications are retained. |
| 02 | Validates spatial geometries, projects layers to EPSG:6933, intersects district and climatic polygons, assesses climatic coverage, and assigns predominant climatic types and regimes. |
| 03 | Produces descriptive notification counts by department, period, diagnostic category, clinical classification, and climatic regime, and prepares annual and weekly figure data. |
| 04 | Constructs annual-normalized weekly profiles, fits first-order Gamma harmonic regressions with a log link, estimates peak weeks, and calculates synchronized annual bootstrap confidence intervals and pairwise circular differences. |
| 05 | Identifies annual observed maxima, resolves tied maxima using circular means, and calculates interannual circular mean weeks, resultant vector lengths, and circular variances. |
| 06 | Evaluates alternative climatic assignment, climatic predominance thresholds, second-order harmonic regression, interannual dependence, moving-block bootstrap, and alternative notification and year inclusion criteria. |
| 07 | Generates the four R-based manuscript figures using previously calculated results. |

### Main statistical analysis

Weekly notifications are normalized by their respective regime-specific annual totals. Epidemiological week 53 is combined with week 52 in the primary analysis. Weeks without recorded notifications are represented by zero counts. Annual weekly profiles receive equal weight when constructing the mean seasonal profile.

First-order harmonic regression uses a Gamma distribution with a log link and sine and cosine terms with a 52-week period. Peak timing is identified from the maximum fitted value across integer epidemiological weeks 1–52. Confidence intervals are obtained from 2,000 synchronized annual bootstrap replicates using seed 123. Pairwise peak differences are calculated on a circular 52-week scale.

Circular statistics are calculated from observed annual maxima, with tied weeks resolved by their circular mean and each year contributing equally to the interannual mean direction.

### Sensitivity analyses

The workflow evaluates cumulative climatic-regime area instead of predominant detailed climatic type, a minimum 50% climatic predominance threshold, second-order harmonic regression, lag-one autocorrelation of annual harmonic components, synchronized moving-block bootstrap with three-year blocks, confirmed notifications only, separate treatment of week 53, a minimum of 100 annual notifications, exclusion of 2025, individual exclusion of 2023 and 2024, and exclusion of Lima and Piura individually and jointly from the arid regime.

In the separate-week-53 scenario, week 53 remains in the annual denominator but is excluded from the 52-week model. The minimum annual notification threshold affects only the semiarid regime in the study dataset.

## Outputs

Numerical results are exported as CSV files in `outputs/tables/`. Manuscript tables were formatted separately in Microsoft Word; their editorial layout is not generated by the R code.

The following figures are exported to `outputs/figures/` as TIFF files at 600 dpi with LZW compression:

| File | Description | Dimensions |
|---|---|---|
| `Fig_2.tif` | Annual dengue notifications by clinical classification | 19 × 13 cm |
| `Fig_3.tif` | Mean weekly confirmed and probable notifications by period | 19 × 13 cm |
| `Fig_4.tif` | Fitted seasonal profiles and estimated peak weeks with 95% confidence intervals | 19 × 15 cm |
| `S2_Fig.tif` | First- and second-order harmonic model comparison | 19 × 15 cm |

Figure 1 and Supplementary Figure S1 are cartographic figures prepared separately in QGIS and are not generated by the R scripts.

## Reference results

For the study dataset, the primary analysis contains 662 districts, 130 regime-year combinations, and 6,760 weekly observations. All 2,000 primary bootstrap replicates were valid.

| Climatic regime | Estimated peak week | 95% CI |
|---|---:|---|
| Rainy | 4 | 3–6 |
| Very rainy | 5 | 3–7 |
| Semidry | 12 | 8–15 |
| Arid | 16 | 15–18 |
| Semiarid | 19 | 16–22 |

These values provide reference checks for reproduction with the original input data. The scripts also include internal validation checks.

## Interpretation and limitations

The analysis concerns reported dengue notifications rather than population-based incidence. Climatic regimes are assigned using a static spatial classification and district boundaries. Exact row matches are not assumed to be duplicate notifications. Weeks with no recorded notifications cannot necessarily be distinguished from surveillance gaps. The study characterizes seasonal patterns and does not establish causal effects of meteorological variables.

## Citation

Manuscript: *Climatic heterogeneity in dengue seasonality across Peru: A 26-year nationwide epidemiological analysis, 2000–2025*.

The full author list, manuscript citation, repository release version, and Zenodo DOI will be added when available.

## License

The code license will be specified in the repository's `LICENSE` file before public release. Third-party data and cartographic materials retain their original licensing conditions.
