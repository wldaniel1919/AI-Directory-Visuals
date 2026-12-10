# CRDC 2023–24: Colorado vs. Massachusetts

## 👉 Live report: https://wldaniel1919.github.io/AI-Directory-Visuals/crdc-descriptives/

An interactive report comparing school discipline, safety and support in Colorado and Massachusetts, built from the Civil Rights Data Collection (CRDC) 2023–24 school-level files. It includes a school-by-school map.

| File | What it is |
|---|---|
| `CO_MA_CRDC_report.qmd` | Quarto source for the report |
| `CO_MASS_DESCRIPTIVES.R` | All descriptive statistics (sourced by the report) |
| `report.scss` | Report styling |
| `CO_MA_CRDC/*.parquet` | CRDC school files filtered to CO and MA |
| `Directory/Geographic_variables.parquet` | NCES school coordinates for the map |

Rebuild from inside this folder with `quarto render CO_MA_CRDC_report.qmd`. Requires R packages tidyverse, arrow, readxl, leaflet, plotly, reactable and htmlwidgets. The rendered page is published on the `gh-pages` branch under `crdc-descriptives/`.
