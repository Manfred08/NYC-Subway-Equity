# Mind the Gap: A Multidimensional Analysis of Transportation Equity in New York City's Subway Network

## Project Information

- **Author:** Manfred Yuen
- **Institution:** New York University, Robert F. Wagner Graduate School of Public Service
- **Program:** Master of Urban Planning
- **Course:** URPL 1620 – Data Analysis, Mapping, and Storytelling
- **Semester:** Fall 2026
- **Project Status:** In Progress

## Research Overview

New York City's subway network plays an essential role in connecting residents to employment, education, healthcare, and other everyday opportunities. However, living near a subway station does not necessarily mean that residents experience the same level of transportation accessibility.

This project examines transportation equity across New York City by considering geographic proximity, scheduled service frequency, ridership, financial affordability, and neighborhood socioeconomic characteristics.

## Research Question

To what extent does New York City's subway network provide equitable geographic, operational, and financial accessibility to neighborhoods with different socioeconomic and demographic characteristics?

## Research Objectives

- Examine the geographic distribution of subway stations and entrances.
- Investigate relationships between subway accessibility, household income, race and ethnicity, population density, and household vehicle availability.
- Evaluate differences in scheduled subway service frequency.
- Examine spatial patterns of subway ridership.
- Estimate the relative financial burden of subway fares across neighborhoods.
- Identify neighborhoods experiencing overlapping transportation disadvantages.

## Analytical Framework

The research examines three principal dimensions of transportation accessibility.

| Dimension                 | Indicators                                                                                     |
| ------------------------- | ---------------------------------------------------------------------------------------------- |
| Geographic accessibility  | Proximity to entry-permitted subway entrances and half-mile geographic coverage                |
| Operational accessibility | Scheduled departures per hour, peak and midday service frequency, and midday service reduction |
| Financial accessibility   | Standardized subway fare burden relative to median household income                            |

Ridership, commuting characteristics, and neighborhood socioeconomic conditions provide additional context for evaluating transportation equity.

## Data Sources

| Dataset                                                                                                                    | Source                                | Reference Period              |
| -------------------------------------------------------------------------------------------------------------------------- | ------------------------------------- | ----------------------------- |
| [Subway Stations](https://data.ny.gov/resource/39hk-dx4f.csv)                                                              | Metropolitan Transportation Authority | Inventory at retrieval        |
| [Subway Entrances and Exits](https://data.ny.gov/resource/i9wp-a4ja.csv)                                                   | Metropolitan Transportation Authority | Inventory at retrieval        |
| [Subway Hourly Ridership](https://data.ny.gov/resource/wujg-7c2s.csv)                                                      | Metropolitan Transportation Authority | October 2024                  |
| [Subway Schedules](https://data.ny.gov/resource/ebrw-j62c.csv)                                                             | Metropolitan Transportation Authority | October 15, 2024              |
| [Census Tract Boundaries](https://data.cityofnewyork.us/resource/63ge-mke6.geojson)                                        | NYC Department of City Planning       | 2020 Census geography         |
| [American Community Survey](https://www.census.gov/programs-surveys/acs)                                                   | United States Census Bureau           | 2020–2024 five-year estimates |
| [TIGER/Line Census Tract Land Area](https://www.census.gov/geographies/mapping-files/time-series/geo/tiger-line-file.html) | United States Census Bureau           | 2024                          |
| [Subway Fare Information](https://www.mta.info/document/118601)                                                            | Metropolitan Transportation Authority | Effective August 20, 2023     |

Original source datasets and extracted research data are retained in the `data_raw/` directory. Supporting references and variable metadata are stored in `references/`.

## Research Methodology

### Geographic Accessibility

Geographic accessibility will be evaluated using subway entrance locations and census tract boundaries. The analysis will examine straight-line proximity to entry-permitted entrances and geographic coverage within a half-mile distance.

All spatial datasets have been projected into NAD83 / New York Long Island (US survey feet), EPSG:2263, to support distance-based spatial analysis.

Straight-line proximity is distinguished from actual pedestrian network accessibility.

### Operational Accessibility

Scheduled service frequency is calculated using three analytical periods on October 15, 2024.

| Service period | Time             |
| -------------- | ---------------- |
| AM Peak        | 7:00 AM–10:00 AM |
| Midday         | 12:00 PM–3:00 PM |
| PM Peak        | 4:00 PM–7:00 PM  |

The analysis measures scheduled departures per hour at each station complex, including differences between peak and midday service.

Average weekday ridership is calculated using 23 weekdays in October 2024.

Scheduled departures represent planned service rather than observed service reliability or passenger capacity.

### Financial Accessibility

Financial accessibility is evaluated using a standardized subway commuting scenario based on the historical $2.90 subway fare applicable in October 2024.

The scenario assumes two paid subway trips per workday and 22 workdays per month, resulting in a standardized monthly cost of $127.60.

Fare burden is calculated as standardized annual subway expenditure divided by median annual household income, expressed as a percentage.

This indicator represents a standardized affordability scenario rather than actual household transportation expenditure.

### Socioeconomic and Demographic Analysis

The research incorporates census tract-level indicators of:

- Median household income.
- Population and population density.
- Household vehicle availability.
- Racial and ethnic composition.
- Public transportation commuting share.
- Subway commuting share.
- Commuting duration.

Census tracts with available income estimates are classified into four relative income quartiles to support comparative analysis.

## Research Dataset Inventory

The validated research datasets contain:

| Indicator                                     | Records |
| --------------------------------------------- | ------: |
| NYC census tracts                             |   2,325 |
| GTFS station stop records                     |     496 |
| Distinct station identifiers                  |     493 |
| Station complexes                             |     445 |
| Subway station complexes                      |     424 |
| Staten Island Railway complexes               |      21 |
| Entrance and exit records                     |   2,120 |
| Entry-permitted entrances                     |   2,072 |
| Scheduled departures across selected periods  | 113,708 |
| Station complexes with ridership observations |     426 |

Staten Island Railway is included in the geographic and scheduled frequency datasets but is distinguished from the subway in operational comparisons. Its ridership coverage is incomplete.

## Processed Research Datasets

### Tabular Datasets

| File                                     | Description                                                                             | Records |
| ---------------------------------------- | --------------------------------------------------------------------------------------- | ------: |
| `nyc_tract_socioeconomic_indicators.csv` | Census tract socioeconomic, demographic, commuting, density, and fare burden indicators |   2,325 |
| `nyc_station_complex_indicators.csv`     | Integrated station-complex frequency and ridership indicators                           |     445 |
| `nyc_service_frequency_long.csv`         | Scheduled frequency by station complex and service period                               |   1,335 |
| `nyc_service_frequency_wide.csv`         | Scheduled frequency and service comparison indicators                                   |     445 |
| `nyc_weekday_ridership.csv`              | October 2024 weekday ridership indicators                                               |     426 |
| `nyc_stations_clean.csv`                 | Cleaned station inventory                                                               |     496 |
| `nyc_entrances_clean.csv`                | Cleaned entrance and exit inventory                                                     |   2,120 |

### Spatial Datasets

The file `data_processed/nyc_subway_equity.gpkg` contains three spatial layers.

| Layer                  | Geometry     | Features |
| ---------------------- | ------------ | -------: |
| `census_tracts_equity` | MultiPolygon |    2,325 |
| `stations_equity`      | Point        |      496 |
| `entrances_equity`     | Point        |    2,072 |

All three spatial layers use EPSG:2263.

All processed datasets have passed export and reimport validation, including attribute, identifier, coordinate reference system, and geometry comparisons.

## Software and Tools

- **R and RStudio** — Data collection, cleaning, statistical analysis, and visualization.
- **QGIS** — Geographic and spatial analysis.
- **GitHub and GitHub Desktop** — Version control and research documentation.

### R Package Requirements

| Package    | Version |
| ---------- | ------- |
| tidyverse  | 2.0.0   |
| janitor    | 2.2.1   |
| tidycensus | 2.0.0   |
| sf         | 1.1.3   |
| tigris     | 2.3.0   |
| lubridate  | 1.9.5   |

Package versions are documented in [`documentation/package_versions.csv`](documentation/package_versions.csv).

## Repository Structure

| Directory         | Description                                      |
| ----------------- | ------------------------------------------------ |
| `data_raw/`       | Original datasets and source extracts            |
| `data_processed/` | Cleaned and processed datasets                   |
| `scripts/`        | Annotated R scripts                              |
| `qgis/`           | Spatial analysis and QGIS project files          |
| `maps/`           | Exported maps                                    |
| `charts/`         | Charts and statistical visualizations            |
| `references/`     | Literature and data source references            |
| `documentation/`  | Research methodology and technical documentation |

## Research Scripts

| Script                                                 | Purpose                                                                       |
| ------------------------------------------------------ | ----------------------------------------------------------------------------- |
| [`00_setup.R`](scripts/00_setup.R)                     | Establish the project directory structure and load required packages          |
| [`01_data_collection.R`](scripts/01_data_collection.R) | Retrieve and save original research datasets                                  |
| [`02_data_validation.R`](scripts/02_data_validation.R) | Examine data quality, missing values, identifiers, and dataset compatibility  |
| [`03_data_cleaning.R`](scripts/03_data_cleaning.R)     | Clean, transform, integrate, export, and validate processed research datasets |

Additional scripts will be introduced as the statistical analysis and visualization stages progress.

## Reproducibility

The project is designed to support transparent and reproducible research. Annotated scripts, data source references, analytical procedures, and methodological limitations are maintained throughout the repository.

### Project Setup

1. Clone or download the GitHub repository.
2. Open the project in RStudio.
3. Ensure that the working directory is the repository root.
4. Install the required R packages if they are not already installed.
5. Execute `scripts/00_setup.R`.

### Reproduce Data Processing

The original research datasets are retained locally in `data_raw/`.

To reproduce the processed datasets using the existing source files, execute the following scripts in order:

1. `scripts/00_setup.R`
2. `scripts/02_data_validation.R`
3. `scripts/03_data_cleaning.R`

The processed datasets will be exported into `data_processed/`.

The data cleaning script uses the locally stored census tract land-area dataset whenever available. If this dataset is missing, the script retrieves the official 2024 TIGER/Line tract data and extracts the required land-area attributes.

### Retrieve Original Data

To retrieve the original source datasets again, execute `scripts/01_data_collection.R`.

A United States Census Bureau API key is required for ACS data retrieval. API credentials should be configured locally and must not be committed to the repository.

Because some external data inventories may be updated over time, the retained source extracts should be used when reproducing the original research results.

### Spatial Analysis

The processed GeoPackage can be opened directly in QGIS.

Further geographic accessibility procedures and QGIS project files will be documented as the spatial analysis progresses.

## Research Documentation

| Document                                                                    | Description                                                                          |
| --------------------------------------------------------------------------- | ------------------------------------------------------------------------------------ |
| [Data Validation Notes](documentation/data_validation_notes.md)             | Data quality findings and validation procedures                                      |
| [Data Validation Summary](documentation/data_validation_summary.csv)        | Summary of original research datasets                                                |
| [Dataset Matching Summary](documentation/dataset_matching_summary.csv)      | Identifier matching and dataset compatibility                                        |
| [Data Cleaning and Methodology](documentation/data_cleaning_methodology.md) | Detailed cleaning procedures, analytical assumptions, and methodological limitations |
| [Package Versions](documentation/package_versions.csv)                      | R package version information                                                        |
| [Session Information](documentation/session_info.txt)                       | Recorded R software environment                                                      |

## Methodological Limitations

The research acknowledges several limitations:

- ACS estimates contain sampling uncertainty and do not represent exact population counts.
- Census tract-level indicators may conceal differences among individual households.
- Geographic proximity does not necessarily reflect actual pedestrian accessibility.
- Scheduled service frequency does not measure observed service reliability.
- Ridership reflects recorded demand rather than unmet transportation needs.
- Staten Island Railway ridership coverage is incomplete.
- Standardized fare burden does not measure actual household transportation expenditure.
- Differences in source dataset reference dates may introduce temporal inconsistencies.
- Statistical associations cannot establish causal relationships.

Further limitations will be documented as the spatial and statistical analysis progresses.

## AI Assistance

ChatGPT is used to assist with research organization, code development, troubleshooting, documentation, validation procedures, and methodological exploration.

The author is responsible for executing, reviewing, verifying, and interpreting all code, data, and findings.

## Project Status

| Research phase | Status |
|---|---|
| Research design and methodology | Completed |
| GitHub and R project setup | Completed |
| Data collection | Completed |
| Data validation | Completed |
| Data cleaning and integration | Completed |
| Geographic accessibility analysis | Pending |
| Statistical and comparative analysis | Pending |
| Final maps and charts | Pending |
| Research article and documentation | Pending |
| Final presentation | Pending |

Data collection, validation, cleaning, and integration have been completed.

The complete data cleaning script was successfully executed in a fresh R session using R version 4.6.1. All eight processed datasets were regenerated, and validation confirmed the preservation of attribute values, geographic identifiers, spatial coordinates, geometries, and key research totals.

The processed datasets are prepared for geographic accessibility analysis in QGIS.

Research findings, final visualizations, and publication links will be added upon completion.