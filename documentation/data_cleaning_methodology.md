# Data Cleaning and Methodology

## Project Information

- **Project:** Mind the Gap: A Multidimensional Analysis of Transportation Equity in New York City's Subway Network
- **Author:** Manfred Yuen
- **Course:** URPL 1620 – Data Analysis, Mapping, and Storytelling
- **Institution:** NYU Wagner
- **Date:** December 3, 2026
- **Associated script:** `scripts/03_data_cleaning.R`

## 1. Research Data

The research integrates MTA subway station and entrance inventories, scheduled train departures, subway ridership, NYC census tract boundaries, American Community Survey (ACS) estimates, and official Census TIGER/Line land-area measurements.

The original source datasets are retained in the `data_raw` directory. Cleaned and integrated research datasets are stored separately in `data_processed`.

## 2. Station and Entrance Cleaning

The cleaned station inventory contains 496 GTFS stop records, representing 493 distinct station identifiers and 445 station complexes.

The station complexes consist of:

- 424 subway complexes.
- 21 Staten Island Railway complexes.

Borough names were standardized, geographic coordinates were converted into numerical variables, and transit modes were classified.

The original entrance inventory contains 2,120 records. Of these, 2,072 permit entry and 48 are exit-only entrances.

Only entry-permitted entrances are included in the spatial accessibility dataset. All 445 station complexes remain represented after this filtering process.

## 3. Spatial Data Preparation

The research uses 2,325 NYC census tract polygons.

All spatial datasets were transformed from WGS 84 (EPSG:4326) into NAD83 / New York Long Island (US survey feet), EPSG:2263.

The projected coordinate reference system supports subsequent distance-based geographic accessibility analysis in QGIS.

All exported spatial features were verified to contain valid, non-empty geometries.

## 4. Socioeconomic and Demographic Indicators

Socioeconomic indicators were calculated using the 2020–2024 ACS five-year estimates.

The indicators include:

- Median annual household income.
- Total population and households.
- Household vehicle availability.
- Racial and ethnic composition.
- Public transportation commuting share.
- Subway or elevated rail commuting share.
- Bus and commuter rail commuting shares.
- Work-from-home share.
- Long public transportation commute share.
- Long urban rail commute share.
- Population density.
- Standardized subway fare burden.

Percentage indicators were calculated using the relevant ACS denominators. Observations with zero denominators were assigned missing values rather than zero percentages.

Original ACS estimates and margins of error were retained.

## 5. Income Quartiles

Census tracts were classified into four income groups using the distribution of median household income across tracts with available income estimates.

| Income group | Number of tracts |
|---|---:|
| Q1 – Lowest income | 550 |
| Q2 – Lower-middle income | 550 |
| Q3 – Upper-middle income | 549 |
| Q4 – Highest income | 550 |
| Missing income | 126 |

The quartile thresholds are $60,631.50, $82,676, and $108,306.50.

These groups represent relative income classifications within NYC rather than official poverty or affordability thresholds.

## 6. Population Density

Official land-area measurements were obtained from the 2024 Census TIGER/Line tract dataset.

Land area was converted from square meters into square kilometers and square miles.

Population density was calculated by dividing the estimated tract population by its official land area.

Water area was excluded from the denominator.

One research census tract has zero land area and was assigned a missing population density value.

The extracted land-area dataset is stored locally to support reproducibility without requiring repeated downloads.

## 7. Ridership Indicators

Ridership indicators were calculated using MTA ridership records from October 2024.

The analysis uses 23 weekdays, including the October 14 holiday, to calculate average weekday ridership.

The Roosevelt Island Tramway was excluded.

Ridership observations are available for:

- All 424 subway station complexes.
- Two Staten Island Railway station complexes.

The remaining 19 Staten Island Railway complexes have missing ridership observations. These missing values were not replaced with zeros.

Subway and Staten Island Railway ridership should be interpreted separately because of differences in fare collection and reporting.

## 8. Scheduled Service Frequency

Scheduled train departures were obtained for the October 15, 2024 service date.

Three analytical periods were defined:

| Service period | Time |
|---|---|
| AM Peak | 7:00 AM–10:00 AM |
| Midday | 12:00 PM–3:00 PM |
| PM Peak | 4:00 PM–7:00 PM |

These periods are research-defined analytical windows rather than official MTA peak-period classifications.

A total of 113,708 scheduled stop departures were retained across the three periods.

All retained departure records were successfully matched to the station inventory.

Scheduled service frequency was calculated by dividing the number of departures within each period by three hours.

Additional indicators include:

- Average frequency across the nine selected hours.
- Average peak-period frequency.
- Midday-to-peak frequency ratio.
- Percentage reduction in midday service.

Frequency indicators represent combined scheduled departures across routes and directions at each station complex. They do not represent individual route headways, observed train arrivals, passenger capacity, or service reliability.

## 9. Standardized Fare Affordability

The historical subway base fare applicable in October 2024 was $2.90.

The standardized commuting scenario assumes:

- One full-fare commuter per household.
- Two paid subway trips per workday.
- Twenty-two workdays per month.
- Twelve standardized commuting months per year.

The resulting standardized monthly subway expenditure is $127.60, equivalent to $1,531.20 annually.

Fare burden is calculated as standardized annual subway expenditure divided by median annual household income, multiplied by 100.

This indicator excludes discounted fares, Fair Fares NYC, unlimited passes, OMNY fare caps, and additional non-work trips.

It represents a standardized affordability scenario rather than observed household transportation expenditure.

Because the standardized fare is constant across census tracts, the resulting fare burden is mathematically determined by median household income.

Source: Metropolitan Transportation Authority, New Fare Information, effective August 20, 2023.

https://www.mta.info/document/118601

## 10. Dataset Integration

Socioeconomic indicators were joined to census tract polygons using unique census tract GEOIDs.

Scheduled frequency and ridership indicators were integrated using station-complex identifiers and transit mode.

Operational indicators were subsequently joined to station and entrance point layers.

Station-complex operational values are repeated across constituent station and entrance records. Network-wide operational statistics must therefore be calculated using the station-complex dataset to avoid double counting.

## 11. Processed Research Datasets

| Dataset | Records |
|---|---:|
| Socioeconomic indicators | 2,325 |
| Station-complex indicators | 445 |
| Service frequency – long format | 1,335 |
| Service frequency – wide format | 445 |
| Weekday ridership | 426 |
| Cleaned station inventory | 496 |
| Cleaned entrance inventory | 2,120 |

The spatial GeoPackage contains:

| Spatial layer | Features |
|---|---:|
| census_tracts_equity | 2,325 |
| stations_equity | 496 |
| entrances_equity | 2,072 |

All three spatial layers use EPSG:2263.

## 12. Export Validation

All seven processed CSV files and three GeoPackage layers were reimported and compared against their original R objects.

Validation confirmed the preservation of:

- Dataset dimensions.
- Attribute values.
- Geographic identifiers.
- Coordinate reference systems.
- Spatial coordinates.
- Binary geometry representations.
- Important research totals.

All exported spatial layers contain zero invalid or empty geometries.

The GeoPackage CRS description differed from the original R input string, but independent CRS, coordinate, and binary geometry comparisons confirmed equivalence.

## 13. Methodological Limitations

The research is subject to several limitations:

- ACS estimates represent five-year survey estimates and contain sampling uncertainty.
- Median household income does not describe the complete distribution of household incomes within each tract.
- Income quartiles contain approximately equal numbers of tracts, rather than equal numbers of residents or households.
- Scheduled service frequency does not measure actual service performance.
- Ridership reflects recorded demand rather than unmet transportation demand.
- Station-complex departure counts do not directly measure train capacity.
- Staten Island Railway ridership coverage is incomplete.
- Standardized fare burden does not measure actual household transportation spending.
- Long urban rail commute indicators include subway, elevated rail, light rail, streetcar, and trolley commuting.
- Differences in the reference dates of source datasets may introduce temporal inconsistencies.
- Census tract-level associations cannot establish individual-level experiences or causal relationships.

Subsequent geographic accessibility analysis will distinguish straight-line proximity from actual pedestrian network accessibility.

## 14. Software and Reproducibility

The analysis was conducted using R and RStudio.

| R package | Version |
|---|---|
| tidyverse | 2.0.0 |
| janitor | 2.2.1 |
| tidycensus | 2.0.0 |
| sf | 1.1.3 |
| tigris | 2.3.0 |
| lubridate | 1.9.5 |

Package versions are recorded separately in `documentation/package_versions.csv`.

Raw datasets, processing scripts, processed datasets, and methodological documentation are maintained within the project GitHub repository.

AI assistance was used to support code development, debugging, methodological discussion, validation procedures, and documentation drafting. The author executed and reviewed the research workflow.