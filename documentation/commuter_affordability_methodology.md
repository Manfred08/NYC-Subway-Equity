# Commuter Rail Affordability Methodology

## Project

Mind the Gap: Mapping Cumulative Urban Disadvantage in New York City

Author: Manfred Yuen

NYU Wagner - URPL 1620

## 1. Analytical purpose

This supplementary analysis evaluates whether commuter rail proximity can reduce geographic disadvantage and whether additional transportation costs can offset those geographic improvements.

The original cumulative disadvantage model is preserved without modification.

## 2. Geographic accessibility

The original rail network includes NYC Subway and Staten Island Railway entrances.

The expanded network additionally includes eligible Long Island Rail Road and Metro-North Railroad station locations.

Accessibility is measured using straight-line distance from census tract representative points in EPSG:2263.

A half-mile threshold defines geographic proximity. This is not a pedestrian network distance or an observed travel time.

Commuter rail station locations and subway entrances are different types of access points.

## 3. Geographic findings

- Total census tracts: 2,325.
- Original network coverage: 1,547 tracts.
- Expanded network coverage: 1,624 tracts.
- Newly covered tracts: 77.
- Population living in newly covered tracts: 232,367.
- Newly covered Bronx tracts: 14.
- Newly covered Queens tracts: 63.
- Remaining geographically disadvantaged tracts: 701.

## 4. Transportation scenarios

| ID | Scenario |
|---|---|
| S0 | Subway baseline |
| S1 | Off-peak commuter rail tickets |
| S2 | Peak commuter rail tickets |
| S3 | Monthly commuter rail pass |
| S4 | Off-peak tickets and subway |
| S5 | Peak tickets and subway |
| S6 | Monthly pass and subway |

Transportation scenarios assume 22 commuting days and 44 one-way trips per month.

The subway baseline uses a $2.90 fare and a monthly transportation cost of $127.60.

Commuter rail scenarios use modeled historical fare parameters intended to represent 2024 fare conditions.

Historical fare tables and station eligibility assumptions require independent source verification before publication.

Monthly pass scenarios assume a Zone 1 destination. Actual trip destinations, transfer requirements and fare eligibility vary.

Annualized transportation costs represent 12 months of the modeled monthly expenditure, rather than observed annual spending.

## 5. Financial model

The model represents a single adult without children using tract-level median personal earnings and estimated after-tax income.

Solo housing assumes the full tract median gross rent. Shared housing assumes half of that gross rent.

Non-housing essential expenditure is based on the 2024 New York State ALICE single-adult budget benchmark.

Transportation expenditure is replaced under each scenario while other modeled expenses remain constant.

Miscellaneous expenditure excludes transportation costs from its calculation base, consistent with the original financial model.

Monthly residual income = net earnings - essential expenditure.

Potential monthly savings = max(monthly residual income, 0).

Monthly budget shortfall = max(-monthly residual income, 0).

## 6. Financial resilience

Potential savings are modeled residual resources, not observed household savings or actual bank account balances.

Savings thresholds of 5%, 10% and 20% of net earnings are researcher-defined sensitivity benchmarks.

They are not official poverty thresholds or universal financial adequacy standards.

Financial resilience categories:

- Financial deficit: negative residual income.
- Severe financial vulnerability: 0% to below 5%.
- Limited financial resilience: 5% to below 10%.
- Moderate financial resilience: 10% to below 20%.
- Greater financial resilience: at least 20%.

## 7. Additional income requirements

Additional income required to balance the budget equals the modeled budget shortfall.

For a target savings rate t, current net earnings Y and current residual income R:

Additional net income = max((t * Y - R) / (1 - t), 0).

This calculation treats the target as a share of the new net income and assumes essential expenditure remains fixed.

The result represents additional after-tax income, not additional gross salary.

## 8. Fare-adjusted cumulative disadvantage

The original model contains three binary indicators:

- High heat vulnerability.
- Limited geographic rail proximity.
- Modeled financial deficit.

The expanded model replaces the original geographic indicator with expanded rail network proximity.

The fare-adjusted model additionally replaces the financial deficit indicator for the 77 newly covered commuter-only tracts.

Financial indicators outside those tracts remain at the original subway budget baseline.

The S0 fare-adjusted scenario is a geographic counterfactual retaining subway transportation costs. It is not an observed commuter rail journey.

A geographic benefit is classified as offset when removal of geographic disadvantage is counterbalanced by a newly created financial deficit.

This describes the binary model outcome, not a complete welfare or cost-benefit analysis.

## 9. Missing data

- Citywide census tracts: 2,325.
- Complete cumulative disadvantage scores: 2,154.
- Incomplete cumulative disadvantage scores: 171.
- Newly covered commuter-only tracts: 77.
- Commuter-only tracts with financial data: 76.

Missing financial indicators are retained as missing values rather than replaced by zero.

Commuter-specific financial indicators are not applicable outside the 77 newly covered tracts.

## 10. Environmental indicators

The original heat vulnerability indicator is retained.

Supplementary surface and air temperature indicators are derived directly from raster data for September 2, 2023.

Temperature units are interpreted as Fahrenheit based on available metadata and numerical cross-validation.

Published NTA environmental attributes were withheld following evidence of geographic attribution inconsistencies.

Temperature measurements represent one observation date, not long-term exposure or actual pedestrian route conditions.

## 11. Principal financial findings

Among the 76 newly covered tracts with complete financial data, 36 have modeled solo-housing deficits under the subway baseline.

This increases to 43 under a monthly commuter rail pass and 48 under a monthly pass combined with subway travel.

Under the combined monthly pass and subway scenario, 61 of the 76 tracts cannot retain 10% of modeled net earnings.

Twelve newly covered tracts experience a financial deficit that offsets their geographic improvement in the binary model.

## 12. Interpretation and limitations

The analysis is descriptive and scenario-based. It does not establish causal relationships.

Tract median earnings and median rents do not necessarily describe the same individuals.

The model does not estimate the number of individuals who cannot afford transportation.

Population figures describe residents living in classified census tracts, rather than individual exposure or financial hardship.

Fare discounts, employer transportation benefits, tax credits, actual commuting patterns and individual expenditure variation are not fully represented.

The analysis does not measure service reliability, actual waiting times or complete journey accessibility.

## 13. Reproducibility

Main script: scripts/09_commuter_rail_affordability.R

Primary spatial input:

data_processed/nyc_subway_equity_supplementary.gpkg

Final spatial output:

data_processed/nyc_subway_equity_affordability.gpkg

Final tract-level analytical output:

data_processed/nyc_tract_affordability_final.csv

Final Datawrapper output:

data_processed/nyc_commuter_affordability_map.csv

CSV and GeoPackage exports are reimported and validated for record counts, geographic identifiers, attribute consistency and spatial geometry validity.

All original supplementary tract indicators are checked for preservation.

## 14. AI assistance

ChatGPT assisted with R code development, debugging, validation design and methodological documentation.

The author is responsible for reviewing the code, verifying sources, interpreting results and ensuring academic compliance.
