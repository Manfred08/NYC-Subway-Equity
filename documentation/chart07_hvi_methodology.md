# Chart 7 - Cumulative Urban Disadvantage Across HVI Levels

## Purpose

Compare environmental exposure, economic conditions, geographic accessibility, transportation affordability and financial resilience across five NYC Heat Vulnerability Index categories.

## Source datasets

- data_processed/nyc_tract_final_indicators.csv
- data_processed/nyc_tract_validated_environmental_indicators.csv

## Heat Vulnerability Index

The HVI combines surface temperature, vegetation, air conditioning access, income and racial inequities.

- HVI 1: Lowest relative heat vulnerability.
- HVI 2: Low relative heat vulnerability.
- HVI 3: Moderate relative heat vulnerability.
- HVI 4: High relative heat vulnerability.
- HVI 5: Highest relative heat vulnerability.

HVI categories represent relative vulnerability and are not fixed temperature thresholds.

## Analytical sample

- Original census tract universe: 2,325 tracts.
- Environmental-only sample: 2,287 tracts.
- Common analytical sample: 2,154 tracts.
- Population represented by the common sample: 8,304,065.

The common analytical sample requires reliable HVI assignments, affordability eligibility, reliable temperature measurements and complete finite analytical variables.

All six main panels use the same analytical sample. The supplementary temperature distribution uses all reliably assigned HVI tracts with reliable environmental observations.

## Environmental measurements

- Observation date: September 2, 2023.
- Temperature units: Fahrenheit, as recorded in the validated environmental dataset.
- Surface and air temperature indicators were previously extracted and validated in 08_supplementary_data_integration.R.
- All 2,325 census tracts have reliable surface and air temperature observations.

Temperature observations represent a single observation date and do not reproduce the official HVI calculation.

## HVI geographic assignment

HVI classifications were assigned from ZCTAs to census tracts using the largest geographic overlap. Reliable assignments require at least 50 percent tract area overlap.

## Indicator aggregation

- Surface temperature: unweighted mean of census tract mean surface temperatures.
- Air temperature: unweighted mean of census tract mean air temperatures.
- Temperature ranges: 25th to 75th percentiles of tract mean temperatures.
- Annual personal earnings: median of census tract median annual earnings.
- Geographic disadvantage: percentage of tracts outside original half-mile subway and SIR proximity coverage.
- Subway fare burden: median modeled subway expenditure as a percentage of monthly net earnings.
- Financial deficits: percentage of tracts with negative modeled monthly balances under solo and shared housing scenarios.

## Visualization methodology

- Six panels present indicators in their original measurement units.
- HVI categories are displayed in ascending order from 1 to 5.
- Surface and air temperature panels use identical vertical scales.
- Temperature ranges represent the middle 50 percent of tract mean temperatures, not confidence intervals.
- Numerical labels use geom_text without background boxes.
- Numerical labels retain the corresponding series colors.
- All numerical labels use bottom-aligned vertical justification.
- Temperature labels are positioned one degree Fahrenheit above the upper quartile or mean, whichever is greater.
- Earnings and fare burden labels are offset by seven percent of their respective vertical axis ranges.
- Geographic accessibility and financial deficit labels are offset by eight percentage points.
- Financial deficit labels are positioned above their respective series to avoid overlap with the horizontal axis.
- Label positions are graphical adjustments and do not modify analytical values.
- The final publication chart is exported at 16 by 17 inches and 300 DPI.

## Supplementary indicators

Housing burden, median rent, monthly residual income and surface-air temperature differences are retained in the supporting datasets.

## Excluded environmental indicators

- Air heat index: physical interpretation requires further verification.
- Tree canopy: raw raster available, but validated tract-level coverage has not been confirmed.
- Cool roof coverage: raw raster available, but validated tract-level coverage has not been confirmed.
- NTA environmental attributes: withheld because of geographic attribution concerns identified in Script 08.

## Limitations

- Temperature observations represent one date rather than long-term summer conditions.
- HVI categories are ordinal classifications. Connecting lines are visual guides rather than continuous vulnerability measurements.
- Income is already an HVI component; earnings comparisons provide socioeconomic context rather than independent validation.
- Census tract statistics are unweighted unless otherwise stated.
- Population totals describe geographic sample coverage and are not analytical weights.
- Geographic accessibility uses straight-line proximity rather than pedestrian network distance.
- Financial deficits represent modeled tract-level outcomes rather than observed individual or household financial hardship.
- Group-level comparisons do not establish causation or demonstrate simultaneous disadvantage within every census tract.

## Reproducibility

All results are generated from previously validated datasets using Section 8 of scripts/10_final_visualization.R. No additional raster extraction or data acquisition is required.
