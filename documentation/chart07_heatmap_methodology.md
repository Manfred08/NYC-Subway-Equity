# Chart 7: Cumulative urban disadvantage

## 1. Analytical purpose

Compare economic, housing, geographic and financial conditions across five Heat Vulnerability Index categories.

## 2. Source dataset

data_processed/nyc_tract_final_indicators.csv

Source script: scripts/06_spatial_analysis.R

Original census tracts: 2325
Reliable HVI assignments: 2287
Affordability eligible tracts: 2175
Jointly eligible census tracts: 2154
Analytical census tracts: 2154
Population within analytical tracts: 8304065

## 3. Analytical sample

The common analytical sample requires reliable HVI assignments, eligible affordability estimates and complete financial and geographic indicators.

Joint eligibility is calculated at the tract level before aggregation to avoid overwriting the original logical eligibility variables.

Reliable HVI assignments follow the existing HVI assignment reliability indicator established in the upstream analytical scripts.

## 4. Geographic accessibility

Source variable: geographic_disadvantage

Original source indicator: limited_rail_proximity

Geographic disadvantage represents census tract representative points located more than half a mile from the original subway and Staten Island Railway entrance network.

Straight-line proximity does not represent actual pedestrian network accessibility.

## 5. Indicator aggregation

Continuous indicators are summarized using unweighted medians of tract-level estimates.

Binary indicators are summarized as percentages of analytical census tracts meeting the corresponding condition.

Housing burden represents modeled solo housing expenditure divided by monthly after-tax personal earnings.

## 6. Color normalization

Min-max normalization is conducted independently for each indicator across HVI categories.

Higher normalized values indicate greater relative disadvantage within an indicator.

Earnings and residual income indicators are reverse-normalized because lower values indicate greater relative disadvantage.

Constant indicators receive a neutral normalized value of 0.5.

Normalized values are used exclusively for visualization and are not combined into a composite disadvantage score.

## 7. Interpretation and limitations

The analysis is descriptive and does not establish causal relationships between heat vulnerability and financial hardship.

HVI includes socioeconomic and environmental components. Relationships with financial indicators should not be interpreted as independent causal effects.

Tract-level median earnings and housing costs do not necessarily represent the same individuals.

Modeled budget deficits do not represent observed household financial outcomes.

Population totals describe residents within analytical census tracts rather than individual experiences of disadvantage.

Colors cannot be compared across indicators as measures of absolute severity.

Group-level summaries do not establish that all disadvantages occur simultaneously within the same individual census tract.

## 8. Reproducibility

Main script: scripts/10_final_visualization.R

Chart section: Section 8
