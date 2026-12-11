# Financial Affordability Methodology

**Project:** Mind the Gap: Mapping Cumulative Urban Disadvantage in New York City

**Author:** Manfred Yuen

**Institution:** NYU Wagner

**Course:** URPL 1620 — Data Analysis, Mapping, and Storytelling

**Date:** December 10, 2026

## 1. Research Purpose

The financial affordability analysis examines whether individuals represented by neighborhood-level median earnings can afford subway commuting after accounting for taxes, housing and essential living expenditures.

This analysis contributes to the broader examination of cumulative urban disadvantage, integrating financial accessibility with heat vulnerability, socioeconomic inequality and subway accessibility.

## 2. Data Sources

- American Community Survey 2020–2024 five-year estimates.
- ACS B19013: Median household income.
- ACS B20002: Median individual earnings among the population aged 16 and over with earnings.
- ACS B25064: Median gross rent.
- United For ALICE 2026 New York State Report, using 2024 Household Survival Budget estimates.
- Internal Revenue Service 2024 federal income tax parameters.
- New York State and New York City 2024 income tax parameters.
- Social Security and Medicare payroll tax parameters.
- MTA 2024 subway base fare.

## 3. Standardized Individual Scenario

The analysis models a single working adult without children, residing in New York City.

Annual gross earnings are represented by census tract median individual earnings. Earnings are assumed to be employee wages for taxation purposes.

Federal, state, city and payroll taxes are estimated using 2024 tax parameters and applicable standard deductions.

Tax credits, public benefits and individualized deductions are not included.

## 4. Transportation Expenditures

The standardized subway commuting scenario assumes:

- Subway base fare: $2.90.
- Two paid trips per workday.
- Twenty-two workdays per month.
- Forty-four paid trips per month.
- Monthly transportation expenditure: $127.60.
- Annual transportation expenditure: $1,531.20.

The scenario excludes fare discounts, Fair Fares, fare-capping savings and additional non-work trips.

## 5. Essential Living Expenditures

Monthly nonhousing expenditure benchmarks are adapted from the 2024 New York State ALICE Household Survival Budget.

| Expenditure | Monthly cost |
|---|---:|
| Food | $518 |
| Healthcare | $204 |
| Technology | $129 |
| Childcare | $0 |
| Subway commuting | $127.60 |

Miscellaneous expenditures are estimated at 10% of housing and modeled nontransportation essential expenditures.

Housing expenditures are derived from census tract median gross rent, which includes applicable tenant-paid utilities.

Two housing scenarios are evaluated:

- Solo housing: 100% of median gross rent.
- Shared housing: 50% of median gross rent.

## 6. Financial Indicators

The following indicators are calculated:

- Gross earnings fare burden.
- After-tax earnings fare burden.
- Monthly essential expenditures.
- Residual income before subway fares.
- Residual income after subway fares.
- Residual fare burden.
- Budget deficit classification.

Residual fare burden is calculated only when residual income before transportation is positive.

Median residual fare burden is preferred over the mean because near-zero residual income can produce extreme percentage values.

## 7. Budget Classification

Each eligible census tract is classified into one of three categories under each housing scenario:

- Existing deficit: Residual income is negative before subway fares.
- Transit-induced deficit: Residual income is nonnegative before subway fares but negative afterward.
- Balanced or surplus: Residual income remains nonnegative after subway fares.

## 8. Analytical Coverage

The research dataset contains 2,325 census tracts.

Of these, 2,175 tracts are eligible for the financial affordability analysis, representing approximately 93.55% of all research tracts.

The remaining 150 tracts are retained in the dataset with missing affordability classifications.

## 9. Key Findings

Under the solo housing scenario, 993 eligible census tracts experience modeled budget deficits, representing approximately 45.66% of eligible tracts.

Under the shared housing scenario, 125 eligible census tracts experience modeled budget deficits, representing approximately 5.75%.

Within the lowest earnings quartile, approximately 88.15% of eligible tracts experience modeled deficits under solo housing, compared with 22.96% under shared housing.

## 10. Sensitivity Analysis

Alternative analytical samples exclude potentially upper-censored median rent estimates, observations affected by omitted New York State tax benefit recapture calculations, and both categories simultaneously.

The overall modeled deficit rate ranges from approximately 45.7% to 48.7% under solo housing and 5.75% to 6.13% under shared housing.

The concentration of modeled financial constraints in lower-earnings neighborhoods remains broadly consistent across the alternative samples.

These exclusions test sensitivity to sample composition rather than correcting the underlying estimates.

## 11. Limitations

The analysis represents standardized hypothetical budgets rather than observed individual expenditures.

Census tract median earnings and median gross rent do not necessarily describe the same individuals.

Statewide ALICE expenditure benchmarks may underestimate or overestimate actual expenditures in New York City.

The shared housing scenario assumes an equal division of median gross rent rather than observed roommate arrangements.

Potentially upper-censored rent estimates and simplified tax calculations introduce additional uncertainty.

The analysis does not explicitly account for emergency savings, debt repayments or unexpected major expenditures.

Results describe census tracts under modeled scenarios and should not be interpreted as the percentage of individual New Yorkers unable to afford transportation.

## 12. Integration with Cumulative Urban Disadvantage

Financial budget classifications will subsequently be integrated with neighborhood heat vulnerability and subway geographic accessibility indicators.

Income will be retained as an explanatory socioeconomic variable. Its overlap with the Heat Vulnerability Index and financial affordability indicators will be considered to avoid double-counting economic disadvantage.

## 13. Reproducibility

Data collection, validation, cleaning, financial calculations and sensitivity analyses are documented in:

- scripts/01_data_collection.R
- scripts/02_data_validation.R
- scripts/03_data_cleaning.R

The principal output is:

data_processed/nyc_tract_affordability_indicators.csv

The exported dataset contains 2,325 observations and 136 variables. Reimport verification confirmed equivalent data values, consistent GEOIDs and preservation of population and household totals.