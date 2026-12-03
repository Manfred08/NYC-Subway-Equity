Data Validation Notes

Project: Mind the Gap: A Multidimensional Analysis of Transportation Equity in New York City's Subway Network

Author: Manfred Yuen
Institution: NYU Wagner
Course: URPL 1620 – Data Analysis, Mapping, and Storytelling
Date: December 3, 2026

1. Purpose

Data validation was conducted before cleaning, integrating, and analyzing the research datasets to identify inconsistencies, missing observations, duplicated records, and limitations that could influence the findings.

All original datasets were preserved without modification.

2. Subway Stations and Entrances

The station inventory contains 496 records representing 493 unique station IDs and 445 station complexes. The entrance inventory contains 2,120 records covering the same 445 complexes.

Three station IDs are associated with multiple GTFS stop identifiers. These records were retained because they represent distinct service-related identifiers rather than duplicated observations.

Station complex IDs will be used for ridership analysis, GTFS stop IDs for scheduled service analysis, and entrance coordinates for geographic accessibility analysis.

3. Census Tract Boundaries and ACS Data

The NYC census tract boundary dataset contains 2,325 geographic features, while the ACS dataset contains 2,327 observations.

All geographic census tracts have corresponding ACS observations. Two unmatched ACS census tracts in Brooklyn and Queens contain zero estimated residents and households.

The geographic boundary dataset will serve as the foundation for subsequent spatial analysis.

4. Socioeconomic Data Limitations

Among the 2,325 matched census tracts:

126 have missing median household income estimates.

139 have missing income margins of error.

82 have zero estimated population.

94 have zero estimated households.

88 have zero estimated workers.

96 have zero estimated public transit commuters.

44 populated census tracts have missing income estimates.

Missing income estimates will not be replaced with zero. Census tracts will be included or excluded from individual analyses according to the availability and suitability of the required variables.

Percentages with zero denominators will be treated as undefined.

ACS margins of error will be preserved, and the upper income reporting threshold will require further verification.

5. Ridership Data Limitations

The October 2024 ridership dataset contains 13,254 observations covering subway, Staten Island Railway, and Roosevelt Island Tramway services.

The subway subset contains 13,130 observations across 424 station complexes. Fourteen station-day observations are absent across eleven complexes, all occurring during weekends.

The reasons for these absent observations have not been independently verified. Missing observations will not automatically be interpreted as zero ridership.

Average weekday ridership will be prioritized because weekday station complex coverage is complete.

Only two of the 21 Staten Island Railway station complexes have recorded ridership. Staten Island Railway ridership will therefore be considered separately from subway ridership.

Roosevelt Island Tramway observations will be excluded from the subway analysis.

6. Scheduled Service Data Limitations

The October 15, 2024 schedule dataset contains 228,092 passenger departure records.

Of these records, 228,014 successfully match the station inventory through GTFS stop identifiers, representing a matching rate of approximately 99.9658%.

Two unmatched GTFS identifiers were identified:

D23: 58 departure records associated with the Q line.

F10: 20 departure records associated with the E line.

These records will be provisionally excluded from station-level analysis unless a reliable geographic crosswalk can be established.

Scheduled departures will be analyzed using actual departure timestamps rather than relying exclusively on the date difference classification.

Three analytical periods are proposed:

Morning: 07:00–10:00

Midday: 12:00–15:00

Evening: 16:00–19:00

These periods are defined for this research and do not necessarily represent official MTA peak-period classifications.

Scheduled service represents planned operations on the selected service date rather than actual train performance, reliability, or passenger capacity.

7. Remaining Validation

Further checks will be conducted during data cleaning and spatial integration, including geographic geometry validity, coordinate accuracy, analytical denominators, and the suitability of spatial accessibility measurements.

8. Reproducibility

The validation procedures and numerical results are documented in:

scripts/02_data_validation.R

documentation/data_validation_summary.csv

documentation/dataset_matching_summary.csv

All raw datasets remain unchanged in the data_raw directory.