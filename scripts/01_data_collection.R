# ============================================================
# Project: Mind the Gap
# A Multidimensional Analysis of Transportation Equity
# in New York City's Subway Network
#
# Author: Manfred Yuen
# Course: URPL 1620 - Data Analysis, Mapping, and Storytelling
# Institution: NYU Wagner
# Date: December 2, 2026
#
# Script: 01_data_collection.R
# Purpose: Retrieve and store original research datasets.
# ============================================================

# 1. Load required packages ----------------------------------

library(tidyverse)
library(janitor)
library(tidycensus)
library(sf)

# 2. MTA Subway Stations -------------------------------------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Stations/39hk-dx4f

# Retrieve station records through the NY State Open Data API.
# Set the record limit to 5,000 to retrieve the station inventory.
# Import columns as characters to preserve station identifiers.

stations <- read_csv("https://data.ny.gov/resource/39hk-dx4f.csv?$limit=5000",
  col_types = cols(.default = col_character()))

# 3. Preliminary dataset inspection -------------------------

# Examine the number of rows and columns.
dim(stations)

# Examine variable names.
names(stations)

# Examine the dataset structure.
glimpse(stations)

# Open the dataset in the RStudio data viewer.
View(stations)

# 4. Save MTA Subway Stations data --------------------------

# Save the imported dataset without modifying its values.
# Preliminary inspection identified 496 rows and 19 columns.
# Data cleaning and validation will be conducted separately.

write_csv(stations, "data_raw/mta_subway_stations.csv")

# Verify that the CSV file was successfully created.

file.exists("data_raw/mta_subway_stations.csv")

# 5. MTA Subway Entrances and Exits -------------------------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Entrances-and-Exits-2024/i9wp-a4ja

# Retrieve subway entrance and exit records through the API.
# Set the record limit to 10,000 to retrieve the inventory.
# Preserve identifiers by importing columns as characters.

entrances <- read_csv("https://data.ny.gov/resource/i9wp-a4ja.csv?$limit=10000",
  col_types = cols(.default = col_character()))

# 6. Preliminary inspection of entrance data ----------------

# Examine the number of rows and columns.
dim(entrances)

# Examine variable names.
names(entrances)

# Examine the dataset structure.
glimpse(entrances)

# Open the dataset in the RStudio data viewer.
View(entrances)

# 7. Save MTA Subway Entrances and Exits data ---------------

# Save the original imported dataset.
# Preliminary inspection identified 2,120 rows and 15 columns.
# Data cleaning and validation will be conducted separately.

write_csv(entrances, "data_raw/mta_subway_entrances.csv")

# Verify that the CSV file was successfully created.

file.exists("data_raw/mta_subway_entrances.csv")

# 8. NYC Census Tract Boundaries ----------------------------

# Source: NYC Department of City Planning (DCP)
# https://data.cityofnewyork.us/City-Government/2020-Census-Tracts/63ge-mke6

# Retrieve census tract boundaries in GeoJSON format.
# Use st_read() to import geographic polygon features.

tracts <- st_read("https://data.cityofnewyork.us/resource/63ge-mke6.geojson?$limit=5000")

# 9. Preliminary inspection of census tract data ------------

# Examine the number of rows and columns.
dim(tracts)

# Examine variable names.
names(tracts)

# Examine the dataset structure.
glimpse(tracts)

# Identify the coordinate reference system.
st_crs(tracts)

# Identify the geographic geometry types.
unique(st_geometry_type(tracts))

# Preview the census tract boundaries.
plot(st_geometry(tracts))

# 10. Save NYC Census Tract Boundaries ----------------------

# Save the imported spatial dataset in GeoJSON format.
# Preliminary inspection identified 2,325 features,
# 13 attribute fields, and one geometry column.
# Original CRS: WGS 84 (EPSG:4326).
# Geometry type: MULTIPOLYGON.
# Reprojection and spatial analysis will be conducted later.

st_write(tracts,
  "data_raw/nyc_census_tracts_2020.geojson",
  delete_dsn = TRUE)

# Verify that the spatial file was successfully created.

file.exists("data_raw/nyc_census_tracts_2020.geojson")

# 11. American Community Survey (ACS) ----------------------

# Source: United States Census Bureau
# https://data.census.gov/

# Use the 2020-2024 ACS five-year estimates to examine
# socioeconomic and demographic characteristics across
# New York City census tracts.

# Load the available ACS variables and their descriptions.

acs_variables <- load_variables(
  year = 2024,
  dataset = "acs5"
)

# Examine the variable inventory.

dim(acs_variables)
names(acs_variables)
glimpse(acs_variables)
View(acs_variables)

# 12. Identify relevant ACS variables -----------------------

# Identify Census tables relevant to transportation equity.
# Filter the official ACS variable catalogue using table codes.

acs_selected_variables <- acs_variables %>%
  filter(str_detect(name,"^B19013_|^B01003_|^B03002_|^B08201_|^B08301_|^B08134_"))

# Examine the selected variable inventory.

dim(acs_selected_variables)
names(acs_selected_variables)
glimpse(acs_selected_variables)
View(acs_selected_variables)

# 13. Verify individual ACS variable definitions ------------

# Inspect median household income variables.

acs_selected_variables %>%
  filter(str_detect(name, "^B19013_")) %>%
  select(name, label, universe)

# Inspect total population variables.

acs_selected_variables %>%
  filter(str_detect(name, "^B01003_")) %>%
  select(name, label, universe)

# Inspect race and ethnicity variables.

acs_selected_variables %>%
  filter(str_detect(name, "^B03002_")) %>%
  select(name, label, universe) %>%
  print(n = Inf, width = Inf)

# 14. Verify transportation-related ACS variables -----------

# Inspect household vehicle availability variables.

acs_selected_variables %>%
  filter(str_detect(name, "^B08201_")) %>%
  select(name, label, universe) %>%
  print(n = Inf, width = Inf)

# Inspect means of transportation to work.

acs_selected_variables %>%
  filter(str_detect(name, "^B08301_")) %>%
  select(name, label, universe) %>%
  print(n = Inf, width = Inf)

# Inspect commute duration by transportation mode.

acs_selected_variables %>%
  filter(str_detect(name, "^B08134_")) %>%
  select(name, label, universe) %>%
  print(n = Inf, width = Inf)

# 15. Define final ACS research variables -------------------

# Source: United States Census Bureau
# 2020-2024 American Community Survey five-year estimates
# https://data.census.gov/

# Assign descriptive names to verified Census variable codes
# to simplify subsequent data cleaning and analysis.

acs_research_variables <- c(
  
  # Household income and population
  median_income = "B19013_001",
  total_population = "B01003_001",
  
  # Race and ethnicity
  race_total = "B03002_001",
  white_nh = "B03002_003",
  black_nh = "B03002_004",
  native_american_nh = "B03002_005",
  asian_nh = "B03002_006",
  pacific_islander_nh = "B03002_007",
  other_race_nh = "B03002_008",
  multiracial_nh = "B03002_009",
  hispanic = "B03002_012",
  
  # Household vehicle availability
  total_households = "B08201_001",
  no_vehicle = "B08201_002",
  
  # Transportation mode
  total_workers = "B08301_001",
  public_transit = "B08301_010",
  bus = "B08301_011",
  subway = "B08301_012",
  commuter_rail = "B08301_013",
  work_from_home = "B08301_021",
  
  # Commute duration
  total_commuters = "B08134_001",
  transit_commuters = "B08134_061",
  transit_45_59 = "B08134_069",
  transit_60_plus = "B08134_070",
  urban_rail_commuters = "B08134_081",
  urban_rail_45_59 = "B08134_089",
  urban_rail_60_plus = "B08134_090"
)

# Inspect the final research variable list.

acs_research_variables
length(acs_research_variables)

# 16. Download NYC census tract ACS estimates ---------------

# Source: United States Census Bureau
# 2020-2024 American Community Survey five-year estimates
# https://data.census.gov/

# Retrieve socioeconomic, demographic, and transportation
# characteristics for census tracts across all five
# boroughs of New York City.

acs_nyc <- get_acs(
  geography = "tract",
  variables = acs_research_variables,
  state = "NY",
  county = c("Bronx", "Kings", "New York", 
             "Queens", "Richmond"),
  year = 2024,
  survey = "acs5",
  output = "wide",
  geometry = FALSE
)

# Examine the downloaded ACS dataset.

dim(acs_nyc)
names(acs_nyc)
glimpse(acs_nyc)
View(acs_nyc)

# 17. Save original ACS dataset -----------------------------

# Preserve the original ACS estimates and margins of error
# before performing data cleaning or spatial joins.

write_csv(acs_nyc,
  "data_raw/nyc_acs_2024.csv")

# Preserve the verified Census variable metadata
# for research documentation and reproducibility.

write_csv(acs_selected_variables,
  "references/acs_variable_metadata_2024.csv")

# Confirm that both files have been saved successfully.

file.exists("data_raw/nyc_acs_2024.csv")

file.exists("references/acs_variable_metadata_2024.csv")

# 18. MTA Subway Hourly Ridership ----------------------------

# Source: Metropolitan Transportation Authority (MTA)
# MTA Subway Hourly Ridership: 2020-2024
# https://data.ny.gov/Transportation/MTA-Subway-Hourly-Ridership-2020-2024/wujg-7c2s

# Retrieve a preliminary sample of 100 records through
# the New York State Open Data API.

# Import all columns as character data during preliminary
# inspection to preserve identifiers and original values.

ridership_sample <- read_csv(
  "https://data.ny.gov/resource/wujg-7c2s.csv?$limit=100",
  col_types = cols(.default = col_character()))

# Examine the preliminary dataset.

dim(ridership_sample)
names(ridership_sample)
glimpse(ridership_sample)
View(ridership_sample)

# 19. Preliminary ridership data validation ----------------

# Examine transportation modes.

ridership_sample %>%
  count(transit_mode)

# Examine payment methods.

ridership_sample %>%
  count(payment_method)

# Examine fare categories.

ridership_sample %>%
  count(fare_class_category, sort = TRUE)

# Count unique station complex identifiers.

n_distinct(ridership_sample$station_complex_id)

# Check for missing values in each column.

colSums(is.na(ridership_sample))

# Identify station complex identifiers that do not
# match the MTA subway station inventory.

ridership_sample %>%
  distinct(station_complex_id) %>%
  anti_join(
    stations,
    by = c("station_complex_id" = "complex_id"))

# 20. Retrieve daily ridership for a test date ---------------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Hourly-Ridership-2020-2024/wujg-7c2s

# Aggregate hourly ridership records by station complex
# for October 15, 2024, directly through the API.

ridership_query <- paste(
  "SELECT station_complex_id,",
  "station_complex, borough, transit_mode,",
  "SUM(ridership) AS total_ridership",
  "WHERE transit_timestamp >= '2024-10-15T00:00:00'",
  "AND transit_timestamp < '2024-10-16T00:00:00'",
  "GROUP BY station_complex_id,",
  "station_complex, borough, transit_mode")

# Construct the API request URL.

ridership_url <- paste0(
  "https://data.ny.gov/resource/wujg-7c2s.csv?$query=",
  URLencode(ridership_query, reserved = TRUE))

# Import the aggregated daily ridership data.

ridership_daily_test <- read_csv(
  ridership_url,
  col_types = cols(
    .default = col_character(),
    total_ridership = col_double()))

# Examine the imported dataset.

dim(ridership_daily_test)
names(ridership_daily_test)
glimpse(ridership_daily_test)
View(ridership_daily_test)

# 21. Inspect aggregated daily ridership --------------------

# Examine the number of records by transportation mode.

ridership_daily_test %>%
  count(transit_mode)

# Count unique station complex identifiers.

n_distinct(ridership_daily_test$station_complex_id)

# Check for missing values.

colSums(is.na(ridership_daily_test))

# Identify repeated station complex identifiers
# within each transportation mode.

ridership_daily_test %>%
  count(station_complex_id, transit_mode) %>%
  filter(n > 1)

# Identify the ten busiest subway station complexes.

ridership_daily_test %>%
  filter(transit_mode == "subway") %>%
  arrange(desc(total_ridership)) %>%
  head(10)

# Identify station complexes that do not match
# the MTA subway station inventory.

ridership_daily_test %>%
  anti_join(
    stations,
    by = c("station_complex_id" = "complex_id"))

# 22. Retrieve October 2024 ridership data ------------------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Hourly-Ridership-2020-2024/wujg-7c2s

# Retrieve daily ridership totals for each station complex
# between October 1 and October 31, 2024.

# Aggregate hourly records directly through the API
# to reduce the size of the downloaded dataset.

ridership_month_query <- paste(
  "SELECT date_trunc_ymd(transit_timestamp) AS service_date,",
  "station_complex_id, station_complex,",
  "borough, transit_mode,",
  "SUM(ridership) AS total_ridership",
  "WHERE transit_timestamp >= '2024-10-01T00:00:00'",
  "AND transit_timestamp < '2024-11-01T00:00:00'",
  "GROUP BY date_trunc_ymd(transit_timestamp),",
  "station_complex_id, station_complex,",
  "borough, transit_mode",
  "ORDER BY service_date, station_complex_id",
  "LIMIT 50000")

# Construct the API request URL.

ridership_month_url <- paste0("https://data.ny.gov/resource/wujg-7c2s.csv?$query=",
  URLencode(ridership_month_query, reserved = TRUE))

# Import the aggregated monthly dataset.

ridership_october <- read_csv(
  ridership_month_url,
  col_types = cols(
    .default = col_character(),
    total_ridership = col_double()))

# Examine the downloaded dataset.

dim(ridership_october)
names(ridership_october)
glimpse(ridership_october)
View(ridership_october)

# 23. Validate October 2024 ridership data ------------------

# Count the number of unique observation dates.

n_distinct(ridership_october$service_date)

# Examine the earliest and latest observation dates.

min(ridership_october$service_date)
max(ridership_october$service_date)

# Count unique station complex identifiers.

n_distinct(ridership_october$station_complex_id)

# Examine the number of records by transportation mode.

ridership_october %>%
  count(transit_mode)

# Check for missing values.

colSums(is.na(ridership_october))

# Check for duplicate daily station complex records.

ridership_october %>%
  count(service_date, station_complex_id, transit_mode) %>%
  filter(n > 1)

# Check for negative ridership values.

ridership_october %>%
  filter(total_ridership < 0)

# Identify unmatched station complex identifiers.

ridership_october %>%
  distinct(station_complex_id, station_complex, transit_mode) %>%
  anti_join(stations,
    by = c("station_complex_id" = "complex_id"))

# Examine the number of observations for each date.

ridership_october %>%
  count(service_date)

# Calculate total daily subway ridership.

ridership_october %>%
  filter(transit_mode == "subway") %>%
  group_by(service_date) %>%
  summarize(daily_ridership = sum(total_ridership))

# 24. Save October 2024 ridership data ----------------------

# Preserve the original aggregated API extract before
# performing additional data cleaning and analysis.

write_csv(ridership_october,
  "data_raw/mta_ridership_october_2024.csv")

# Verify that the file was successfully saved.

file.exists("data_raw/mta_ridership_october_2024.csv")