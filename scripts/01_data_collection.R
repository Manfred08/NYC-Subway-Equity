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

# 25. MTA Subway Service Schedules --------------------------

# Source: Metropolitan Transportation Authority (MTA)
# MTA Subway Schedules: 2025
# https://data.ny.gov/Transportation/MTA-Subway-Schedules-2025/q9nv-uegs

# Retrieve a preliminary sample of 100 schedule records
# through the New York State Open Data API.

# Preserve all variables as character data during
# preliminary inspection.

schedules_sample <- read_csv("https://data.ny.gov/resource/q9nv-uegs.csv?$limit=100",
  col_types = cols(.default = col_character()))

# Examine the preliminary dataset.

dim(schedules_sample)
names(schedules_sample)
glimpse(schedules_sample)
View(schedules_sample)

# 26. Preliminary schedule data validation -----------------

# Examine revenue service classifications.

schedules_sample %>%
  count(revenue_service)

# Examine service codes.

schedules_sample %>%
  count(service_code)

# Examine subway lines and directions.

schedules_sample %>%
  count(line, direction)

# Examine schedule file classifications.

schedules_sample %>%
  count(supplement_schedule_number,
    schedule_file_number)

# Count unique GTFS stop identifiers.

n_distinct(schedules_sample$gtfs_stop_id)

# Check for missing values.

colSums(is.na(schedules_sample))

# Identify GTFS stop identifiers that do not
# match the MTA subway station inventory.

schedules_sample %>%
  distinct(gtfs_stop_id, line, direction) %>%
  anti_join(stations,
    by = "gtfs_stop_id")

# Examine records without departure times.

schedules_sample %>%
  filter(is.na(departure_time)) %>%
  select(train_id,
    line,
    gtfs_stop_id,
    arrival_time,
    departure_time,
    revenue_service)
# 27. Investigate weekday schedule classifications ----------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Schedules-2025/q9nv-uegs

# Select Tuesday, October 14, 2025, as a preliminary
# weekday for examining scheduled subway service.

# Aggregate records by service code, supplemental
# schedule number, schedule file number, and
# revenue service classification.

schedule_test_query <- paste(
  "SELECT service_code,",
  "supplement_schedule_number,",
  "schedule_file_number,",
  "revenue_service,",
  "COUNT(*) AS records",
  "WHERE service_date = '2025-10-14T00:00:00'",
  "GROUP BY service_code,",
  "supplement_schedule_number,",
  "schedule_file_number,",
  "revenue_service",
  "ORDER BY records DESC")

# Construct the API request URL.

schedule_test_url <- paste0(
  "https://data.ny.gov/resource/q9nv-uegs.csv?$query=",
  URLencode(schedule_test_query, reserved = TRUE))

# Import the aggregated schedule records.

schedule_test <- read_csv(
  schedule_test_url,
  col_types = cols(
    .default = col_character(),
    records = col_double()))

# Examine the resulting dataset.

dim(schedule_test)
names(schedule_test)
glimpse(schedule_test)
View(schedule_test)

# Calculate the total number of underlying records.

sum(schedule_test$records)

# Examine the distribution of service codes.

schedule_test %>%
  group_by(service_code) %>%
  summarize(total_records = sum(records))

# 28. Investigate schedule classifications by subway line ----

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Schedules-2025/q9nv-uegs

# Examine the distribution of schedule files across
# individual subway lines on October 14, 2025.

# Restrict the query to revenue service code 1
# as a preliminary passenger-service filter.

schedule_line_query <- paste(
  "SELECT line,",
  "supplement_schedule_number,",
  "schedule_file_number,",
  "COUNT(*) AS records",
  "WHERE service_date = '2025-10-14T00:00:00'",
  "AND revenue_service = '1'",
  "GROUP BY line,",
  "supplement_schedule_number,",
  "schedule_file_number",
  "ORDER BY line, records DESC")

# Construct the API request URL.

schedule_line_url <- paste0("https://data.ny.gov/resource/q9nv-uegs.csv?$query=",
  URLencode(schedule_line_query, reserved = TRUE))

# Import the aggregated schedule classifications.

schedule_lines <- read_csv(
  schedule_line_url,
  col_types = cols(
    .default = col_character(),
    records = col_double()))

# Examine the resulting dataset.

dim(schedule_lines)
names(schedule_lines)
glimpse(schedule_lines)
View(schedule_lines)

# Count schedule classifications for each subway line.

schedule_lines %>%
  count(line, sort = TRUE)

# Calculate total stop-level records for each line.

schedule_lines %>%
  group_by(line) %>%
  summarize(total_records = sum(records)) %>%
  arrange(desc(total_records))

# 29. Investigate the 2024 subway schedule dataset -----------

# Source: Metropolitan Transportation Authority (MTA)
# MTA Subway Schedules: 2024
# https://data.ny.gov/Transportation/MTA-Subway-Schedules-2024/ebrw-j62c

# Following preliminary exploration of the 2025 dataset,
# the 2024 dataset was identified as a more appropriate
# source for temporal consistency with October 2024
# ridership and 2020-2024 ACS estimates.

# Retrieve a preliminary sample of 100 records.

schedules_2024_sample <- read_csv("https://data.ny.gov/resource/ebrw-j62c.csv?$limit=100",
  col_types = cols(.default = col_character()))

# Examine the dataset structure.

dim(schedules_2024_sample)
names(schedules_2024_sample)
glimpse(schedules_2024_sample)

# Compare the variable names with the 2025 dataset.

identical(names(schedules_2024_sample),
  names(schedules_sample))

View(schedules_2024_sample)

# 30. Investigate October 2024 schedule classifications -----

# Source: Metropolitan Transportation Authority (MTA)
# MTA Subway Schedules: 2024
# https://data.ny.gov/Transportation/MTA-Subway-Schedules-2024/ebrw-j62c

# Select Tuesday, October 15, 2024, to maintain
# temporal consistency with the daily ridership test.

# Examine schedule classifications by subway line,
# service code, supplemental schedule number,
# schedule file number, and revenue service.

schedule_2024_query <- paste(
  "SELECT line,",
  "service_code,",
  "supplement_schedule_number,",
  "schedule_file_number,",
  "revenue_service,",
  "COUNT(*) AS records",
  "WHERE service_date = '2024-10-15T00:00:00'",
  "GROUP BY line, service_code,",
  "supplement_schedule_number,",
  "schedule_file_number, revenue_service",
  "ORDER BY line, records DESC")

# Construct the API request URL.

schedule_2024_url <- paste0("https://data.ny.gov/resource/ebrw-j62c.csv?$query=",
  URLencode(schedule_2024_query, reserved = TRUE))

# Import the aggregated schedule classifications.

schedule_2024_test <- read_csv(
  schedule_2024_url,
  col_types = cols(.default = col_character(),
    records = col_double()))

# Examine the resulting dataset.

dim(schedule_2024_test)
names(schedule_2024_test)
glimpse(schedule_2024_test)
View(schedule_2024_test)

# Calculate the total number of underlying records.

sum(schedule_2024_test$records)

# Examine service code classifications.

schedule_2024_test %>%
  group_by(service_code) %>%
  summarize(total_records = sum(records))

# Examine revenue service classifications.

schedule_2024_test %>%
  group_by(revenue_service) %>%
  summarize(total_records = sum(records))

# Count unique subway line identifiers.

n_distinct(schedule_2024_test$line)

# Examine passenger-service schedule files
# for each subway line.

schedule_2024_test %>%
  filter(revenue_service == "1") %>%
  count(line, sort = TRUE) %>%
  print(n = Inf)

# Calculate passenger-service stop-level
# records for each subway line.

schedule_2024_test %>%
  filter(revenue_service == "1") %>%
  group_by(line) %>%
  summarize(total_records = sum(records)) %>%
  arrange(desc(total_records)) %>%
  print(n = Inf)

# Check for missing values.

colSums(is.na(schedule_2024_test))

# 31. Collect October 2024 scheduled departures -------------

# Source: Metropolitan Transportation Authority (MTA)
# MTA Subway Schedules: 2024
# https://data.ny.gov/Transportation/MTA-Subway-Schedules-2024/ebrw-j62c

# Retrieve scheduled passenger-service departures
# for Tuesday, October 15, 2024.

# Retain the variables necessary for identifying
# train trips, stations, directions, departure times,
# and potentially overlapping schedule files.

# Exclude non-revenue service records and records
# without scheduled departure times.

schedule_departures_query <- paste(
  "SELECT service_date,",
  "service_code,",
  "train_id,",
  "line,",
  "trip_line,",
  "direction,",
  "stop_order,",
  "gtfs_stop_id,",
  "departure_time,",
  "date_difference,",
  "revenue_service,",
  "path_id,",
  "supplement_schedule_number,",
  "schedule_file_number",
  "WHERE service_date = '2024-10-15T00:00:00'",
  "AND revenue_service = '1'",
  "AND departure_time IS NOT NULL",
  "ORDER BY line, train_id, stop_order",
  "LIMIT 300000")

# Construct the API request URL.

schedule_departures_url <- paste0(
  "https://data.ny.gov/resource/ebrw-j62c.csv?$query=",
  URLencode(schedule_departures_query, reserved = TRUE))

# Import scheduled departure records.

schedule_departures <- read_csv(schedule_departures_url,
  col_types = cols(
    .default = col_character()))

# Examine the resulting dataset.

dim(schedule_departures)
names(schedule_departures)
glimpse(schedule_departures)
View(schedule_departures)

# Count unique subway line identifiers.

n_distinct(schedule_departures$line)

# Count unique GTFS stop identifiers.

n_distinct(schedule_departures$gtfs_stop_id)

# Check for missing values.

colSums(is.na(schedule_departures))

# 32. Validate scheduled departure records ------------------

# Examine service code classifications.

schedule_departures %>%
  count(service_code)

# Verify revenue service classifications.

schedule_departures %>%
  count(revenue_service)

# Examine travel directions.

schedule_departures %>%
  count(direction)

# Examine departures occurring after midnight
# relative to the scheduled service date.

schedule_departures %>%
  count(date_difference)

# Count unique train identifiers.

n_distinct(schedule_departures$train_id)

# Identify completely duplicated records.

sum(duplicated(schedule_departures))

# Identify potentially duplicated train departures
# across schedule files.

schedule_departures %>%
  count(service_date,
    line,
    train_id,
    direction,
    gtfs_stop_id,
    departure_time
  ) %>%
  filter(n > 1) %>%
  arrange(desc(n))

# Identify train-stop observations appearing
# more than once, regardless of departure time.

schedule_departures %>%
  count(service_date,
    line,
    train_id,
    direction,
    gtfs_stop_id,
    stop_order
  ) %>%
  filter(n > 1) %>%
  arrange(desc(n))

# Identify scheduled GTFS stop identifiers
# that do not match the station inventory.

schedule_departures %>%
  distinct(gtfs_stop_id) %>%
  anti_join(stations,
    by = "gtfs_stop_id")

# Examine unmatched scheduled departure records
# and their associated subway lines.

schedule_departures %>%
  anti_join(stations,
    by = "gtfs_stop_id"
  ) %>%
  count(gtfs_stop_id, line, sort = TRUE)

# Identify stations without matching
# scheduled departure records.

stations %>%
  anti_join(
    schedule_departures,
    by = "gtfs_stop_id"
  ) %>%
  select(gtfs_stop_id,
    station_id,
    complex_id,
    stop_name,
    borough,
    daytime_routes)

# 33. Investigate schedule data discrepancies ----------------

# Investigate scheduled GTFS stop identifiers
# that do not match the station inventory.

schedule_unmatched <- schedule_departures %>%
  anti_join(stations,
    by = "gtfs_stop_id")

# Examine the unmatched records.

dim(schedule_unmatched)
glimpse(schedule_unmatched)
View(schedule_unmatched)

# Examine unmatched identifiers by route,
# direction, and scheduled path.

schedule_unmatched %>%
  count(gtfs_stop_id,
    line,
    trip_line,
    direction,
    path_id,
    sort = TRUE
  ) %>%
  print(n = Inf)

# Check whether the unmatched identifiers
# appear in the subway entrance inventory.

entrances %>%
  filter(gtfs_stop_id %in% c("D23", "F10"))

# Investigate departures assigned to the
# previous calendar day.

schedule_departures %>%
  filter(date_difference == "-1") %>%
  select(service_date,
    train_id,
    line,
    direction,
    gtfs_stop_id,
    departure_time,
    date_difference
  ) %>%
  print(width = Inf)

# Examine the earliest and latest
# scheduled departure timestamps.

min(schedule_departures$departure_time)
max(schedule_departures$departure_time)

# Examine departures by calendar date.

schedule_departures %>%
  mutate(departure_date = str_sub(departure_time, 1, 10)
  ) %>%
  count(departure_date)

# 34. Preserve October 2024 schedule data -------------------

# Preserve the original API extract containing
# 228,092 scheduled passenger-service departures
# for the October 15, 2024 service day.

# Retain all records, including unmatched GTFS
# stop identifiers and date discrepancies.

# No records are removed or modified at this stage.

write_csv(schedule_departures,
  "data_raw/mta_subway_departures_2024_10_15.csv")

# Preserve aggregated schedule classifications
# for documentation and reproducibility.

write_csv(schedule_2024_test,
  "references/mta_schedule_classifications_2024_10_15.csv")

# Preserve unmatched departure records for
# subsequent investigation and documentation.

write_csv(schedule_unmatched,
  "references/mta_unmatched_schedule_stops.csv")

# Verify that all three files were successfully saved.

file.exists("data_raw/mta_subway_departures_2024_10_15.csv")

file.exists("references/mta_schedule_classifications_2024_10_15.csv")

file.exists("references/mta_unmatched_schedule_stops.csv")

# Examine the size of the main schedule data file
# in megabytes before committing to GitHub.

file.size("data_raw/mta_subway_departures_2024_10_15.csv"
) / 1024^2