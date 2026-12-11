# ==========================================================
# Mind the Gap:
# A Multidimensional Analysis of Transportation Equity
# in New York City's Subway Network
#
# Author: Manfred Yuen
# Institution: New York University
# School: Robert F. Wagner Graduate School of Public Service
# Course: URPL 1620 - Data Analysis, Mapping, and Storytelling
# Semester: Fall 2026
# Date: December 3, 2026
#
# Script: 02_data_validation.R
#
# Purpose:
# Validate the completeness, consistency, and compatibility
# of the collected transportation, socioeconomic, and
# geographic datasets before data cleaning and integration.
#
# Original source datasets will remain unchanged.
# ==========================================================


# 1. Load required packages ---------------------------------

# Load packages required for data manipulation,
# validation, and spatial data analysis.

library(tidyverse)
library(janitor)
library(sf)


# 2. Verify the project working directory -------------------

# Course reference:
# Module 2 - Creating R Projects
# https://pspauster.github.io/urpl_1620_tutorials/

# Confirm that the working directory corresponds
# to the NYC-Subway-Equity RStudio project.

getwd()

# Examine the available raw datasets.

list.files("data_raw")

# Examine the available reference files.

list.files("references")

# 3. Import saved research datasets -------------------------

# Import the MTA subway station inventory.

stations <- read_csv(
  "data_raw/mta_subway_stations.csv",
  col_types = cols(.default = col_character()))

# Import the MTA subway entrance inventory.

entrances <- read_csv("data_raw/mta_subway_entrances.csv",
  col_types = cols(.default = col_character()))

# Import NYC 2020 census tract boundaries.

tracts <- st_read("data_raw/nyc_census_tracts_2020.geojson")

# Import 2020-2024 ACS socioeconomic data.
# Preserve GEOID as a character variable.

acs_nyc <- read_csv("data_raw/nyc_acs_2024.csv",
  col_types = cols(.default = col_double(),
    GEOID = col_character(),
    NAME = col_character()))

# Import October 2024 subway ridership data.

ridership_october <- read_csv("data_raw/mta_ridership_october_2024.csv",
  col_types = cols(.default = col_character(),
    total_ridership = col_double()))

# Import October 15, 2024 scheduled departures.

schedule_departures <- read_csv("data_raw/mta_subway_departures_2024_10_15.csv",
  col_types = cols(.default = col_character()))

# Import ACS variable metadata.

acs_selected_variables <- read_csv("references/acs_variable_metadata_2024.csv",
  col_types = cols(.default = col_character()))

# Import aggregated schedule classifications.

schedule_2024_test <- read_csv("references/mta_schedule_classifications_2024_10_15.csv",
  col_types = cols(.default = col_character(),
    records = col_double()))

# Import unmatched scheduled departure records.

schedule_unmatched <- read_csv("references/mta_unmatched_schedule_stops.csv",
  col_types = cols(.default = col_character()))

# 4. Verify imported dataset dimensions ---------------------

# Confirm that the imported datasets retain
# their original dimensions after being saved.

dim(stations)
dim(entrances)
dim(tracts)
dim(acs_nyc)
dim(ridership_october)
dim(schedule_departures)
dim(acs_selected_variables)
dim(schedule_2024_test)
dim(schedule_unmatched)

# Examine the census tract coordinate reference system.

st_crs(tracts)

# Check the data types of census tract identifiers.

class(tracts$geoid)
class(acs_nyc$GEOID)

# 5. Validate subway station and entrance identifiers -------

# Examine the number of unique station identifiers.

n_distinct(stations$gtfs_stop_id)
n_distinct(stations$station_id)
n_distinct(stations$complex_id)

# Examine the number of unique identifiers
# in the subway entrance inventory.

n_distinct(entrances$gtfs_stop_id)
n_distinct(entrances$station_id)
n_distinct(entrances$complex_id)

# Check for completely duplicated records.

sum(duplicated(stations))
sum(duplicated(entrances))

# 6. Validate census tract and ACS identifiers ---------------

# Remove geometry temporarily for attribute-based
# validation without modifying the original spatial data.

tract_attributes <- st_drop_geometry(tracts)

# Examine the number of unique census tract identifiers.

n_distinct(tract_attributes$geoid)
n_distinct(acs_nyc$GEOID)

# Identify missing census tract identifiers.

sum(is.na(tract_attributes$geoid))
sum(is.na(acs_nyc$GEOID))

# Examine the character length of census tract identifiers.
# Census tract GEOIDs should contain 11 digits.

tract_attributes %>%
  mutate(geoid_length = str_length(geoid)) %>%
  count(geoid_length)

acs_nyc %>%
  mutate(geoid_length = str_length(GEOID)) %>%
  count(geoid_length)

# Identify duplicated geographic identifiers.

tract_attributes %>%
  count(geoid, sort = TRUE) %>%
  filter(n > 1)

acs_nyc %>%
  count(GEOID, sort = TRUE) %>%
  filter(n > 1)

# Examine the distribution of geographic census
# tracts across the five boroughs.

tract_attributes %>%
  count(boroname, sort = TRUE)

# Identify ACS census tracts without corresponding
# geographic boundaries.

acs_unmatched <- acs_nyc %>%
  anti_join(tract_attributes,
    by = c("GEOID" = "geoid"))

# Examine the unmatched ACS observations.

dim(acs_unmatched)

acs_unmatched %>%
  select(GEOID,
    NAME,
    total_populationE,
    total_householdsE,
    median_incomeE
  ) %>%
  print(n = Inf, width = Inf)

# Identify geographic census tracts without
# corresponding ACS observations.

tracts_unmatched <- tract_attributes %>%
  anti_join(acs_nyc,
    by = c("geoid" = "GEOID"))

# Examine the unmatched geographic observations.

dim(tracts_unmatched)

tracts_unmatched %>%
  select(
    geoid,
    boroname,
    ct2020,
    ntaname) %>%
  print(n = Inf, width = Inf)

# Count successfully matched census tract observations.

tract_attributes %>%
  semi_join(
    acs_nyc,
    by = c("geoid" = "GEOID")
  ) %>%
  nrow()

# Identify repeated GTFS stop identifiers
# in the station inventory.

stations %>%
  count(gtfs_stop_id, sort = TRUE) %>%
  filter(n > 1)

# Identify repeated station identifiers.

stations %>%
  count(station_id, sort = TRUE) %>%
  filter(n > 1)

# Examine stations sharing station identifiers.

stations %>%
  group_by(station_id) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  select(gtfs_stop_id,
    station_id,
    complex_id,
    stop_name,
    borough,
    daytime_routes
  ) %>%
  arrange(station_id)

# Examine the number of station records
# within each station complex.

stations %>%
  count(complex_id, sort = TRUE) %>%
  filter(n > 1)

# Identify entrance complex identifiers
# that do not match the station inventory.

entrances %>%
  distinct(complex_id) %>%
  anti_join(stations,
    by = "complex_id")

# Identify station complexes without
# corresponding entrance records.

stations %>%
  distinct(complex_id) %>%
  anti_join(entrances,
    by = "complex_id")

# Identify missing values in both datasets.

colSums(is.na(stations))
colSums(is.na(entrances))

# 7. Investigate missing socioeconomic values ---------------

# Create a temporary ACS dataset containing only
# observations with matching geographic boundaries.

# Preserve the original ACS dataset unchanged.

acs_matched <- acs_nyc %>%
  semi_join(tract_attributes,
    by = c("GEOID" = "geoid"))

# Verify the dimensions of the matched ACS dataset.

dim(acs_matched)

# Count missing values across all ACS variables.

colSums(is.na(acs_matched))

# Examine summary statistics for key socioeconomic
# and transportation variables.

acs_matched %>%
  select(median_incomeE,
    total_populationE,
    total_householdsE,
    no_vehicleE,
    total_workersE,
    public_transitE,
    subwayE,
    transit_commutersE
  ) %>%
  summary()

# Count census tracts with zero estimated population.

acs_matched %>%
  filter(total_populationE == 0) %>%
  nrow()

# Count census tracts with zero estimated households.

acs_matched %>%
  filter(total_householdsE == 0) %>%
  nrow()

# Count census tracts with missing median
# household income estimates.

acs_matched %>%
  filter(is.na(median_incomeE)) %>%
  nrow()

# Examine census tracts with missing income estimates.

acs_matched %>%
  filter(is.na(median_incomeE)) %>%
  select(GEOID,
    NAME,
    total_populationE,
    total_householdsE,
    median_incomeE
  ) %>%
  print(n = Inf, width = Inf)

# Identify populated census tracts with
# missing household income estimates.

acs_matched %>%
  filter(total_populationE > 0,
    is.na(median_incomeE)
  ) %>%
  select(GEOID,
    NAME,
    total_populationE,
    total_householdsE
  ) %>%
  print(n = Inf, width = Inf)

# Identify census tracts with zero estimated workers.

acs_matched %>%
  filter(total_workersE == 0) %>%
  nrow()

# Identify census tracts with zero estimated
# public transportation commuters.

acs_matched %>%
  filter(transit_commutersE == 0) %>%
  nrow()

# Examine missing income estimates by borough.

acs_matched %>%
  left_join(
    tract_attributes %>%
      select(geoid, boroname),
    by = c("GEOID" = "geoid")
  ) %>%
  group_by(boroname) %>%
  summarize(total_tracts = n(),
    zero_population = sum(total_populationE == 0,
                          na.rm = TRUE),
    zero_households = sum(total_householdsE == 0,
                          na.rm = TRUE),
    missing_income = sum(is.na(median_incomeE)),
    missing_income_pct = missing_income / total_tracts * 100
  ) %>%
  arrange(desc(missing_income_pct))

# 8. Validate October 2024 ridership coverage ---------------

# Examine the structure of the ridership dataset.

dim(ridership_october)
glimpse(ridership_october)

# Check for missing values.

colSums(is.na(ridership_october))

# Check for completely duplicated records.

sum(duplicated(ridership_october))

# Examine the number of unique service dates
# and station complex identifiers.

n_distinct(ridership_october$service_date)
n_distinct(ridership_october$station_complex_id)

# Examine the beginning and end of the study period.

min(ridership_october$service_date)
max(ridership_october$service_date)

# Examine ridership records by transportation mode.

ridership_october %>%
  count(transit_mode)

# Examine unique station complexes by mode.

ridership_october %>%
  group_by(transit_mode) %>%
  summarize(unique_complexes = n_distinct(station_complex_id),
    total_records = n())

# Identify duplicated daily station complex observations.

ridership_october %>%
  count(service_date,
    station_complex_id,
    transit_mode
  ) %>%
  filter(n > 1)

# Identify negative ridership observations.

ridership_october %>%
  filter(total_ridership < 0)

# Identify zero ridership observations.

ridership_october %>%
  filter(total_ridership == 0)

# Examine daily station complex coverage by mode.

ridership_october %>%
  group_by(service_date, transit_mode) %>%
  summarize(station_complexes = n_distinct(station_complex_id),
    .groups = "drop"
  ) %>%
  print(n = Inf)

# Identify station complexes with fewer than
# 31 days of recorded ridership.

ridership_october %>%
  group_by(station_complex_id,
    station_complex,
    transit_mode
  ) %>%
  summarize(recorded_days = n_distinct(service_date),
    .groups = "drop"
  ) %>%
  filter(recorded_days < 31) %>%
  arrange(recorded_days) %>%
  print(n = Inf, width = Inf)

# Identify ridership station complexes without
# corresponding station inventory identifiers.

ridership_october %>%
  distinct(station_complex_id,
    station_complex,
    transit_mode
  ) %>%
  anti_join(stations,
    by = c("station_complex_id" = "complex_id"))

# Identify station inventory complexes without
# corresponding ridership observations.

stations %>%
  anti_join(ridership_october,
    by = c("complex_id" = "station_complex_id")
  ) %>%
  select(complex_id,
    stop_name,
    borough,
    daytime_routes
  ) %>%
  distinct() %>%
  print(n = Inf, width = Inf)

# 9. Validate subway schedule compatibility -----------------

# Examine the dimensions and structure
# of the scheduled departure dataset.

dim(schedule_departures)
glimpse(schedule_departures)

# Check for missing values and duplicated records.

colSums(is.na(schedule_departures))
sum(duplicated(schedule_departures))

# Verify the service date and service classification.

schedule_departures %>%
  count(service_date, service_code, revenue_service)

# Examine scheduled departures by direction.

schedule_departures %>%
  count(direction)

# Examine scheduled departures by subway line.

schedule_departures %>%
  count(line, sort = TRUE) %>%
  print(n = Inf)

# Examine unique train and GTFS stop identifiers.

n_distinct(schedule_departures$train_id)
n_distinct(schedule_departures$gtfs_stop_id)

# Identify duplicated scheduled departure observations.

schedule_departures %>%
  count(service_date,
    line,
    train_id,
    direction,
    gtfs_stop_id,
    departure_time
  ) %>%
  filter(n > 1)

# Identify scheduled departures without matching
# GTFS stop identifiers in the station inventory.

schedule_unmatched_check <- schedule_departures %>%
  anti_join(stations,
    by = "gtfs_stop_id")

dim(schedule_unmatched_check)

schedule_unmatched_check %>%
  count(gtfs_stop_id, line, sort = TRUE)

# Identify station GTFS identifiers without
# corresponding scheduled departure observations.

stations %>%
  anti_join(
    schedule_departures,
    by = "gtfs_stop_id"
  ) %>%
  select(gtfs_stop_id,
    station_id,
    complex_id,
    stop_name,
    daytime_routes)

# Count scheduled departures with matching
# station inventory identifiers.

schedule_matched <- schedule_departures %>%
  semi_join(stations,
    by = "gtfs_stop_id")

dim(schedule_matched)

# Calculate the percentage of successfully
# matched scheduled departure records.

nrow(schedule_matched) /
  nrow(schedule_departures) * 100

# Examine the date range of departure timestamps.

min(schedule_departures$departure_time)
max(schedule_departures$departure_time)

# Examine departures by actual calendar date.

schedule_departures %>%
  mutate(departure_date = str_sub(departure_time, 1, 10)
  ) %>%
  count(departure_date)

# Examine the date difference classification.

schedule_departures %>%
  count(date_difference)

# 10. Document data validation findings ---------------------

# Create a summary of the validated research datasets.

validation_summary <- tibble(dataset = c("MTA subway stations",
    "MTA subway entrances",
    "NYC census tract boundaries",
    "ACS socioeconomic data",
    "October 2024 ridership",
    "October 15, 2024 scheduled departures"),
  
  records = c(nrow(stations),
    nrow(entrances),
    nrow(tracts),
    nrow(acs_nyc),
    nrow(ridership_october),
    nrow(schedule_departures)),
  
  variables = c(ncol(stations),
    ncol(entrances),
    ncol(tracts),
    ncol(acs_nyc),
    ncol(ridership_october),
    ncol(schedule_departures)),
  
  duplicated_records = c(sum(duplicated(stations)),
    sum(duplicated(entrances)),
    sum(duplicated(tract_attributes)),
    sum(duplicated(acs_nyc)),
    sum(duplicated(ridership_october)),
    sum(duplicated(schedule_departures))))

# Examine the validation summary.

print(validation_summary, width = Inf)

# Create a summary of dataset matching results.

matching_summary <- tibble(validation = c("Station complexes matched to entrances",
    "Census boundaries matched to ACS",
    "ACS observations matched to boundaries",
    "Scheduled departures matched to stations"),
  
  total_records = c(n_distinct(stations$complex_id),
    nrow(tracts),
    nrow(acs_nyc),
    nrow(schedule_departures)),
  
  matched_records = c(n_distinct(stations %>%
        semi_join(entrances, by = "complex_id") %>%
        pull(complex_id)),
    nrow(tracts) - nrow(tracts_unmatched),
    nrow(acs_matched),
    nrow(schedule_matched))
) %>%
  mutate(unmatched_records = total_records - matched_records,
    matching_pct = round(matched_records / total_records * 100, 4))

# Examine the matching summary.

print(matching_summary, width = Inf)

# Export the validation summaries.

write_csv(validation_summary,
  "documentation/data_validation_summary.csv")

write_csv(matching_summary,
  "documentation/dataset_matching_summary.csv")

# Confirm that both documentation files exist.

file.exists("documentation/data_validation_summary.csv")

file.exists("documentation/dataset_matching_summary.csv")

# 11. Validate additional ACS personal earnings data --------

# A. Import the additional raw personal earnings dataset.

acs_earnings <- read_csv("data_raw/nyc_acs_personal_earnings_2024.csv",
                         col_types = cols(GEOID = col_character(),
                                          NAME = col_character(),
                                          median_earningsE = col_double(),
                                          median_earningsM = col_double()))


# B. Import census tract identifiers from raw boundaries.

tracts_socioeconomic <- sf::st_read(
  "data_raw/nyc_census_tracts_2020.geojson",
  quiet = TRUE) %>%
  sf::st_drop_geometry() %>%
  select(geoid)


# C. Verify the imported datasets.

dim(acs_earnings)

dim(tracts_socioeconomic)

problems(acs_earnings)

tracts_socioeconomic %>%
  summarize(
    total_tracts = n(),
    unique_geoids = n_distinct(geoid),
    missing_geoids = sum(is.na(geoid)))


# D. Identify earnings records outside the research boundaries.

earnings_unmatched <- acs_earnings %>%
  anti_join(tracts_socioeconomic,
            by = c("GEOID" = "geoid"))

print(earnings_unmatched, width = Inf)


# E. Identify research tracts without a matching earnings record.

tracts_unmatched_earnings <- tracts_socioeconomic %>%
  anti_join(acs_earnings,
            by = c("geoid" = "GEOID"))

nrow(tracts_unmatched_earnings)


# F. Calculate the geographic matching rate.

earnings_matching_rate <- (1 - nrow(tracts_unmatched_earnings) /
                             nrow(tracts_socioeconomic)) * 100

print(earnings_matching_rate)

# 12. Validate Heat Vulnerability Index datasets --------

# Import raw datasets

hvi_raw <- read_csv(
  "data_raw/nyc_heat_vulnerability_index.csv",
  col_types = cols(.default = col_character())
) %>%
  janitor::clean_names()

zcta_raw <- sf::st_read(
  "data_raw/nyc_zcta_boundaries_2020.shp",
  quiet = TRUE)

# Inspect identifiers and variables

names(hvi_raw)

names(zcta_raw)

head(hvi_raw)

head(zcta_raw %>% sf::st_drop_geometry())

# Check dimensions

dim(hvi_raw)

dim(zcta_raw)

# Check missing values

colSums(is.na(hvi_raw))

# Check duplicate records

sum(duplicated(hvi_raw))

sum(duplicated(zcta_raw$zcta5))

# Check spatial geometry

table(sf::st_geometry_type(zcta_raw))

sum(!sf::st_is_valid(zcta_raw))

sum(sf::st_is_empty(zcta_raw))

sf::st_crs(zcta_raw)$epsg