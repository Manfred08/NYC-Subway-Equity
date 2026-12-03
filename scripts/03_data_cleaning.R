# ==========================================================
# Mind the Gap: A Multidimensional Analysis of
# Transportation Equity in New York City's Subway Network
#
# Author: Manfred Yuen
# Institution: NYU Wagner
# Course: URPL 1620 - Data Analysis, Mapping, and Storytelling
# Semester: Fall 2026
# Date: December 3, 2026
#
# Script: 03_data_cleaning.R
#
# Purpose:
# Clean, transform, and integrate the validated research
# datasets to prepare for statistical and spatial analysis.
#
# Original raw datasets will remain unchanged.
# ==========================================================


# 1. Load required packages ---------------------------------

library(tidyverse)
library(janitor)
library(sf)

# 2. Verify project directory -------------------------------

# Confirm the current working directory.

getwd()

# Examine available raw datasets.

list.files("data_raw")

# Examine the completed validation documentation.

list.files("documentation")

# Examine the processed data directory.

list.files("data_processed")

# 3. Import validated raw datasets --------------------------

# Import the MTA subway station inventory.

stations <- read_csv("data_raw/mta_subway_stations.csv",
  col_types = cols(.default = col_character()))

# Import the MTA subway entrance inventory.

entrances <- read_csv("data_raw/mta_subway_entrances.csv",
  col_types = cols(.default = col_character()))

# Import NYC census tract geographic boundaries.

tracts <- st_read("data_raw/nyc_census_tracts_2020.geojson")

# Import ACS socioeconomic data.
# Preserve geographic identifiers as character values
# and socioeconomic estimates as numerical values.

acs_nyc <- read_csv("data_raw/nyc_acs_2024.csv",
  col_types = cols(
    .default = col_double(),
    GEOID = col_character(),
    NAME = col_character()
  )
)

# Import October 2024 ridership data.

ridership_october <- read_csv("data_raw/mta_ridership_october_2024.csv",
  col_types = cols(
    .default = col_character(),
    total_ridership = col_double()
  )
)

# Import October 15, 2024 scheduled departures.

schedule_departures <- read_csv("data_raw/mta_subway_departures_2024_10_15.csv",
  col_types = cols(.default = col_character())
)

# 4. Verify imported datasets -------------------------------

# Confirm that the imported datasets retain
# their previously validated dimensions.

dim(stations)
dim(entrances)
dim(tracts)
dim(acs_nyc)
dim(ridership_october)
dim(schedule_departures)

# Verify that geographic identifiers remain
# character variables for subsequent joins.

class(tracts$geoid)
class(acs_nyc$GEOID)

# Verify the coordinate reference system
# of the census tract boundaries.

st_crs(tracts)

# 5. Clean subway station inventory -------------------------

# Select variables relevant to the research.
# Preserve the original station inventory.

stations_clean <- stations %>%
  select(gtfs_stop_id,
    station_id,
    complex_id,
    stop_name,
    borough,
    daytime_routes,
    division,
    structure,
    gtfs_latitude,
    gtfs_longitude,
    ada
  ) %>%
  rename(station_name = stop_name,
    latitude = gtfs_latitude,
    longitude = gtfs_longitude
  ) %>%
  mutate(latitude = as.numeric(latitude),
    longitude = as.numeric(longitude)
  )

# Examine the cleaned station dataset.

dim(stations_clean)
glimpse(stations_clean)

# Examine the original borough abbreviations.

stations_clean %>%
  count(borough)

# Examine subway routes and classifications.

stations_clean %>%
  count(division)

# Standardize borough names to match
# the census and ridership datasets.

stations_clean <- stations_clean %>%
  mutate(borough = case_when(
      borough == "M" ~ "Manhattan",
      borough == "Bk" ~ "Brooklyn",
      borough == "Q" ~ "Queens",
      borough == "Bx" ~ "Bronx",
      borough == "SI" ~ "Staten Island",
      TRUE ~ borough
    )
  )

# Distinguish Staten Island Railway from subway services.

stations_clean <- stations_clean %>%
  mutate(transit_mode = case_when(
      daytime_routes == "SIR" ~ "staten_island_railway",
      TRUE ~ "subway"
    )
  )

# Examine the standardized borough names.

stations_clean %>%
  count(borough)

# Examine station records by transportation mode.

stations_clean %>%
  count(transit_mode)

# Examine unique station complexes by mode.

stations_clean %>%
  group_by(transit_mode) %>%
  summarize(station_records = n(),
    unique_stations = n_distinct(station_id),
    unique_complexes = n_distinct(complex_id),
    .groups = "drop"
  )

# Check for missing values following transformation.

colSums(is.na(stations_clean))

# Examine the range of geographic coordinates.

summary(stations_clean$latitude)
summary(stations_clean$longitude)

# Identify coordinates outside a broad NYC bounding box.
# This is a preliminary geographic plausibility check.

stations_clean %>%
  filter(is.na(latitude) |
      is.na(longitude) |
      latitude < 40.4 |
      latitude > 41.0 |
      longitude < -74.3 |
      longitude > -73.6
  )

# Confirm that unique GTFS stop identifiers
# have been preserved.

n_distinct(stations_clean$gtfs_stop_id)

# Examine the final cleaned station dataset.

dim(stations_clean)
glimpse(stations_clean)

# 6. Clean subway entrance inventory ------------------------

# Select variables relevant to geographic accessibility.
# Preserve the original entrance inventory.

entrances_clean <- entrances %>%
  select(complex_id,
    station_id,
    gtfs_stop_id,
    stop_name,
    constituent_station_name,
    borough,
    division,
    daytime_routes,
    entrance_type,
    entry_allowed,
    exit_allowed,
    entrance_latitude,
    entrance_longitude
  ) %>%
  rename(station_name = stop_name,
    latitude = entrance_latitude,
    longitude = entrance_longitude
  ) %>%
  mutate(latitude = as.numeric(latitude),
    longitude = as.numeric(longitude)
  )

# Examine the cleaned entrance inventory.

dim(entrances_clean)
glimpse(entrances_clean)

# Examine original borough classifications.

entrances_clean %>%
  count(borough)

# Standardize borough names.
# The entrance inventory uses "B" for Brooklyn,
# while the station inventory uses "Bk".

entrances_clean <- entrances_clean %>%
  mutate(borough = case_when(
      borough == "M" ~ "Manhattan",
      borough %in% c("B", "Bk") ~ "Brooklyn",
      borough == "Q" ~ "Queens",
      borough == "Bx" ~ "Bronx",
      borough == "SI" ~ "Staten Island",
      TRUE ~ borough
    )
  )

# Distinguish subway and Staten Island Railway entrances.

entrances_clean <- entrances_clean %>%
  mutate(transit_mode = case_when(
      division == "SIR" ~ "staten_island_railway",
      TRUE ~ "subway"
    )
  )

# Examine standardized borough classifications.

entrances_clean %>%
  count(borough)

# Examine transportation modes.

entrances_clean %>%
  count(transit_mode)

# Examine entrance infrastructure types.

entrances_clean %>%
  count(entrance_type, sort = TRUE) %>%
  print(n = Inf)

# Examine entry and exit permissions.

entrances_clean %>%
  count(entry_allowed, exit_allowed)

# Check for missing values after transformation.

colSums(is.na(entrances_clean))

# Examine geographic coordinate ranges.

summary(entrances_clean$latitude)
summary(entrances_clean$longitude)

# Identify potentially invalid coordinates.

entrances_clean %>%
  filter(is.na(latitude) |
      is.na(longitude) |
      latitude < 40.4 |
      latitude > 41.0 |
      longitude < -74.3 |
      longitude > -73.6
  )

# Create a separate dataset containing entrances
# that permit passengers to enter the network.

entrances_access <- entrances_clean %>%
  filter(entry_allowed == "YES")

# Examine the accessible entry-point dataset.

dim(entrances_access)

entrances_access %>%
  count(borough)

entrances_access %>%
  count(transit_mode)

# Confirm station complex coverage before
# and after filtering for entry permissions.

n_distinct(entrances_clean$complex_id)
n_distinct(entrances_access$complex_id)

# Identify station complexes without
# corresponding permitted entry points.

stations_clean %>%
  anti_join(entrances_access,
    by = "complex_id"
  ) %>%
  select(complex_id,
    station_name,
    borough,
    transit_mode
  ) %>%
  distinct()

# Identify entrance records sharing identical
# coordinates within the same station complex.

entrances_access %>%
  count(complex_id,
    latitude,
    longitude,
    sort = TRUE
  ) %>%
  filter(n > 1) %>%
  print(n = Inf)

# Examine final dataset dimensions.

dim(entrances_clean)
dim(entrances_access)

# 7. Validate and prepare census tract geometries ------------

# Examine the original census tract dataset.

dim(tracts)
names(tracts)

# Examine geometry types.

table(st_geometry_type(tracts))

# Examine the original coordinate reference system.

st_crs(tracts)$epsg

# Examine the geographic extent of the dataset.

st_bbox(tracts)

# Check whether census tract geometries are valid.

table(st_is_valid(tracts),
  useNA = "ifany")

# Identify any invalid or unverified geometries.

tracts_invalid <- tracts %>%
  filter(is.na(st_is_valid(tracts)) |
      !st_is_valid(tracts))

# Examine invalid geometry records.

nrow(tracts_invalid)

tracts_invalid %>%
  st_drop_geometry() %>%
  select(geoid, boroname, ct2020)

# Check for empty geometries.

sum(st_is_empty(tracts))

# Create a separate census tract dataset
# using a projected coordinate reference system.
# Preserve the original geographic dataset.

tracts_projected <- st_transform(tracts,
  crs = 2263)

# Confirm the new coordinate reference system.

st_crs(tracts_projected)

# Examine the projected geographic extent.

st_bbox(tracts_projected)

# Verify geometry validity after projection.

table(st_is_valid(tracts_projected),
  useNA = "ifany")

# Confirm that all census tract records
# and identifiers have been preserved.

dim(tracts_projected)

n_distinct(tracts_projected$geoid)

# Visually inspect the projected census tract boundaries.

plot(st_geometry(tracts_projected),
  main = "NYC Census Tracts - EPSG:2263",
  col = "lightgray",
  border = "gray50")

# 8. Prepare station and entrance spatial features -----------

# Convert subway station coordinates into spatial points.
# Longitude represents the X coordinate.
# Latitude represents the Y coordinate.
# Preserve the original coordinate columns.

stations_sf <- st_as_sf(stations_clean,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE)

# Convert permitted subway entrance coordinates
# into spatial point features.

entrances_sf <- st_as_sf(entrances_access,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE)

# Examine the newly created spatial datasets.

dim(stations_sf)
dim(entrances_sf)

table(st_geometry_type(stations_sf))
table(st_geometry_type(entrances_sf))

# Transform both spatial datasets to EPSG:2263.

stations_projected <- st_transform(stations_sf,
  crs = 2263)

entrances_projected <- st_transform(entrances_sf,
  crs = 2263)

# Verify that all three spatial datasets
# use the same coordinate reference system.

st_crs(tracts_projected)$epsg
st_crs(stations_projected)$epsg
st_crs(entrances_projected)$epsg

# Confirm coordinate reference system compatibility.

st_crs(tracts_projected) ==
  st_crs(stations_projected)

st_crs(tracts_projected) ==
  st_crs(entrances_projected)

# Check spatial geometry validity.

table(st_is_valid(stations_projected))
table(st_is_valid(entrances_projected))

# Check for empty spatial geometries.

sum(st_is_empty(stations_projected))
sum(st_is_empty(entrances_projected))

# Examine the projected geographic extent.

st_bbox(stations_projected)
st_bbox(entrances_projected)

# Confirm that no records were lost.

dim(stations_projected)
dim(entrances_projected)

# Visually inspect stations and census tract boundaries.

plot(st_geometry(tracts_projected),
  main = "NYC Subway and SIR Stations",
  col = "lightgray",
  border = "gray70")

plot(st_geometry(stations_projected),
  add = TRUE,
  col = "blue",
  pch = 16,
  cex = 0.4)

# Visually inspect permitted subway entrance locations.

plot(st_geometry(tracts_projected),
  main = "NYC Subway and SIR Entry Points",
  col = "lightgray",
  border = "gray70")

plot(st_geometry(entrances_projected),
  add = TRUE,
  col = "red",
  pch = 16,
  cex = 0.3)

# 9. Prepare ACS socioeconomic data --------------------------

# Extract census tract attributes without geometry
# for tabular data matching.

tract_attributes <- tracts_projected %>%
  st_drop_geometry()

# Retain ACS observations that correspond
# to NYC census tract boundaries.

acs_clean <- acs_nyc %>%
  semi_join(tract_attributes,
    by = c("GEOID" = "geoid")
  ) %>%
  rename(geoid = GEOID,
    tract_name = NAME)

# Examine the matched ACS dataset.

dim(acs_clean)
glimpse(acs_clean)

# Confirm that all geographic identifiers are unique.

n_distinct(acs_clean$geoid)

# Examine missing values.

colSums(is.na(acs_clean))

# Examine the main socioeconomic denominators.

summary(
  acs_clean %>%
    select(total_populationE,
      race_totalE,
      total_householdsE,
      total_workersE,
      total_commutersE,
      transit_commutersE,
      urban_rail_commutersE
    )
)

# Count census tracts with zero denominators.

acs_clean %>%
  summarize(zero_population = sum(total_populationE == 0),
    zero_race_total = sum(race_totalE == 0),
    zero_households = sum(total_householdsE == 0),
    zero_workers = sum(total_workersE == 0),
    zero_commuters = sum(total_commutersE == 0),
    zero_transit_commuters = sum(transit_commutersE == 0),
    zero_urban_rail_commuters =
      sum(urban_rail_commutersE == 0),
    missing_income = sum(is.na(median_incomeE))
  ) %>%
  print(width = Inf)

# 10. Validate socioeconomic denominators -------------------

# Verify that racial and ethnic population categories
# add up to the total population in the race table.

acs_clean %>%
  mutate(race_sum =
      white_nhE +
      black_nhE +
      native_american_nhE +
      asian_nhE +
      pacific_islander_nhE +
      other_race_nhE +
      multiracial_nhE +
      hispanicE
  ) %>%
  filter(race_sum != race_totalE) %>%
  select(geoid,
    race_totalE,
    race_sum)

# Compare population totals across ACS tables.

acs_clean %>%
  filter(total_populationE != race_totalE) %>%
  select(geoid,
    total_populationE,
    race_totalE)

# Check whether any numerator exceeds
# its corresponding denominator.

acs_clean %>%
  summarize(invalid_vehicle =
      sum(no_vehicleE > total_householdsE),
    
    invalid_transit =
      sum(public_transitE > total_workersE),
    
    invalid_subway =
      sum(subwayE > public_transitE),
    
    invalid_bus =
      sum(busE > public_transitE),
    
    invalid_transit_commuters =
      sum(transit_commutersE > total_commutersE),
    
    invalid_urban_rail =
      sum(urban_rail_commutersE > transit_commutersE),
    
    invalid_long_transit =
      sum(transit_45_59E + transit_60_plusE >
          transit_commutersE
      ),
    
    invalid_long_urban_rail =
      sum(urban_rail_45_59E + urban_rail_60_plusE >
          urban_rail_commutersE
      )
  ) %>%
  print(width = Inf)

# Check for negative socioeconomic estimates.

acs_clean %>%
  summarize(
    across(
      ends_with("E", ignore.case = FALSE),
      ~ sum(.x < 0, na.rm = TRUE)
    )
  ) %>%
  print(width = Inf)

# 11. Calculate socioeconomic indicators -------------------

# Calculate socioeconomic indicators using ACS estimates.
# Retain all original estimates and margins of error.
# Assign NA when the corresponding denominator is zero.

acs_indicators <- acs_clean %>%
  mutate(
    
    # Economic and population characteristics.
    
    median_income = median_incomeE,
    
    population = total_populationE,
    
    households = total_householdsE,
    
    # Household vehicle availability.
    
    pct_no_vehicle = if_else(
      total_householdsE > 0,
      no_vehicleE / total_householdsE * 100,
      NA_real_
    ),
    
    # Racial and ethnic composition.
    
    pct_white_nh = if_else(
      race_totalE > 0,
      white_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_black_nh = if_else(
      race_totalE > 0,
      black_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_native_american_nh = if_else(
      race_totalE > 0,
      native_american_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_asian_nh = if_else(
      race_totalE > 0,
      asian_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_pacific_islander_nh = if_else(
      race_totalE > 0,
      pacific_islander_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_other_race_nh = if_else(
      race_totalE > 0,
      other_race_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_multiracial_nh = if_else(
      race_totalE > 0,
      multiracial_nhE / race_totalE * 100,
      NA_real_
    ),
    
    pct_hispanic = if_else(
      race_totalE > 0,
      hispanicE / race_totalE * 100,
      NA_real_
    ),
    
    # Transportation mode shares.
    # Denominator: all workers aged 16 and over.
    
    pct_public_transit = if_else(
      total_workersE > 0,
      public_transitE / total_workersE * 100,
      NA_real_
    ),
    
    pct_subway = if_else(
      total_workersE > 0,
      subwayE / total_workersE * 100,
      NA_real_
    ),
    
    pct_bus = if_else(
      total_workersE > 0,
      busE / total_workersE * 100,
      NA_real_
    ),
    
    pct_commuter_rail = if_else(
      total_workersE > 0,
      commuter_railE / total_workersE * 100,
      NA_real_
    ),
    
    pct_work_from_home = if_else(
      total_workersE > 0,
      work_from_homeE / total_workersE * 100,
      NA_real_
    ),
    
    # Public transit commuting duration.
    # Combine 45-59 minutes and 60+ minutes.
    
    pct_long_transit = if_else(
      transit_commutersE > 0,
      (transit_45_59E + transit_60_plusE) /
        transit_commutersE * 100,
      NA_real_
    ),
    
    # Urban rail commuting duration.
    
    pct_long_urban_rail = if_else(
      urban_rail_commutersE > 0,
      (urban_rail_45_59E + urban_rail_60_plusE) /
        urban_rail_commutersE * 100,
      NA_real_
    )
  )

# Examine the resulting dataset.

dim(acs_indicators)

glimpse(acs_indicators)

# Examine the calculated socioeconomic indicators.

acs_indicators %>%
  select(geoid,
    median_income,
    population,
    households,
    starts_with("pct_")
  ) %>%
  summary()

# Examine missing values in calculated indicators.

acs_indicators %>%
  select(median_income,
    population,
    households,
    starts_with("pct_")
  ) %>%
  is.na() %>%
  colSums()

# Check whether any calculated percentages
# fall outside the valid range of 0 to 100.
# Allow a small tolerance for floating-point arithmetic.

acs_indicators %>%
  summarize(across(starts_with("pct_"),
      ~ sum(.x < -0.000001 | .x > 100.000001,
        na.rm = TRUE
      )
    )
  ) %>%
  print(width = Inf)

# Verify that racial and ethnic percentages
# add up to approximately 100 percent.

acs_indicators %>%
  filter(race_totalE > 0) %>%
  mutate(race_pct_sum =
      pct_white_nh +
      pct_black_nh +
      pct_native_american_nh +
      pct_asian_nh +
      pct_pacific_islander_nh +
      pct_other_race_nh +
      pct_multiracial_nh +
      pct_hispanic
  ) %>%
  filter(abs(race_pct_sum - 100) > 0.000001) %>%
  select(geoid, race_pct_sum)

# Confirm geographic identifier preservation.

n_distinct(acs_indicators$geoid)

# 12. Classify census tracts by household income -------------

# Calculate citywide income quartile thresholds.
# Exclude missing income estimates from the calculation.

income_thresholds <- quantile(
  acs_indicators$median_income,
  probs = c(0, 0.25, 0.50, 0.75, 1),
  na.rm = TRUE)

# Examine the exact income thresholds.

income_thresholds

# Classify census tracts using citywide income thresholds.
# Preserve missing income estimates as NA.

acs_indicators <- acs_indicators %>%
  mutate(income_quartile = case_when(
      is.na(median_income) ~ NA_character_,
      median_income <= income_thresholds[2] ~ "Q1",
      median_income <= income_thresholds[3] ~ "Q2",
      median_income <= income_thresholds[4] ~ "Q3",
      TRUE ~ "Q4"
    )
  )

# Create descriptive income group labels.

acs_indicators <- acs_indicators %>%
  mutate(income_group = case_when(
      income_quartile == "Q1" ~ "Lowest income",
      income_quartile == "Q2" ~ "Lower-middle income",
      income_quartile == "Q3" ~ "Upper-middle income",
      income_quartile == "Q4" ~ "Highest income",
      TRUE ~ NA_character_
    )
  )

# Examine the number of census tracts in each group.

acs_indicators %>%
  count(income_quartile, income_group)

# Summarize household income by quartile.

acs_indicators %>%
  filter(!is.na(income_quartile)) %>%
  group_by(income_quartile, income_group) %>%
  summarize(census_tracts = n(),
    minimum_income = min(median_income),
    median_tract_income = median(median_income),
    mean_tract_income = mean(median_income),
    maximum_income = max(median_income),
    total_population = sum(population),
    total_households = sum(households),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Confirm that all census tracts are retained.

dim(acs_indicators)

n_distinct(acs_indicators$geoid)

# Confirm the number of unclassified census tracts.

sum(is.na(acs_indicators$income_quartile))

# 13. Prepare weekday ridership indicators ------------------

# Examine the original ridership dataset.

dim(ridership_october)

glimpse(ridership_october)

# Examine original transportation mode classifications.

ridership_october %>%
  count(transit_mode)

# Convert service dates into R date objects.
# Extract the first 10 characters to remove
# any timestamp information.

ridership_clean <- ridership_october %>%
  mutate(service_date = as.Date(
      substr(service_date, 1, 10)
    )
  )

# Confirm successful date conversion.

summary(ridership_clean$service_date)

sum(is.na(ridership_clean$service_date))

# Create numerical day-of-week classifications.
# Monday = 1 and Sunday = 7.

ridership_clean <- ridership_clean %>%
  mutate(day_of_week = lubridate::wday(
      service_date,
      week_start = 1
    )
  )

# Classify weekdays and weekends.

ridership_clean <- ridership_clean %>%
  mutate(day_type = case_when(
      day_of_week <= 5 ~ "Weekday",
      day_of_week >= 6 ~ "Weekend",
      TRUE ~ NA_character_
    )
  )

# Examine the number of distinct service dates
# for weekdays and weekends.

ridership_clean %>%
  group_by(day_type) %>%
  summarize(service_dates = n_distinct(service_date),
    records = n(),
    .groups = "drop"
  )

# Retain weekday subway and Staten Island Railway
# ridership records.
# Exclude Roosevelt Island Tramway records.

ridership_weekday <- ridership_clean %>%
  filter(day_type == "Weekday",
    transit_mode %in% c(
      "subway",
      "staten_island_railway"
    )
  )

# Examine weekday ridership coverage.

dim(ridership_weekday)

ridership_weekday %>%
  group_by(transit_mode) %>%
  summarize(records = n(),
    station_complexes =
      n_distinct(station_complex_id),
    service_dates = n_distinct(service_date),
    .groups = "drop"
  )

# Check weekday coverage for each station complex.

ridership_weekday %>%
  group_by(station_complex_id, transit_mode) %>%
  summarize(observed_weekdays = n_distinct(service_date),
    .groups = "drop"
  ) %>%
  count(observed_weekdays, transit_mode)

# Identify station complexes with incomplete
# weekday ridership coverage.

ridership_weekday %>%
  group_by(station_complex_id, transit_mode) %>%
  summarize(observed_weekdays = n_distinct(service_date),
    .groups = "drop"
  ) %>%
  filter(observed_weekdays != 23)

# Calculate station-complex-level ridership indicators.

ridership_indicators <- ridership_weekday %>%
  group_by(station_complex_id, transit_mode) %>%
  summarize(observed_weekdays = n_distinct(service_date),
    
    total_weekday_ridership = sum(total_ridership),
    
    avg_weekday_ridership = mean(total_ridership),
    
    sd_weekday_ridership = sd(total_ridership),
    
    min_weekday_ridership = min(total_ridership),
    
    max_weekday_ridership = max(total_ridership),
    
    .groups = "drop"
  ) %>%
  rename(
    complex_id = station_complex_id
  )

# Examine the resulting ridership indicators.

dim(ridership_indicators)

glimpse(ridership_indicators)

summary(ridership_indicators)

# Examine station complex coverage by mode.

ridership_indicators %>%
  count(transit_mode)

# Identify the ten busiest subway station complexes
# based on average weekday ridership.

ridership_indicators %>%
  filter(transit_mode == "subway") %>%
  arrange(desc(avg_weekday_ridership)) %>%
  head(10)

# Check for missing values.

colSums(is.na(ridership_indicators))

# Check for duplicate station complex identifiers.

ridership_indicators %>%
  count(complex_id) %>%
  filter(n > 1)

# 14. Prepare scheduled subway departure data ---------------

# Examine the original schedule dataset.

dim(schedule_departures)

glimpse(schedule_departures)

# Examine original departure timestamp values.

head(schedule_departures$departure_time, 10)

# Convert departure timestamps into date-time objects.
# Use New York local time.

schedule_clean <- schedule_departures %>%
  mutate(departure_datetime = lubridate::ymd_hms(
      departure_time,
      tz = "America/New_York"
    )
  )

# Examine converted departure timestamps.

head(schedule_clean$departure_datetime, 10)

summary(schedule_clean$departure_datetime)

# Check whether timestamp conversion introduced
# any missing values.

sum(is.na(schedule_clean$departure_datetime))

# Extract the actual departure calendar date
# and hour from each timestamp.

schedule_clean <- schedule_clean %>%
  mutate(departure_date = as.Date(departure_datetime,
      tz = "America/New_York"
    ),
    
    departure_hour = lubridate::hour(departure_datetime
    )
  )

# Examine the number of departure records
# by actual calendar date.

schedule_clean %>%
  count(departure_date)

# Examine departures by hour and date.

schedule_clean %>%
  count(departure_date, departure_hour) %>%
  print(n = Inf)

# Retain departures occurring on October 15, 2024.
# Exclude departures occurring after midnight
# on October 16.

schedule_day <- schedule_clean %>%
  filter(departure_date == as.Date("2024-10-15")
  )

# Examine the resulting calendar-day dataset.

dim(schedule_day)

summary(schedule_day$departure_datetime)

# Classify departures into selected service periods.
# Starting hours are inclusive.
# Ending hours are exclusive.

schedule_day <- schedule_day %>%
  mutate(service_period = case_when(
      departure_hour >= 7 &
        departure_hour < 10 ~ "AM Peak",
      
      departure_hour >= 12 &
        departure_hour < 15 ~ "Midday",
      
      departure_hour >= 16 &
        departure_hour < 19 ~ "PM Peak",
      
      TRUE ~ "Other"
    )
  )

# Examine departure records by service period.

schedule_day %>%
  count(service_period)

# Retain the three selected service periods.

schedule_periods <- schedule_day %>%
  filter(service_period != "Other")

# Examine the selected departure records.

dim(schedule_periods)

schedule_periods %>%
  group_by(service_period) %>%
  summarize(departure_records = n(),
    unique_gtfs_stops = n_distinct(gtfs_stop_id),
    unique_lines = n_distinct(line),
    earliest_departure = min(departure_datetime),
    latest_departure = max(departure_datetime),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Examine selected departure records by direction.

schedule_periods %>%
  count(service_period, direction)

# Check for missing values.

colSums(is.na(schedule_periods))

# 15. Match scheduled departures to station identifiers ------

# Create a station lookup table containing
# the attributes required for frequency analysis.

station_lookup <- stations_clean %>%
  select(gtfs_stop_id,
    station_id,
    complex_id,
    station_name,
    borough,
    transit_mode)

# Examine the station lookup table.

dim(station_lookup)

glimpse(station_lookup)

# Confirm that GTFS stop identifiers are unique.

n_distinct(station_lookup$gtfs_stop_id)

station_lookup %>%
  count(gtfs_stop_id) %>%
  filter(n > 1)

# Identify selected departure records that cannot
# be matched to the station inventory.

schedule_unmatched <- schedule_periods %>%
  anti_join(station_lookup,
    by = "gtfs_stop_id")

# Examine unmatched departure records.

dim(schedule_unmatched)

schedule_unmatched %>%
  count(gtfs_stop_id, service_period, line)

# Attach station attributes to scheduled departures.
# Retain all departure records during the initial join.

schedule_joined <- schedule_periods %>%
  left_join(station_lookup,
    by = "gtfs_stop_id",
    relationship = "many-to-one")

# Confirm that the join did not duplicate records.

dim(schedule_joined)

nrow(schedule_joined) == nrow(schedule_periods)

# Calculate the overall matching rate.

schedule_joined %>%
  summarize(total_departures = n(),
    
    matched_departures =
      sum(!is.na(complex_id)),
    
    unmatched_departures =
      sum(is.na(complex_id)),
    
    matching_rate =
      sum(!is.na(complex_id)) / n() * 100
  ) %>%
  print(width = Inf)

# Examine matching rates by service period.

schedule_joined %>%
  group_by(service_period) %>%
  summarize(total_departures = n(),
    
    matched_departures =
      sum(!is.na(complex_id)),
    
    unmatched_departures =
      sum(is.na(complex_id)),
    
    matching_rate =
      sum(!is.na(complex_id)) / n() * 100,
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Retain successfully matched departure records.
# Unmatched records are excluded from frequency
# calculations because their locations are unverified.

schedule_matched <- schedule_joined %>%
  filter(!is.na(complex_id))

# Examine the matched schedule dataset.

dim(schedule_matched)

glimpse(schedule_matched)

# Examine scheduled departures by transportation mode.

schedule_matched %>%
  count(transit_mode, service_period)

# Examine scheduled departures by borough.

schedule_matched %>%
  count(borough, service_period)

# Examine station coverage within each service period.

schedule_matched %>%
  group_by(service_period, transit_mode) %>%
  summarize(departure_records = n(),
    
    gtfs_stops = n_distinct(gtfs_stop_id),
    
    unique_stations = n_distinct(station_id),
    
    station_complexes = n_distinct(complex_id),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Identify station inventory records without
# matched departures in the selected periods.

stations_without_departures <- station_lookup %>%
  anti_join(schedule_matched,
    by = "gtfs_stop_id")

stations_without_departures

# Check for missing values after matching.

colSums(is.na(schedule_matched))

# 16. Calculate scheduled service frequency ------------------

# Check for repeated scheduled departure events
# within individual GTFS stops.

schedule_matched %>%
  count(service_period,
    gtfs_stop_id,
    line,
    train_id,
    direction,
    departure_datetime
  ) %>%
  filter(n > 1)

# Check whether a scheduled train appears more
# than once within the same station complex.
# These records require investigation before
# deciding whether deduplication is appropriate.

repeated_complex_departures <- schedule_matched %>%
  group_by(service_period,
    complex_id,
    line,
    train_id,
    direction
  ) %>%
  summarize(departure_records = n(),
    
    unique_gtfs_stops =
      n_distinct(gtfs_stop_id),
    
    unique_departure_times =
      n_distinct(departure_datetime),
    
    .groups = "drop"
  ) %>%
  filter(departure_records > 1)

# Examine potentially repeated departures.

dim(repeated_complex_departures)

repeated_complex_departures %>%
  arrange(desc(departure_records)) %>%
  print(n = 30, width = Inf)

# Examine how many station complexes contain
# potentially repeated departures.

n_distinct(repeated_complex_departures$complex_id)

# Examine potentially repeated departures
# by service period.

repeated_complex_departures %>%
  count(service_period)

# Retrieve original records associated with
# potentially repeated departures.

repeated_departure_details <- schedule_matched %>%
  semi_join(repeated_complex_departures,
    by = c("service_period",
      "complex_id",
      "line",
      "train_id",
      "direction"
    )
  ) %>%
  select(complex_id,
    station_id,
    station_name,
    gtfs_stop_id,
    service_period,
    line,
    trip_line,
    train_id,
    direction,
    stop_order,
    path_id,
    schedule_file_number,
    departure_datetime
  ) %>%
  arrange(complex_id,
    line,
    train_id,
    departure_datetime
  )

# Examine the original departure details.

dim(repeated_departure_details)

repeated_departure_details %>%
  print(n = 30, width = Inf)

# Calculate provisional frequency indicators
# at the station-complex level.
# Count all matched departure records for now.

frequency_provisional <- schedule_matched %>%
  group_by(complex_id,
    transit_mode,
    service_period
  ) %>%
  summarize(scheduled_departures = n(),
    
    gtfs_stops = n_distinct(gtfs_stop_id),
    
    constituent_stations = n_distinct(station_id),
    
    scheduled_lines = n_distinct(line),
    
    northbound_departures =
      sum(direction == "N"),
    
    southbound_departures =
      sum(direction == "S"),
    
    .groups = "drop"
  ) %>%
  mutate(period_hours = 3,
    
    departures_per_hour =
      scheduled_departures / period_hours,
    
    northbound_per_hour =
      northbound_departures / period_hours,
    
    southbound_per_hour =
      southbound_departures / period_hours
  )

# Examine the provisional frequency dataset.

dim(frequency_provisional)

glimpse(frequency_provisional)

# Confirm station-complex coverage.

frequency_provisional %>%
  count(transit_mode, service_period)

# Confirm that all departure records
# are represented in the aggregated dataset.

sum(frequency_provisional$scheduled_departures)

sum(frequency_provisional$scheduled_departures) ==
  nrow(schedule_matched)

# Verify that directional counts add up
# to the total scheduled departure count.

frequency_provisional %>%
  filter(northbound_departures +
      southbound_departures != scheduled_departures
  )

# Summarize provisional frequency indicators
# by transportation mode and service period.

frequency_provisional %>%
  group_by(transit_mode, service_period) %>%
  summarize(station_complexes = n(),
    
    total_departures = sum(scheduled_departures),
    
    minimum_frequency = min(departures_per_hour),
    
    median_frequency = median(departures_per_hour),
    
    mean_frequency = mean(departures_per_hour),
    
    maximum_frequency = max(departures_per_hour),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Check for missing values.

colSums(is.na(frequency_provisional))

# 17. Finalize scheduled service frequency indicators --------

# Finalize the validated long-format frequency dataset.
# No deduplication is required based on Section 16 checks.

frequency_long <- frequency_provisional

# Confirm dimensions.

dim(frequency_long)

# Prepare a wide-format dataset containing
# one record per station complex.

frequency_wide <- frequency_long %>%
  select(complex_id,
    transit_mode,
    service_period,
    scheduled_departures,
    departures_per_hour,
    scheduled_lines
  ) %>%
  mutate(service_period = case_when(
      service_period == "AM Peak" ~ "am",
      service_period == "Midday" ~ "midday",
      service_period == "PM Peak" ~ "pm"
    )
  ) %>%
  pivot_wider(names_from = service_period,
    values_from = c(
      scheduled_departures,
      departures_per_hour,
      scheduled_lines
    ),
    names_glue = "{.value}_{service_period}"
  )

# Examine the wide-format dataset.

dim(frequency_wide)

glimpse(frequency_wide)

names(frequency_wide)

# Calculate supplementary operational indicators.

frequency_wide <- frequency_wide %>%
  mutate(
    
    # Total scheduled departures across
    # the nine selected service hours.
    
    total_selected_departures =
      scheduled_departures_am +
      scheduled_departures_midday +
      scheduled_departures_pm,
    
    # Average hourly frequency across
    # the nine selected service hours.
    
    avg_selected_frequency =
      total_selected_departures / 9,
    
    # Average frequency across the two
    # selected peak periods.
    
    avg_peak_frequency =
      (departures_per_hour_am +
         departures_per_hour_pm) / 2,
    
    # Midday frequency relative to
    # average peak frequency.
    
    midday_peak_ratio = if_else(
      avg_peak_frequency > 0,
      departures_per_hour_midday /
        avg_peak_frequency,
      NA_real_
    ),
    
    # Percentage reduction in midday frequency
    # relative to average peak frequency.
    # Negative values indicate higher midday service.
    
    midday_service_reduction_pct =
      (1 - midday_peak_ratio) * 100
  )

# Examine the finalized frequency dataset.

dim(frequency_wide)

glimpse(frequency_wide)

summary(frequency_wide)

# Confirm that each station complex appears once.

n_distinct(frequency_wide$complex_id)

frequency_wide %>%
  count(complex_id) %>%
  filter(n > 1)

# Confirm coverage by transportation mode.

frequency_wide %>%
  count(transit_mode)

# Confirm preservation of all departure records.

sum(frequency_wide$total_selected_departures)

sum(frequency_wide$total_selected_departures) ==
  nrow(schedule_matched)

# Summarize operational indicators by mode.

frequency_wide %>%
  group_by(transit_mode) %>%
  summarize(station_complexes = n(),
    
    mean_am_frequency =
      mean(departures_per_hour_am),
    
    mean_midday_frequency =
      mean(departures_per_hour_midday),
    
    mean_pm_frequency =
      mean(departures_per_hour_pm),
    
    mean_selected_frequency =
      mean(avg_selected_frequency),
    
    mean_peak_frequency =
      mean(avg_peak_frequency),
    
    mean_midday_peak_ratio =
      mean(midday_peak_ratio),
    
    mean_midday_reduction =
      mean(midday_service_reduction_pct),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Identify the ten subway station complexes
# with the highest combined hourly frequency.

frequency_wide %>%
  filter(transit_mode == "subway") %>%
  arrange(desc(avg_selected_frequency)) %>%
  select(complex_id,
    departures_per_hour_am,
    departures_per_hour_midday,
    departures_per_hour_pm,
    avg_selected_frequency
  ) %>%
  head(10)

# Check for missing values.

colSums(is.na(frequency_wide))

# 18. Verify ACS variable definitions -----------------------

# Import the ACS variable metadata collected earlier.

acs_metadata <- read_csv(
  "references/acs_variable_metadata_2024.csv",
  show_col_types = FALSE)

# Examine the metadata structure.

dim(acs_metadata)

names(acs_metadata)

glimpse(acs_metadata)

# Verify transportation mode variable definitions.
# ACS Table B08301: Means of Transportation to Work.

acs_metadata %>%
  filter(name %in% c(
      "B08301_001",
      "B08301_010",
      "B08301_011",
      "B08301_012",
      "B08301_013",
      "B08301_021"
    )
  ) %>%
  select(name, label, concept) %>%
  arrange(name) %>%
  print(n = Inf, width = Inf)

# Verify commuting duration variable definitions.
# ACS Table B08134: Means of Transportation to
# Work by Travel Time to Work.

acs_metadata %>%
  filter(name %in% c(
      "B08134_001",
      "B08134_061",
      "B08134_069",
      "B08134_070",
      "B08134_081",
      "B08134_089",
      "B08134_090"
    )
  ) %>%
  select(name, label, concept) %>%
  arrange(name) %>%
  print(n = Inf, width = Inf)

# Verify household vehicle availability,
# population and household income definitions.

acs_metadata %>%
  filter(name %in% c("B08201_001",
      "B08201_002",
      "B01003_001",
      "B19013_001",
      "B03002_001"
    )
  ) %>%
  select(name, label, concept) %>%
  arrange(name) %>%
  print(n = Inf, width = Inf)

# 19. Obtain official census tract land-area data ------------

# Retrieve official 2024 TIGER/Line census tract data
# for the five counties of New York City.

nyc_tiger_tracts <- tigris::tracts(
  state = "NY",
  county = c("Bronx",
    "Kings",
    "New York",
    "Queens",
    "Richmond"
  ),
  year = 2024,
  cb = FALSE
)

# Examine the geographic dataset.

dim(nyc_tiger_tracts)

names(nyc_tiger_tracts)

glimpse(nyc_tiger_tracts)

# Extract official land-area and water-area attributes.
# Geometry is unnecessary because we already have
# NYC census tract boundary data.

tract_land_area <- nyc_tiger_tracts %>%
  st_drop_geometry() %>%
  select(GEOID,
    ALAND,
    AWATER
  ) %>%
  rename(geoid = GEOID,
    land_area_m2 = ALAND,
    water_area_m2 = AWATER
  )

# Examine the extracted land-area dataset.

dim(tract_land_area)

glimpse(tract_land_area)

summary(tract_land_area)

# Check for duplicate census tract identifiers.

tract_land_area %>%
  count(geoid) %>%
  filter(n > 1)

# Check for missing area values.

colSums(is.na(tract_land_area))

# Identify census tracts with zero land area.

tract_land_area %>%
  filter(land_area_m2 == 0)

# Identify research census tracts without
# matching official land-area records.

acs_indicators %>%
  anti_join(tract_land_area,
    by = "geoid"
  ) %>%
  select(geoid, tract_name, population)

# Identify official land-area records outside
# our existing research census tract inventory.

tract_land_area %>%
  anti_join(acs_indicators,
    by = "geoid"
  )

# Calculate the land-area matching rate.

acs_indicators %>%
  summarize(total_tracts = n(),
    
    matched_tracts =
      sum(geoid %in% tract_land_area$geoid),
    
    unmatched_tracts =
      sum(!geoid %in% tract_land_area$geoid),
    
    matching_rate =
      mean(geoid %in% tract_land_area$geoid) * 100
  )

# 20. Calculate census tract population density ------------

# Save official Census land-area attributes
# to preserve the additional source data.

write_csv(tract_land_area,
  "data_raw/nyc_census_tract_land_area_2024.csv")

# Attach official land-area attributes
# to the socioeconomic dataset.

acs_indicators <- acs_indicators %>%
  left_join(tract_land_area,
    by = "geoid",
    relationship = "one-to-one")

# Confirm that the join preserved all research tracts.

dim(acs_indicators)

n_distinct(acs_indicators$geoid)

# Convert land area into square kilometers
# and square miles.

acs_indicators <- acs_indicators %>%
  mutate(land_area_km2 =
      land_area_m2 / 1000000,
    
    land_area_sqmi =
      land_area_m2 / 2589988.110336)

# Calculate population density using
# official Census land-area measurements.
# Assign NA where land area is zero.

acs_indicators <- acs_indicators %>%
  mutate(population_density_km2 = if_else(
      land_area_km2 > 0,
      population / land_area_km2,
      NA_real_
    ),
    
    population_density_sqmi = if_else(
      land_area_sqmi > 0,
      population / land_area_sqmi,
      NA_real_
    )
  )

# Examine the population density indicators.

dim(acs_indicators)

acs_indicators %>%
  select(geoid,
    tract_name,
    population,
    land_area_m2,
    land_area_km2,
    land_area_sqmi,
    population_density_km2,
    population_density_sqmi
  ) %>%
  glimpse()

# Examine population density distributions.

summary(acs_indicators$population_density_km2)

summary(acs_indicators$population_density_sqmi)

# Check for missing population density values.

acs_indicators %>%
  summarize(total_tracts = n(),
    
    zero_land_area =
      sum(land_area_m2 == 0),
    
    missing_density =
      sum(is.na(population_density_sqmi)),
    
    valid_density =
      sum(!is.na(population_density_sqmi))
  )

# Examine census tracts with undefined density.

acs_indicators %>%
  filter(is.na(population_density_sqmi)) %>%
  select(geoid,
    tract_name,
    population,
    land_area_m2,
    water_area_m2
  )

# Check for negative or infinite density values.

acs_indicators %>%
  summarize(negative_density =
      sum(population_density_sqmi < 0,
          na.rm = TRUE),
    
    infinite_density =
      sum(is.infinite(population_density_sqmi))
  )

# Identify the ten most densely populated
# census tracts in the research dataset.

acs_indicators %>%
  filter(!is.na(population_density_sqmi)) %>%
  arrange(desc(population_density_sqmi)) %>%
  select(geoid,
    tract_name,
    population,
    land_area_sqmi,
    population_density_sqmi
  ) %>%
  head(10) %>%
  print(width = Inf)

# Examine population density by income quartile.

acs_indicators %>%
  filter(!is.na(income_quartile)) %>%
  group_by(income_quartile, income_group) %>%
  summarize(census_tracts = n(),
    
    total_population = sum(population),
    
    total_land_area_sqmi = sum(land_area_sqmi),
    
    mean_tract_density =
      mean(population_density_sqmi,
           na.rm = TRUE),
    
    median_tract_density =
      median(population_density_sqmi,
             na.rm = TRUE),
    
    aggregate_population_density =
      total_population / total_land_area_sqmi,
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Confirm that the additional source file exists.

file.exists("data_raw/nyc_census_tract_land_area_2024.csv")

# 21. Calculate standardized subway fare affordability -------

# Define standardized 2024 subway commuting assumptions.
# These assumptions represent one full-fare commuter,
# rather than actual household transportation spending.

subway_base_fare_2024 <- 2.90

daily_paid_trips <- 2

monthly_workdays <- 22

# Calculate standardized monthly and annual expenditure.

monthly_paid_trips <-
  daily_paid_trips * monthly_workdays

monthly_subway_cost <-
  subway_base_fare_2024 * monthly_paid_trips

annual_subway_cost <-
  monthly_subway_cost * 12

# Examine the standardized assumptions.

subway_base_fare_2024

monthly_paid_trips

monthly_subway_cost

annual_subway_cost

# Calculate monthly household income and
# standardized subway fare burden.
# Missing or nonpositive income receives NA.

acs_indicators <- acs_indicators %>%
  mutate(monthly_household_income =
      median_income / 12,
    
    standardized_monthly_fare =
      monthly_subway_cost,
    
    standardized_annual_fare =
      annual_subway_cost,
    
    fare_burden_pct = if_else(
      !is.na(monthly_household_income) &
        monthly_household_income > 0,
      
      standardized_monthly_fare /
        monthly_household_income * 100,
      
      NA_real_
    )
  )

# Examine the updated socioeconomic dataset.

dim(acs_indicators)

acs_indicators %>%
  select(geoid,
    median_income,
    monthly_household_income,
    standardized_monthly_fare,
    standardized_annual_fare,
    fare_burden_pct
  ) %>%
  glimpse()

# Examine the fare burden distribution.

summary(acs_indicators$fare_burden_pct)

# Validate the calculated fare burden.

acs_indicators %>%
  summarize(total_tracts = n(),
    
    missing_income =
      sum(is.na(median_income)),
    
    missing_fare_burden =
      sum(is.na(fare_burden_pct)),
    
    valid_fare_burden =
      sum(!is.na(fare_burden_pct)),
    
    negative_fare_burden =
      sum(fare_burden_pct < 0,
          na.rm = TRUE),
    
    infinite_fare_burden =
      sum(is.infinite(fare_burden_pct))
  )

# Examine fare affordability by income quartile.

acs_indicators %>%
  filter(!is.na(income_quartile)) %>%
  group_by(income_quartile, income_group) %>%
  summarize(census_tracts = n(),
    
    median_household_income =
      median(median_income),
    
    minimum_fare_burden =
      min(fare_burden_pct),
    
    mean_fare_burden =
      mean(fare_burden_pct),
    
    median_fare_burden =
      median(fare_burden_pct),
    
    maximum_fare_burden =
      max(fare_burden_pct),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Identify the ten census tracts with
# the highest standardized fare burden.

acs_indicators %>%
  filter(!is.na(fare_burden_pct)) %>%
  arrange(desc(fare_burden_pct)) %>%
  select(
    geoid,
    tract_name,
    median_income,
    income_quartile,
    fare_burden_pct
  ) %>%
  head(10) %>%
  print(width = Inf)

# 22. Integrate socioeconomic and spatial tract data --------

# Confirm that both datasets contain unique
# census tract identifiers.

n_distinct(tracts_projected$geoid)

n_distinct(acs_indicators$geoid)

# Check for geographic records without
# matching socioeconomic observations.

tracts_projected %>%
  st_drop_geometry() %>%
  anti_join(acs_indicators,
    by = "geoid")

# Check for socioeconomic observations
# without matching geographic records.

acs_indicators %>%
  anti_join(tracts_projected %>%
      st_drop_geometry(),
    by = "geoid")

# Join socioeconomic indicators to
# projected census tract polygons.
# Retain the original geographic geometry.

tracts_equity <- tracts_projected %>%
  left_join(acs_indicators,
    by = "geoid",
    relationship = "one-to-one")

# Examine the integrated spatial dataset.

dim(tracts_equity)

glimpse(tracts_equity)

names(tracts_equity)

# Confirm that the geographic join
# preserved all census tract records.

nrow(tracts_equity) ==
  nrow(tracts_projected)

n_distinct(tracts_equity$geoid)

# Confirm that the dataset remains
# a simple features spatial object.

inherits(tracts_equity, "sf")

# Examine the coordinate reference system.

st_crs(tracts_equity)

# Confirm that the coordinate reference
# system has not changed during the join.

st_crs(tracts_equity) ==
  st_crs(tracts_projected)

# Examine geometry types.

table(st_geometry_type(tracts_equity))

# Check for invalid or empty geometries.

sum(!st_is_valid(tracts_equity))

sum(st_is_empty(tracts_equity))

# Validate important socioeconomic indicators.

tracts_equity %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  summarize(
    total_tracts = n(),
    
    total_population = sum(population),
    
    missing_population =
      sum(is.na(population)),
    
    missing_income =
      sum(is.na(median_income)),
    
    missing_income_quartile =
      sum(is.na(income_quartile)),
    
    missing_density =
      sum(is.na(population_density_sqmi)),
    
    missing_fare_burden =
      sum(is.na(fare_burden_pct))
  ) %>%
  print(width = Inf)

# Confirm that total population was preserved.

sum(tracts_equity$population) ==
  sum(acs_indicators$population)

# Examine census tract coverage by borough.

tracts_equity %>%
  st_drop_geometry() %>%
  count(boroname)

# Produce preliminary spatial plots.
# These are diagnostic plots rather than
# final publication-quality research maps.

plot(tracts_equity["median_income"],
  main = "Median Household Income, 2020-2024 ACS")

plot(tracts_equity["population_density_sqmi"],
  main = "Population Density per Square Mile")

plot(tracts_equity["fare_burden_pct"],
  main = "Standardized Subway Fare Burden (%)")

# 23. Create a standardized station-complex inventory --------

# Check whether any station complex belongs
# to multiple boroughs or transit modes.

stations_clean %>%
  group_by(complex_id) %>%
  summarize(
    unique_boroughs = n_distinct(borough),
    unique_modes = n_distinct(transit_mode),
    .groups = "drop"
  ) %>%
  filter(unique_boroughs > 1 |
      unique_modes > 1)

# Aggregate station records into one
# observation per station complex.

station_complexes <- stations_clean %>%
  group_by(complex_id, borough, transit_mode) %>%
  summarize(
    complex_name = paste(
      sort(unique(station_name)),
      collapse = " / "
    ),
    
    constituent_stations =
      n_distinct(station_id),
    
    gtfs_stop_records =
      n_distinct(gtfs_stop_id),
    
    .groups = "drop"
  )

# Examine the station-complex inventory.

dim(station_complexes)

glimpse(station_complexes)

# Confirm unique station-complex identifiers.

n_distinct(station_complexes$complex_id)

station_complexes %>%
  count(complex_id) %>%
  filter(n > 1)

# Examine station complexes by transit mode.

station_complexes %>%
  count(transit_mode)

# Examine station complexes by borough.

station_complexes %>%
  count(borough, transit_mode)

# Confirm that all original station
# and GTFS stop records were preserved.

sum(station_complexes$constituent_stations)

sum(station_complexes$gtfs_stop_records)

# Examine the number of constituent stations
# within each station complex.

station_complexes %>%
  count(constituent_stations)

# Examine the ten largest station complexes
# by number of constituent stations.

station_complexes %>%
  arrange(desc(constituent_stations)) %>%
  head(10) %>%
  print(width = Inf)

# Check for missing values.

colSums(is.na(station_complexes))

# Check whether every station complex
# has matching scheduled frequency data.

station_complexes %>%
  anti_join(frequency_wide,
    by = c("complex_id", "transit_mode"))

# Check whether every station complex
# has matching weekday ridership data.

station_complexes %>%
  anti_join(ridership_indicators,
    by = c("complex_id", "transit_mode")
  ) %>%
  print(n = Inf, width = Inf)

# 24. Integrate scheduled frequency and ridership ------------

# Check for duplicate joining identifiers
# in the scheduled frequency dataset.

frequency_wide %>%
  count(complex_id, transit_mode) %>%
  filter(n > 1)

# Check for duplicate joining identifiers
# in the weekday ridership dataset.

ridership_indicators %>%
  count(complex_id, transit_mode) %>%
  filter(n > 1)

# Check for frequency records outside
# the master station-complex inventory.

frequency_wide %>%
  anti_join(station_complexes,
    by = c("complex_id", "transit_mode"))

# Check for ridership records outside
# the master station-complex inventory.

ridership_indicators %>%
  anti_join(station_complexes,
    by = c("complex_id", "transit_mode"))

# Attach scheduled frequency indicators.

complexes_equity <- station_complexes %>%
  left_join(frequency_wide,
    by = c("complex_id", "transit_mode"),
    relationship = "one-to-one")

# Examine the dataset after the frequency join.

dim(complexes_equity)

# Attach average weekday ridership indicators.
# Preserve complexes without ridership observations.

complexes_equity <- complexes_equity %>%
  left_join(ridership_indicators,
    by = c("complex_id", "transit_mode"),
    relationship = "one-to-one")

# Examine the integrated operational dataset.

dim(complexes_equity)

glimpse(complexes_equity)

names(complexes_equity)

# Confirm that the joins preserved all complexes.

nrow(complexes_equity) ==
  nrow(station_complexes)

n_distinct(complexes_equity$complex_id)

# Check for duplicate complex identifiers.

complexes_equity %>%
  count(complex_id) %>%
  filter(n > 1)

# Examine missing values.

colSums(is.na(complexes_equity))

# Calculate operational data coverage
# separately for each transit mode.

complexes_equity %>%
  group_by(transit_mode) %>%
  summarize(total_complexes = n(),
    
    frequency_available =
      sum(!is.na(avg_selected_frequency)),
    
    ridership_available =
      sum(!is.na(avg_weekday_ridership)),
    
    frequency_coverage_pct =
      mean(!is.na(avg_selected_frequency)) * 100,
    
    ridership_coverage_pct =
      mean(!is.na(avg_weekday_ridership)) * 100,
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Confirm that all scheduled departure
# records were preserved.

sum(complexes_equity$total_selected_departures)

sum(complexes_equity$total_selected_departures) ==
  sum(frequency_wide$total_selected_departures)

# Confirm that all observed weekday
# ridership totals were preserved.

sum(complexes_equity$total_weekday_ridership,
  na.rm = TRUE
) ==
  sum(ridership_indicators$total_weekday_ridership)

# Examine the complexes without ridership data.

complexes_equity %>%
  filter(is.na(avg_weekday_ridership)) %>%
  select(complex_id,
    complex_name,
    borough,
    transit_mode,
    avg_selected_frequency,
    avg_weekday_ridership
  ) %>%
  print(n = Inf, width = Inf)

# Examine operational indicators by borough
# for the subway network only.

complexes_equity %>%
  filter(transit_mode == "subway") %>%
  group_by(borough) %>%
  summarize(station_complexes = n(),
    
    mean_am_frequency =
      mean(departures_per_hour_am),
    
    mean_midday_frequency =
      mean(departures_per_hour_midday),
    
    mean_pm_frequency =
      mean(departures_per_hour_pm),
    
    mean_selected_frequency =
      mean(avg_selected_frequency),
    
    mean_midday_reduction_pct =
      mean(midday_service_reduction_pct),
    
    mean_weekday_ridership =
      mean(avg_weekday_ridership),
    
    total_avg_weekday_ridership =
      sum(avg_weekday_ridership),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Identify the ten subway complexes
# with the highest scheduled frequency.

complexes_equity %>%
  filter(transit_mode == "subway") %>%
  arrange(desc(avg_selected_frequency)) %>%
  select(complex_id,
    complex_name,
    borough,
    departures_per_hour_am,
    departures_per_hour_midday,
    departures_per_hour_pm,
    avg_selected_frequency,
    avg_weekday_ridership
  ) %>%
  head(10) %>%
  print(width = Inf)

# Identify the ten subway complexes
# with the highest average weekday ridership.

complexes_equity %>%
  filter(transit_mode == "subway") %>%
  arrange(desc(avg_weekday_ridership)) %>%
  select(complex_id,
    complex_name,
    borough,
    avg_weekday_ridership,
    avg_selected_frequency,
    midday_service_reduction_pct
  ) %>%
  head(10) %>%
  print(width = Inf)

# 25. Integrate station and entrance spatial layers -----------

# Prepare a simplified operational lookup table.
# Select indicators relevant to geographic
# and operational accessibility analysis.

complex_operational_lookup <- complexes_equity %>%
  select(complex_id,
    transit_mode,
    complex_name,
    constituent_stations,
    departures_per_hour_am,
    departures_per_hour_midday,
    departures_per_hour_pm,
    avg_selected_frequency,
    avg_peak_frequency,
    midday_peak_ratio,
    midday_service_reduction_pct,
    avg_weekday_ridership)

# Examine the operational lookup table.

dim(complex_operational_lookup)

glimpse(complex_operational_lookup)

# Confirm that each complex appears only once.

complex_operational_lookup %>%
  count(complex_id, transit_mode) %>%
  filter(n > 1)

# Check for stations without matching
# operational indicators.

stations_projected %>%
  st_drop_geometry() %>%
  anti_join(complex_operational_lookup,
    by = c("complex_id", "transit_mode"))

# Check for entrances without matching
# operational indicators.

entrances_projected %>%
  st_drop_geometry() %>%
  anti_join(complex_operational_lookup,
    by = c("complex_id", "transit_mode"))

# Attach complex-level operational indicators
# to individual station locations.

stations_equity <- stations_projected %>%
  left_join(complex_operational_lookup,
    by = c("complex_id", "transit_mode"),
    relationship = "many-to-one")

# Attach complex-level operational indicators
# to entry-permitted subway entrances.

entrances_equity <- entrances_projected %>%
  left_join(complex_operational_lookup,
    by = c("complex_id", "transit_mode"),
    relationship = "many-to-one")

# Examine the integrated spatial datasets.

dim(stations_equity)

dim(entrances_equity)

glimpse(stations_equity)

glimpse(entrances_equity)

# Confirm that all spatial records were preserved.

nrow(stations_equity) ==
  nrow(stations_projected)

nrow(entrances_equity) ==
  nrow(entrances_projected)

# Confirm that all station complexes
# remain represented in both datasets.

n_distinct(stations_equity$complex_id)

n_distinct(entrances_equity$complex_id)

# Confirm that both datasets remain
# simple features spatial objects.

inherits(stations_equity, "sf")

inherits(entrances_equity, "sf")

# Confirm coordinate reference system compatibility
# with the integrated census tract dataset.

st_crs(stations_equity) ==
  st_crs(tracts_equity)

st_crs(entrances_equity) ==
  st_crs(tracts_equity)

# Examine geometry types.

table(st_geometry_type(stations_equity))

table(st_geometry_type(entrances_equity))

# Check for invalid and empty geometries.

sum(!st_is_valid(stations_equity))

sum(!st_is_valid(entrances_equity))

sum(st_is_empty(stations_equity))

sum(st_is_empty(entrances_equity))

# Examine missing station attributes.

stations_equity %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  group_by(transit_mode) %>%
  summarize(station_records = n(),
    
    missing_frequency =
      sum(is.na(avg_selected_frequency)),
    
    missing_ridership =
      sum(is.na(avg_weekday_ridership)),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Examine missing entrance attributes.

entrances_equity %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  group_by(transit_mode) %>%
  summarize(entrance_records = n(),
    
    missing_frequency =
      sum(is.na(avg_selected_frequency)),
    
    missing_ridership =
      sum(is.na(avg_weekday_ridership)),
    
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Confirm that all retained entrances
# permit passengers to enter the network.

entrances_equity %>%
  st_drop_geometry() %>%
  count(entry_allowed)

# Produce preliminary diagnostic maps.

plot(st_geometry(tracts_equity),
  col = "grey95",
  border = "grey80",
  main = "NYC Subway and SIR Station Locations")

plot(st_geometry(stations_equity),
  col = "blue",
  pch = 16,
  cex = 0.5,
  add = TRUE)

plot(st_geometry(tracts_equity),
  col = "grey95",
  border = "grey80",
  main = "NYC Entry-Permitted Rail Entrances")

plot(st_geometry(entrances_equity),
  col = "red",
  pch = 16,
  cex = 0.3,
  add = TRUE)

# 26. Export processed research datasets ---------------------

# Confirm that the processed data directory exists.

dir.exists("data_processed")

# ----------------------------------------------------------
# A. Export non-spatial datasets
# ----------------------------------------------------------

# Export socioeconomic and demographic indicators.

write_csv(acs_indicators,
  "data_processed/nyc_tract_socioeconomic_indicators.csv")

# Export the integrated station-complex dataset.

write_csv(complexes_equity,
  "data_processed/nyc_station_complex_indicators.csv")

# Export scheduled frequency in long format.

write_csv(frequency_long,
  "data_processed/nyc_service_frequency_long.csv")

# Export scheduled frequency in wide format.

write_csv(frequency_wide,
  "data_processed/nyc_service_frequency_wide.csv")

# Export average weekday ridership indicators.

write_csv(ridership_indicators,
  "data_processed/nyc_weekday_ridership.csv")

# Export cleaned station inventory.

write_csv(stations_clean,
  "data_processed/nyc_stations_clean.csv")

# Export cleaned entrance inventory.
# Retain both entry-permitted and exit-only entrances
# in the non-spatial reference dataset.

write_csv(entrances_clean,
  "data_processed/nyc_entrances_clean.csv")

# ----------------------------------------------------------
# B. Export spatial datasets to GeoPackage
# ----------------------------------------------------------

# Define the GeoPackage output path.

geopackage_path <-
  "data_processed/nyc_subway_equity.gpkg"

# Export integrated census tract polygons.

st_write(tracts_equity,
  dsn = geopackage_path,
  layer = "census_tracts_equity",
  driver = "GPKG",
  delete_layer = TRUE)

# Export integrated station locations.

st_write(stations_equity,
  dsn = geopackage_path,
  layer = "stations_equity",
  driver = "GPKG",
  delete_layer = TRUE)

# Export integrated entry-permitted entrances.

st_write(entrances_equity,
  dsn = geopackage_path,
  layer = "entrances_equity",
  driver = "GPKG",
  delete_layer = TRUE)

# ----------------------------------------------------------
# C. Examine exported files
# ----------------------------------------------------------

# List all processed data files.

list.files("data_processed")

# Examine the contents of the GeoPackage.

st_layers(geopackage_path)

# Examine exported file sizes in megabytes.

processed_files <- list.files(
  "data_processed",
  pattern = "\\.(csv|gpkg)$",
  full.names = TRUE)

processed_file_summary <- tibble(
  file_name = basename(processed_files),
  
  file_size_mb =
    file.info(processed_files)$size / 1024^2)

processed_file_summary %>%
  mutate(file_size_mb = round(file_size_mb, 3)
  ) %>%
  print(n = Inf, width = Inf)

# Confirm that all eight output files exist.

length(processed_files)

all(file.exists(processed_files))

# 27. Validate exported research datasets --------------------

# ----------------------------------------------------------
# A. Reimport exported CSV datasets
# ----------------------------------------------------------

# Preserve geographic identifiers as character variables.

acs_exported <- read_csv("data_processed/nyc_tract_socioeconomic_indicators.csv",
  col_types = cols(geoid = col_character(),
    tract_name = col_character(),
    income_quartile = col_character(),
    income_group = col_character(),
    .default = col_double()
  )
)

complexes_exported <- read_csv("data_processed/nyc_station_complex_indicators.csv",
  col_types = cols(complex_id = col_character(),
    borough = col_character(),
    transit_mode = col_character(),
    complex_name = col_character(),
    .default = col_double()
  )
)

frequency_long_exported <- read_csv("data_processed/nyc_service_frequency_long.csv",
  col_types = cols(complex_id = col_character(),
    transit_mode = col_character(),
    service_period = col_character(),
    .default = col_double()
  )
)

frequency_wide_exported <- read_csv("data_processed/nyc_service_frequency_wide.csv",
  col_types = cols(complex_id = col_character(),
    transit_mode = col_character(),
    .default = col_double()
  )
)

ridership_exported <- read_csv("data_processed/nyc_weekday_ridership.csv",
  col_types = cols(complex_id = col_character(),
    transit_mode = col_character(),
    .default = col_double()
  )
)

stations_exported <- read_csv("data_processed/nyc_stations_clean.csv",
  col_types = cols(latitude = col_double(),
    longitude = col_double(),
    .default = col_character()
  )
)

entrances_exported <- read_csv("data_processed/nyc_entrances_clean.csv",
  col_types = cols(latitude = col_double(),
    longitude = col_double(),
    .default = col_character()
  )
)

# ----------------------------------------------------------
# B. Validate CSV dimensions
# ----------------------------------------------------------

dim(acs_exported)

dim(complexes_exported)

dim(frequency_long_exported)

dim(frequency_wide_exported)

dim(ridership_exported)

dim(stations_exported)

dim(entrances_exported)

# ----------------------------------------------------------
# C. Compare exported CSV values with original objects
# ----------------------------------------------------------

# Convert to ordinary data frames to avoid differences
# in readr-specific metadata.
# Allow equivalent integer and double representations.

all.equal(as.data.frame(acs_indicators),
  as.data.frame(acs_exported),
  check.attributes = FALSE)

all.equal(as.data.frame(complexes_equity),
  as.data.frame(complexes_exported),
  check.attributes = FALSE)

all.equal(as.data.frame(frequency_long),
  as.data.frame(frequency_long_exported),
  check.attributes = FALSE)

all.equal(as.data.frame(frequency_wide),
  as.data.frame(frequency_wide_exported),
  check.attributes = FALSE)

all.equal(as.data.frame(ridership_indicators),
  as.data.frame(ridership_exported),
  check.attributes = FALSE)

all.equal(as.data.frame(stations_clean),
  as.data.frame(stations_exported),
  check.attributes = FALSE)

all.equal(as.data.frame(entrances_clean),
  as.data.frame(entrances_exported),
  check.attributes = FALSE)

# Confirm that important identifiers were preserved.

identical(acs_indicators$geoid,
  acs_exported$geoid)

identical(complexes_equity$complex_id,
  complexes_exported$complex_id)

identical(stations_clean$gtfs_stop_id,
  stations_exported$gtfs_stop_id)

# ----------------------------------------------------------
# D. Reimport exported spatial layers
# ----------------------------------------------------------

tracts_exported_sf <- st_read(geopackage_path,
  layer = "census_tracts_equity")

stations_exported_sf <- st_read(geopackage_path,
  layer = "stations_equity")

entrances_exported_sf <- st_read(geopackage_path,
  layer = "entrances_equity")

# Examine spatial dataset dimensions.

dim(tracts_exported_sf)

dim(stations_exported_sf)

dim(entrances_exported_sf)

# ----------------------------------------------------------
# E. Validate spatial coordinate reference systems
# ----------------------------------------------------------

st_crs(tracts_exported_sf) ==
  st_crs(tracts_equity)

st_crs(stations_exported_sf) ==
  st_crs(stations_equity)

st_crs(entrances_exported_sf) ==
  st_crs(entrances_equity)

# ----------------------------------------------------------
# F. Validate exported spatial attributes
# ----------------------------------------------------------

all.equal(as.data.frame(st_drop_geometry(tracts_equity)),
  as.data.frame(st_drop_geometry(tracts_exported_sf)),
  check.attributes = FALSE)

all.equal(as.data.frame(st_drop_geometry(stations_equity)),
  as.data.frame(st_drop_geometry(stations_exported_sf)),
  check.attributes = FALSE)

all.equal(as.data.frame(st_drop_geometry(entrances_equity)),
  as.data.frame(st_drop_geometry(entrances_exported_sf)),
  check.attributes = FALSE)

# ----------------------------------------------------------
# G. Compare exported geometries
# ----------------------------------------------------------

all.equal(st_geometry(tracts_equity),
  st_geometry(tracts_exported_sf))

all.equal(st_geometry(stations_equity),
  st_geometry(stations_exported_sf))

all.equal(st_geometry(entrances_equity),
  st_geometry(entrances_exported_sf))

# Check for invalid geometries.

sum(!st_is_valid(tracts_exported_sf))

sum(!st_is_valid(stations_exported_sf))

sum(!st_is_valid(entrances_exported_sf))

# Check for empty geometries.

sum(st_is_empty(tracts_exported_sf))

sum(st_is_empty(stations_exported_sf))

sum(st_is_empty(entrances_exported_sf))

# ----------------------------------------------------------
# H. Validate important research totals
# ----------------------------------------------------------

# Total estimated population.

sum(acs_exported$population)

sum(tracts_exported_sf$population)

# Total scheduled departures.

sum(complexes_exported$total_selected_departures)

# Number of complexes with available ridership.

sum(!is.na(complexes_exported$avg_weekday_ridership))

# Number of complexes without available ridership.

sum(is.na(complexes_exported$avg_weekday_ridership))

# Number of entry-permitted entrances.

entrances_exported_sf %>%
  st_drop_geometry() %>%
  count(entry_allowed)

# ----------------------------------------------------------
# I. Verify geometry coordinates independently of CRS metadata
# ----------------------------------------------------------

# Examine the original and reimported CRS input strings.

st_crs(tracts_equity)$input

st_crs(tracts_exported_sf)$input

# Confirm the EPSG codes of the exported spatial layers.

st_crs(tracts_exported_sf)$epsg

st_crs(stations_exported_sf)$epsg

st_crs(entrances_exported_sf)$epsg

# Compare the underlying geometries using
# Well-Known Binary (WKB).
# This avoids differences in CRS metadata representation.

identical(st_as_binary(st_geometry(tracts_equity)),
  st_as_binary(st_geometry(tracts_exported_sf)))

identical(st_as_binary(st_geometry(stations_equity)),
  st_as_binary(st_geometry(stations_exported_sf)))

identical(st_as_binary(st_geometry(entrances_equity)),
  st_as_binary(st_geometry(entrances_exported_sf)))

# Independently compare the spatial coordinates.

all.equal(st_coordinates(tracts_equity),
  st_coordinates(tracts_exported_sf))

all.equal(st_coordinates(stations_equity),
  st_coordinates(stations_exported_sf))

all.equal(st_coordinates(entrances_equity),
  st_coordinates(entrances_exported_sf))
