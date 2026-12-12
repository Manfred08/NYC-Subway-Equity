# NYC Subway Equity
# Supplementary Data Cleaning and Integration

# 1. Setup and data import ---------------------------------

# Load project setup

source("scripts/00_setup.R")

# Load required packages

library(tidyverse)
library(janitor)
library(sf)
library(terra)
library(readxl)

# Confirm working directory

getwd()

# Import final census tract indicators

tracts_final_raw <- read_csv(
  "data_processed/nyc_tract_final_indicators.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE)

# Import final census tract geometry

tracts_final_sf <- st_read(
  "data_processed/nyc_subway_equity_final.gpkg",
  layer = "census_tracts_final",
  quiet = TRUE)

# Import existing rail entrances

rail_entrances_sf <- st_read(
  "data_processed/nyc_subway_equity_final.gpkg",
  layer = "rail_entrances",
  quiet = TRUE)

# Import census tract representative points

tract_points_sf <- st_read(
  "data_processed/nyc_subway_equity_final.gpkg",
  layer = "tract_representative_points",
  quiet = TRUE)

# Import commuter rail stations

commuter_rail_raw <- read_csv(
  "data_raw/mta_commuter_rail_stations.csv",
  col_types = cols(
    .default = col_character()
  ),
  show_col_types = FALSE
) %>%
  clean_names()

# Import commuter rail branches

commuter_branches_raw <- read_csv(
  "data_raw/mta_commuter_rail_branches.csv",
  col_types = cols(
    .default = col_character()
  ),
  show_col_types = FALSE
) %>%
  clean_names()

# Review imported datasets

tibble(
  dataset = c("Final census tract indicators",
    "Final census tract geometry",
    "Existing rail entrances",
    "Census tract representative points",
    "Commuter rail stations",
    "Commuter rail branches"
  ),
  records = c(
    nrow(tracts_final_raw),
    nrow(tracts_final_sf),
    nrow(rail_entrances_sf),
    nrow(tract_points_sf),
    nrow(commuter_rail_raw),
    nrow(commuter_branches_raw)
  ),
  columns = c(
    ncol(tracts_final_raw),
    ncol(tracts_final_sf),
    ncol(rail_entrances_sf),
    ncol(tract_points_sf),
    ncol(commuter_rail_raw),
    ncol(commuter_branches_raw))
) %>%
  print(width = Inf)

# Review spatial coordinate systems

tibble(
  dataset = c(
    "Census tract geometry",
    "Rail entrances",
    "Representative points"
  ),
  epsg = c(
    st_crs(tracts_final_sf)$epsg,
    st_crs(rail_entrances_sf)$epsg,
    st_crs(tract_points_sf)$epsg))

# Check census tract identifiers

tibble(
  tabular_tracts = nrow(tracts_final_raw),
  spatial_tracts = nrow(tracts_final_sf),
  unique_tabular_geoids = n_distinct(
    tracts_final_raw$geoid
  ),
  unique_spatial_geoids = n_distinct(
    tracts_final_sf$geoid
  ),
  matched_geoids = sum(
    tracts_final_raw$geoid %in%
      tracts_final_sf$geoid))

# Review existing cumulative disadvantage scores

tracts_final_raw %>%
  count(cumulative_disadvantage_score) %>%
  mutate(percentage = n / sum(n) * 100)

# Review commuter rail inventory

commuter_rail_raw %>%
  count(railroad, sort = TRUE)

# Confirm data import

stopifnot(
  nrow(tracts_final_raw) == 2325,
  nrow(tracts_final_sf) == 2325,
  nrow(tract_points_sf) == 2325,
  nrow(rail_entrances_sf) == 2072,
  nrow(commuter_rail_raw) == 238,
  nrow(commuter_branches_raw) == 20,
  !anyDuplicated(tracts_final_raw$geoid),
  !anyDuplicated(tracts_final_sf$geoid),
  setequal(
    tracts_final_raw$geoid,
    tracts_final_sf$geoid
  ),
  st_crs(tracts_final_sf)$epsg == 2263,
  st_crs(rail_entrances_sf)$epsg == 2263,
  st_crs(tract_points_sf)$epsg == 2263)

message("Supplementary data integration setup completed.")

# 2. Commuter rail station cleaning ------------------------

# Clean commuter rail station attributes

commuter_rail_clean <- commuter_rail_raw %>%
  mutate(
    railroad = str_to_upper(str_trim(railroad)),
    code = str_trim(code),
    station_name = str_squish(station_name),
    branch = str_squish(branch),
    latitude = as.numeric(latitude),
    longitude = as.numeric(longitude),
    zone = as.numeric(zone),
    accessibility = str_to_upper(
      str_trim(accessibility)
    ),
    commuter_station_id = paste(
      railroad, code, sep = "_"
    ),
    rail_mode = case_when(
      railroad == "LIRR" ~ "Long Island Rail Road",
      railroad == "MNR" ~ "Metro-North Railroad",
      TRUE ~ NA_character_
    ),
    accessibility_label = case_when(
      accessibility == "FULL" ~ "Fully accessible",
      accessibility == "PARTIAL" ~ "Partially accessible",
      accessibility == "NONE" ~ "Not accessible",
      TRUE ~ "Unknown"
    )
  ) %>%
  select(
    commuter_station_id,
    railroad,
    rail_mode,
    code,
    station_name,
    branch,
    zone,
    latitude,
    longitude,
    accessibility,
    accessibility_label,
    station_url,
    parking_map_url
  )

# Review cleaned station attributes

dim(commuter_rail_clean)

glimpse(commuter_rail_clean)

# Check missing values

commuter_rail_clean %>%
  summarise(
    across(everything(), ~ sum(is.na(.x)))
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  arrange(desc(missing_values)) %>%
  print(n = Inf)

# Check duplicate station identifiers

commuter_rail_clean %>%
  count(commuter_station_id) %>%
  filter(n > 1)

# Review coordinate ranges

commuter_rail_clean %>%
  summarise(
    min_latitude = min(latitude, na.rm = TRUE),
    max_latitude = max(latitude, na.rm = TRUE),
    min_longitude = min(longitude, na.rm = TRUE),
    max_longitude = max(longitude, na.rm = TRUE)
  ) %>%
  print(width = Inf)

# Review station counts by railroad

commuter_rail_clean %>%
  count(rail_mode, sort = TRUE)

# Review station counts by branch

commuter_rail_clean %>%
  count(railroad, branch, sort = TRUE) %>%
  print(n = Inf)

# Review station accessibility

commuter_rail_clean %>%
  count(railroad, accessibility_label) %>%
  group_by(railroad) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup() %>%
  print(n = Inf)

# Review fare zones

commuter_rail_clean %>%
  count(railroad, zone) %>%
  arrange(railroad, zone) %>%
  print(n = Inf)

# Review complete station inventory

commuter_rail_clean %>%
  select(
    railroad,
    code,
    station_name,
    branch,
    zone
  ) %>%
  arrange(railroad, station_name) %>%
  print(n = Inf, width = Inf)

# Identify stations requiring service review

commuter_service_review <- commuter_rail_clean %>%
  filter(
    str_detect(
      station_name,
      regex(
        "Belmont|Elmont|Forest Hills|Kew Gardens|Yankees|Stadium|Meadowlands|Hillside|Boland|Special|Event",
        ignore_case = TRUE
      )
    )
  ) %>%
  select(
    railroad,
    code,
    station_name,
    branch,
    zone,
    station_url
  )

commuter_service_review %>%
  print(n = Inf, width = Inf)

# Convert station coordinates into spatial points

commuter_rail_sf <- commuter_rail_clean %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(2263)

# Review spatial dataset

commuter_rail_sf

st_crs(commuter_rail_sf)$epsg

st_bbox(commuter_rail_sf)

table(st_geometry_type(commuter_rail_sf))

# Validate station geometries

tibble(
  total_stations = nrow(commuter_rail_sf),
  unique_station_ids = n_distinct(
    commuter_rail_sf$commuter_station_id
  ),
  valid_geometries = sum(
    st_is_valid(commuter_rail_sf)
  ),
  empty_geometries = sum(
    st_is_empty(commuter_rail_sf)
  ),
  missing_coordinates = sum(
    is.na(commuter_rail_sf$latitude) |
      is.na(commuter_rail_sf$longitude)
  )
) %>%
  print(width = Inf)

# Review southeastern Queens stations

commuter_rail_clean %>%
  filter(
    str_detect(
      station_name,
      regex(
        "Rosedale|Laurelton|Locust Manor|St. Albans|Hollis|Queens Village",
        ignore_case = TRUE
      )
    )
  ) %>%
  select(
    station_name,
    railroad,
    branch,
    zone,
    accessibility_label,
    latitude,
    longitude
  ) %>%
  print(n = Inf, width = Inf)

# Confirm station cleaning

stopifnot(
  nrow(commuter_rail_clean) == 238,
  nrow(commuter_rail_sf) == 238,
  !anyNA(commuter_rail_clean$commuter_station_id),
  !anyDuplicated(
    commuter_rail_clean$commuter_station_id
  ),
  !anyNA(commuter_rail_clean$latitude),
  !anyNA(commuter_rail_clean$longitude),
  all(st_is_valid(commuter_rail_sf)),
  !any(st_is_empty(commuter_rail_sf)),
  st_crs(commuter_rail_sf)$epsg == 2263)

message("Commuter rail station cleaning completed.")

# 3. Commuter rail branch cleaning -------------------------

# Clean commuter rail branch attributes

commuter_branches_clean <- commuter_branches_raw %>%
  mutate(
    object_id = as.character(object_id),
    route_name = str_squish(route_name),
    route_code = str_to_upper(
      str_trim(route_code)
    ),
    branch_code = str_trim(branch_code),
    shape_length = as.numeric(shape_length))

# Review cleaned branch attributes

dim(commuter_branches_clean)

glimpse(commuter_branches_clean)

# Review branch inventory

commuter_branches_clean %>%
  select(-geometry) %>%
  arrange(route_code, route_name) %>%
  print(n = Inf, width = Inf)

# Review route classifications

commuter_branches_clean %>%
  count(route_code, sort = TRUE)

# Check missing values

commuter_branches_clean %>%
  summarise(
    across(everything(), ~ sum(is.na(.x)))
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  print(n = Inf)

# Check duplicate branch identifiers

commuter_branches_clean %>%
  count(object_id) %>%
  filter(n > 1)

# Convert branch geometry into spatial features

commuter_branches_sf <- commuter_branches_clean %>%
  st_as_sf(
    wkt = "geometry",
    crs = 4326
  ) %>%
  st_transform(2263)

# Review projected branch geometries

commuter_branches_sf

st_crs(commuter_branches_sf)$epsg

st_bbox(commuter_branches_sf)

table(st_geometry_type(commuter_branches_sf))

# Calculate projected branch lengths

commuter_branches_sf <- commuter_branches_sf %>%
  mutate(
    branch_length_miles = as.numeric(
      units::set_units(
        st_length(geometry), "mi")
    )
  )

# Review branch lengths

commuter_branches_sf %>%
  st_drop_geometry() %>%
  select(
    route_name,
    route_code,
    branch_code,
    shape_length,
    branch_length_miles
  ) %>%
  arrange(route_code, route_name) %>%
  print(n = Inf, width = Inf)

# Summarize branch geometry validation

commuter_branch_validation <- tibble(
  total_branches = nrow(commuter_branches_sf),
  unique_branch_ids = n_distinct(
    commuter_branches_sf$object_id
  ),
  valid_geometries = sum(
    st_is_valid(commuter_branches_sf)
  ),
  empty_geometries = sum(
    st_is_empty(commuter_branches_sf)
  ),
  missing_branch_codes = sum(
    is.na(commuter_branches_sf$branch_code)
  ),
  missing_branch_lengths = sum(
    is.na(commuter_branches_sf$branch_length_miles)
  ),
  nonpositive_branch_lengths = sum(
    commuter_branches_sf$branch_length_miles <= 0,
    na.rm = TRUE
  ),
  epsg = st_crs(commuter_branches_sf)$epsg)

commuter_branch_validation %>%
  print(width = Inf)

# Confirm branch cleaning

stopifnot(nrow(commuter_branches_clean) == 20,
  nrow(commuter_branches_sf) == 20,
  !anyNA(commuter_branches_sf$object_id),
  !anyDuplicated(
    commuter_branches_sf$object_id
  ),
  all(st_is_valid(commuter_branches_sf)),
  !any(st_is_empty(commuter_branches_sf)),
  !anyNA(commuter_branches_sf$branch_length_miles),
  all(commuter_branches_sf$branch_length_miles > 0),
  st_crs(commuter_branches_sf)$epsg == 2263)

message("Commuter rail branch cleaning completed.")

# 4. Expanded MTA rail network -----------------------------

# Define commuter rail service exclusions

commuter_service_exclusions <- tibble(
  commuter_station_id = c(
    "LIRR_BRT",
    "MNR_0BK",
    "MNR_1AT",
    "MNR_0MN",
    "MNR_1MP"
  ),
  exclusion_reason = c(
    "Special-event service",
    "Long-term closure",
    "Restricted service",
    "Restricted service",
    "Restricted service"))

# Review excluded station records

commuter_rail_clean %>%
  inner_join(commuter_service_exclusions,
    by = "commuter_station_id"
  ) %>%
  select(commuter_station_id,
    station_name,
    railroad,
    exclusion_reason
  ) %>%
  print(n = Inf, width = Inf)

# Assign service eligibility

commuter_rail_screened <- commuter_rail_sf %>%
  left_join(commuter_service_exclusions,
    by = "commuter_station_id"
  ) %>%
  mutate(
    service_eligible = is.na(exclusion_reason),
    service_status = if_else(
      service_eligible,
      "Included",
      "Excluded"))

# Review service screening results

commuter_rail_screened %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(railroad, service_status) %>%
  print(n = Inf)

# Retain eligible commuter rail stations

commuter_rail_eligible <- commuter_rail_screened %>%
  filter(service_eligible)

# Review eligible commuter rail inventory

commuter_rail_eligible %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(railroad, rail_mode)

# Review existing rail entrance classifications

rail_entrances_sf %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(transit_mode)

# Standardize existing rail entrance points

existing_rail_access <- rail_entrances_sf %>%
  mutate(
    access_point_id = paste0(
      "ENT_", row_number()
    ),
    rail_mode = case_when(
      transit_mode == "subway" ~
        "NYC Subway",
      transit_mode == "staten_island_railway" ~
        "Staten Island Railway",
      TRUE ~ NA_character_
    ),
    access_point_type = "Entrance",
    network_group = "Subway and SIR"
  ) %>%
  select(access_point_id,
    rail_mode,
    access_point_type,
    station_name,
    network_group)

# Standardize commuter rail station points

commuter_rail_access <- commuter_rail_eligible %>%
  mutate(access_point_id = commuter_station_id,
    access_point_type = "Station",
    network_group = "Commuter rail"
  ) %>%
  select(access_point_id,
    rail_mode,
    access_point_type,
    station_name,
    network_group
  )

# Standardize geometry column names

existing_rail_access <- existing_rail_access %>%
  rename(
    geometry = all_of(
      attr(existing_rail_access, "sf_column")))

commuter_rail_access <- commuter_rail_access %>%
  rename(
    geometry = all_of(
      attr(commuter_rail_access, "sf_column")))

# Review standardized datasets

names(existing_rail_access)

names(commuter_rail_access)

existing_rail_access %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(rail_mode)

commuter_rail_access %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(rail_mode)

# Confirm compatible spatial datasets

stopifnot(
  identical(
    names(existing_rail_access),
    names(commuter_rail_access)
  ),
  st_crs(existing_rail_access) ==
    st_crs(commuter_rail_access),
  !anyNA(existing_rail_access$rail_mode),
  !anyNA(commuter_rail_access$rail_mode))

# Combine rail access points

expanded_rail_sf <- rbind(
  existing_rail_access,
  commuter_rail_access)

# Review expanded rail network

expanded_rail_sf

# Review access point counts by mode

expanded_rail_sf %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(
    rail_mode,
    access_point_type,
    sort = TRUE
  ) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  print(n = Inf, width = Inf)

# Review access point counts by network

expanded_rail_sf %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  count(network_group) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  print(width = Inf)

# Summarize expanded network validation

expanded_rail_validation <- tibble(
  existing_rail_points = nrow(
    existing_rail_access
  ),
  commuter_rail_inventory = nrow(
    commuter_rail_sf
  ),
  excluded_commuter_stations = sum(
    !commuter_rail_screened$service_eligible
  ),
  eligible_commuter_stations = nrow(
    commuter_rail_eligible
  ),
  expanded_access_points = nrow(
    expanded_rail_sf
  ),
  unique_access_point_ids = n_distinct(
    expanded_rail_sf$access_point_id
  ),
  valid_geometries = sum(
    st_is_valid(expanded_rail_sf)
  ),
  empty_geometries = sum(
    st_is_empty(expanded_rail_sf)
  ),
  missing_rail_modes = sum(
    is.na(expanded_rail_sf$rail_mode)
  ),
  epsg = st_crs(expanded_rail_sf)$epsg
)

expanded_rail_validation %>%
  print(width = Inf)

# Confirm expanded rail network

stopifnot(
  all(
    commuter_service_exclusions$commuter_station_id %in%
      commuter_rail_sf$commuter_station_id
  ),
  nrow(commuter_rail_screened) == 238,
  nrow(commuter_rail_eligible) == 233,
  nrow(existing_rail_access) == 2072,
  nrow(expanded_rail_sf) == 2305,
  !anyDuplicated(
    expanded_rail_sf$access_point_id
  ),
  !anyNA(expanded_rail_sf$rail_mode),
  all(st_is_valid(expanded_rail_sf)),
  !any(st_is_empty(expanded_rail_sf)),
  st_crs(expanded_rail_sf)$epsg == 2263)

message("Expanded MTA rail network completed.")

# 5. Commuter rail proximity analysis ----------------------

# Validate census tract representative points

stopifnot(nrow(tract_points_sf) == 2325,
  !anyNA(tract_points_sf$geoid),
  !anyDuplicated(tract_points_sf$geoid),
  all(st_is_valid(tract_points_sf)),
  !any(st_is_empty(tract_points_sf)),
  st_crs(tract_points_sf) ==
    st_crs(commuter_rail_eligible))

# Separate commuter rail networks

lirr_eligible_sf <- commuter_rail_eligible %>%
  filter(railroad == "LIRR")

mnr_eligible_sf <- commuter_rail_eligible %>%
  filter(railroad == "MNR")

# Identify nearest commuter rail stations

nearest_commuter_index <- st_nearest_feature(
  tract_points_sf,
  commuter_rail_eligible)

nearest_lirr_index <- st_nearest_feature(
  tract_points_sf,
  lirr_eligible_sf)

nearest_mnr_index <- st_nearest_feature(
  tract_points_sf,
  mnr_eligible_sf)

# Calculate nearest commuter rail distances

nearest_commuter_distance <- st_distance(
  tract_points_sf,
  commuter_rail_eligible[nearest_commuter_index, ],
  by_element = TRUE)

nearest_lirr_distance <- st_distance(
  tract_points_sf,
  lirr_eligible_sf[nearest_lirr_index, ],
  by_element = TRUE)

nearest_mnr_distance <- st_distance(
  tract_points_sf,
  mnr_eligible_sf[nearest_mnr_index, ],
  by_element = TRUE)

# Identify stations within half a mile

commuter_half_mile_matches <- st_is_within_distance(
  tract_points_sf,
  commuter_rail_eligible,
  dist = units::set_units(0.5, "mi"))

lirr_half_mile_matches <- st_is_within_distance(
  tract_points_sf,
  lirr_eligible_sf,
  dist = units::set_units(0.5, "mi"))

mnr_half_mile_matches <- st_is_within_distance(
  tract_points_sf,
  mnr_eligible_sf,
  dist = units::set_units(0.5, "mi"))

# Create commuter rail proximity indicators

tract_commuter_proximity <- tibble(
  geoid = tract_points_sf$geoid,
  
  nearest_commuter_station_id =
    commuter_rail_eligible$commuter_station_id[
      nearest_commuter_index
    ],
  
  nearest_commuter_station =
    commuter_rail_eligible$station_name[
      nearest_commuter_index
    ],
  
  nearest_commuter_mode =
    commuter_rail_eligible$rail_mode[
      nearest_commuter_index
    ],
  
  nearest_commuter_branch =
    commuter_rail_eligible$branch[
      nearest_commuter_index
    ],
  
  nearest_commuter_zone =
    commuter_rail_eligible$zone[
      nearest_commuter_index
    ],
  
  nearest_commuter_accessibility =
    commuter_rail_eligible$accessibility_label[
      nearest_commuter_index
    ],
  
  nearest_commuter_station_miles = as.numeric(
    units::set_units(
      nearest_commuter_distance, "mi"
    )
  ),
  
  nearest_lirr_station =
    lirr_eligible_sf$station_name[
      nearest_lirr_index
    ],
  
  nearest_lirr_station_miles = as.numeric(
    units::set_units(
      nearest_lirr_distance, "mi"
    )
  ),
  
  nearest_mnr_station =
    mnr_eligible_sf$station_name[
      nearest_mnr_index
    ],
  
  nearest_mnr_station_miles = as.numeric(
    units::set_units(
      nearest_mnr_distance, "mi"
    )
  ),
  
  commuter_stations_half_mile =
    lengths(commuter_half_mile_matches),
  
  lirr_stations_half_mile =
    lengths(lirr_half_mile_matches),
  
  mnr_stations_half_mile =
    lengths(mnr_half_mile_matches)
) %>%
  mutate(
    commuter_proximity_category = case_when(
      nearest_commuter_station_miles <= 0.25 ~
        "High proximity",
      nearest_commuter_station_miles <= 0.50 ~
        "Moderate proximity",
      nearest_commuter_station_miles <= 1.00 ~
        "Limited proximity",
      nearest_commuter_station_miles > 1.00 ~
        "Very limited proximity",
      TRUE ~ NA_character_
    ),
    
    commuter_geographic_disadvantage =
      nearest_commuter_station_miles > 0.50)

# Review commuter rail proximity indicators

dim(tract_commuter_proximity)

glimpse(tract_commuter_proximity)

# Review distance distributions

summary(tract_commuter_proximity$
    nearest_commuter_station_miles)

summary(tract_commuter_proximity$
    nearest_lirr_station_miles)

summary(tract_commuter_proximity$
    nearest_mnr_station_miles)

# Review nearest commuter rail modes

tract_commuter_proximity %>%
  count(nearest_commuter_mode) %>%
  mutate(percentage = n / sum(n) * 100)

# Review commuter rail proximity categories

tract_commuter_proximity %>%
  count(commuter_proximity_category) %>%
  mutate(percentage = n / sum(n) * 100)

# Review geographic disadvantage

tract_commuter_proximity %>%
  count(commuter_geographic_disadvantage) %>%
  mutate(percentage = n / sum(n) * 100)

# Review nearby commuter rail station counts

tract_commuter_proximity %>%
  select(commuter_stations_half_mile,
    lirr_stations_half_mile,
    mnr_stations_half_mile
  ) %>%
  summary()

# Review most frequently assigned stations

tract_commuter_proximity %>%
  count(nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_mode,
    sort = TRUE
  ) %>%
  slice_head(n = 20) %>%
  print(n = Inf, width = Inf)

# Review proximity by borough

commuter_borough_summary <- tracts_final_raw %>%
  select(
    geoid,
    borough = boroname
  ) %>%
  left_join(
    tract_commuter_proximity,
    by = "geoid"
  ) %>%
  group_by(borough) %>%
  summarise(
    census_tracts = n(),
    
    mean_commuter_distance = mean(
      nearest_commuter_station_miles
    ),
    
    median_commuter_distance = median(
      nearest_commuter_station_miles
    ),
    
    mean_lirr_distance = mean(
      nearest_lirr_station_miles
    ),
    
    mean_mnr_distance = mean(
      nearest_mnr_station_miles
    ),
    
    tracts_within_half_mile = sum(
      nearest_commuter_station_miles <= 0.50
    ),
    
    pct_within_half_mile =
      tracts_within_half_mile /
      census_tracts * 100,
    
    tracts_beyond_half_mile = sum(
      commuter_geographic_disadvantage
    ),
    
    pct_beyond_half_mile =
      tracts_beyond_half_mile /
      census_tracts * 100,
    
    .groups = "drop")

commuter_borough_summary %>%
  print(width = Inf)

# Review southeastern Queens station catchments

tract_commuter_proximity %>%
  filter(
    nearest_commuter_station %in% c(
      "Rosedale",
      "Laurelton",
      "Locust Manor",
      "St. Albans",
      "Hollis",
      "Queens Village")
  ) %>%
  group_by(nearest_commuter_station) %>%
  summarise(
    assigned_tracts = n(),
    
    median_distance_miles = median(
      nearest_commuter_station_miles
    ),
    
    tracts_within_half_mile = sum(
      nearest_commuter_station_miles <= 0.50
    ),
    
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)

# Review Rosedale census tract case study

tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    neighborhood = ntaname,
    census_tract = ctlabel,
    population,
    nearest_rail_station,
    nearest_rail_entrance_miles
  ) %>%
  left_join(
    tract_commuter_proximity,
    by = "geoid"
  ) %>%
  filter(
    borough == "Queens",
    as.character(census_tract) == "664.01"
  ) %>%
  select(
    geoid,
    borough,
    neighborhood,
    census_tract,
    population,
    nearest_rail_station,
    nearest_rail_entrance_miles,
    nearest_commuter_station,
    nearest_commuter_station_miles,
    nearest_commuter_mode,
    nearest_commuter_zone,
    commuter_proximity_category
  ) %>%
  print(width = Inf)

# Summarize proximity validation

commuter_proximity_validation <- tibble(
  total_tracts = nrow(
    tract_commuter_proximity
  ),
  
  unique_geoids = n_distinct(
    tract_commuter_proximity$geoid
  ),
  
  missing_distances = sum(
    is.na(
      tract_commuter_proximity$
        nearest_commuter_station_miles)
  ),
  
  negative_distances = sum(
    tract_commuter_proximity$
      nearest_commuter_station_miles < 0
  ),
  
  missing_station_ids = sum(
    is.na(
      tract_commuter_proximity$
        nearest_commuter_station_id)
  ),
  
  missing_proximity_categories = sum(
    is.na(
      tract_commuter_proximity$
        commuter_proximity_category)
  ),
  
  distance_consistency = all(
    abs(
      tract_commuter_proximity$
        nearest_commuter_station_miles -
        pmin(
          tract_commuter_proximity$
            nearest_lirr_station_miles,
          tract_commuter_proximity$
            nearest_mnr_station_miles)
    ) < 0.000001
  ),
  
  station_count_consistency = all(
    tract_commuter_proximity$
      commuter_stations_half_mile ==
      tract_commuter_proximity$
      lirr_stations_half_mile +
      tract_commuter_proximity$
      mnr_stations_half_mile
  ),
  
  threshold_consistency = all(
    tract_commuter_proximity$
      commuter_geographic_disadvantage ==
      (
        tract_commuter_proximity$
          commuter_stations_half_mile == 0)
  )
)

commuter_proximity_validation %>%
  print(width = Inf)

# Confirm commuter rail proximity analysis

stopifnot(
  nrow(tract_commuter_proximity) == 2325,
  
  !anyNA(
    tract_commuter_proximity$geoid
  ),
  
  !anyDuplicated(
    tract_commuter_proximity$geoid
  ),
  
  setequal(
    tract_commuter_proximity$geoid,
    tracts_final_raw$geoid
  ),
  
  !anyNA(
    tract_commuter_proximity$
      nearest_commuter_station_id
  ),
  
  !anyNA(
    tract_commuter_proximity$
      nearest_commuter_station_miles
  ),
  
  all(
    is.finite(
      tract_commuter_proximity$
        nearest_commuter_station_miles
    )
  ),
  
  all(
    tract_commuter_proximity$
      nearest_commuter_station_miles >= 0
  ),
  
  !anyNA(
    tract_commuter_proximity$
      commuter_proximity_category
  ),
  
  commuter_proximity_validation$
    distance_consistency,
  
  commuter_proximity_validation$
    station_count_consistency,
  
  commuter_proximity_validation$
    threshold_consistency,
  
  nrow(commuter_borough_summary) == 5,
  
  !anyNA(commuter_borough_summary$borough),
  
  sum(commuter_borough_summary$census_tracts
  ) == 2325,
  
  sum(
    commuter_borough_summary$
      tracts_within_half_mile
  ) == 272,
  
  sum(
    commuter_borough_summary$
      tracts_beyond_half_mile
  ) == 2053
)

message("Commuter rail proximity analysis completed.")

# 6. Combined rail accessibility analysis ------------------

# Validate expanded rail network

stopifnot(nrow(expanded_rail_sf) == 2305,
  !anyNA(expanded_rail_sf$rail_mode),
  st_crs(tract_points_sf) ==
    st_crs(expanded_rail_sf),
  setequal(
    tract_commuter_proximity$geoid,
    tracts_final_raw$geoid)
)

# Identify nearest expanded rail access points

nearest_expanded_index <- st_nearest_feature(
  tract_points_sf,
  expanded_rail_sf
)

# Calculate expanded rail distances

nearest_expanded_distance <- st_distance(
  tract_points_sf,
  expanded_rail_sf[nearest_expanded_index, ],
  by_element = TRUE
)

# Identify expanded access points within half a mile

expanded_half_mile_matches <- st_is_within_distance(
  tract_points_sf,
  expanded_rail_sf,
  dist = units::set_units(0.5, "mi")
)

# Create expanded rail proximity indicators

tract_expanded_proximity <- tibble(
  geoid = tract_points_sf$geoid,
  
  nearest_expanded_access_id =
    expanded_rail_sf$access_point_id[
      nearest_expanded_index
    ],
  
  nearest_expanded_station =
    expanded_rail_sf$station_name[
      nearest_expanded_index
    ],
  
  nearest_expanded_mode =
    expanded_rail_sf$rail_mode[
      nearest_expanded_index
    ],
  
  nearest_expanded_access_type =
    expanded_rail_sf$access_point_type[
      nearest_expanded_index
    ],
  
  nearest_expanded_network =
    expanded_rail_sf$network_group[
      nearest_expanded_index
    ],
  
  nearest_expanded_rail_miles = as.numeric(
    units::set_units(
      nearest_expanded_distance, "mi"
    )
  ),
  
  expanded_access_points_half_mile =
    lengths(expanded_half_mile_matches)
)

# Integrate original and supplementary distances

tract_combined_accessibility <- tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    neighborhood = ntaname,
    census_tract = ctlabel,
    population,
    nearest_rail_station,
    nearest_rail_entrance_miles,
    rail_entrances_half_mile,
    geographic_disadvantage
  ) %>%
  left_join(
    tract_commuter_proximity,
    by = "geoid"
  ) %>%
  left_join(
    tract_expanded_proximity,
    by = "geoid"
  ) %>%
  mutate(
    original_rail_within_half_mile =
      nearest_rail_entrance_miles <= 0.50,
    
    commuter_rail_within_half_mile =
      nearest_commuter_station_miles <= 0.50,
    
    expanded_rail_within_half_mile =
      nearest_expanded_rail_miles <= 0.50,
    
    combined_accessibility_category = case_when(
      original_rail_within_half_mile &
        commuter_rail_within_half_mile ~
        "Both networks",
      
      original_rail_within_half_mile &
        !commuter_rail_within_half_mile ~
        "Subway and SIR only",
      
      !original_rail_within_half_mile &
        commuter_rail_within_half_mile ~
        "Commuter rail only",
      
      !original_rail_within_half_mile &
        !commuter_rail_within_half_mile ~
        "Neither network",
      
      TRUE ~ NA_character_
    ),
    
    expanded_proximity_category = case_when(
      nearest_expanded_rail_miles <= 0.25 ~
        "High proximity",
      nearest_expanded_rail_miles <= 0.50 ~
        "Moderate proximity",
      nearest_expanded_rail_miles <= 1.00 ~
        "Limited proximity",
      nearest_expanded_rail_miles > 1.00 ~
        "Very limited proximity",
      TRUE ~ NA_character_
    ),
    
    rail_distance_reduction_miles = pmax(
      nearest_rail_entrance_miles -
        nearest_expanded_rail_miles,
      0
    ),
    
    rail_distance_reduction_pct = if_else(
      nearest_rail_entrance_miles > 0,
      rail_distance_reduction_miles /
        nearest_rail_entrance_miles * 100,
      NA_real_
    ),
    
    commuter_rail_closer =
      nearest_commuter_station_miles <
      nearest_rail_entrance_miles - 0.000001,
    
    newly_covered_by_commuter_rail =
      !original_rail_within_half_mile &
      expanded_rail_within_half_mile,
    
    expanded_geographic_disadvantage =
      nearest_expanded_rail_miles > 0.50)

# Review combined accessibility indicators

dim(tract_combined_accessibility)

glimpse(tract_combined_accessibility)

# Review expanded rail distance distribution

summary(tract_combined_accessibility$
    nearest_expanded_rail_miles)

# Review nearest expanded rail modes

tract_combined_accessibility %>%
  count(nearest_expanded_mode, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  print(n = Inf, width = Inf)

# Review expanded proximity categories

tract_combined_accessibility %>%
  count(expanded_proximity_category) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

# Summarize combined accessibility categories

combined_accessibility_summary <-
  tract_combined_accessibility %>%
  group_by(combined_accessibility_category) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  ) %>%
  mutate(
    pct_tracts =
      census_tracts / sum(census_tracts) * 100,
    
    pct_population =
      population / sum(population) * 100
  )

combined_accessibility_summary %>%
  print(n = Inf, width = Inf)

# Compare original and expanded rail accessibility

combined_network_summary <-
  tract_combined_accessibility %>%
  summarise(
    total_tracts = n(),
    
    original_mean_distance = mean(
      nearest_rail_entrance_miles
    ),
    
    expanded_mean_distance = mean(
      nearest_expanded_rail_miles
    ),
    
    original_median_distance = median(
      nearest_rail_entrance_miles
    ),
    
    expanded_median_distance = median(
      nearest_expanded_rail_miles
    ),
    
    original_covered_tracts = sum(
      original_rail_within_half_mile
    ),
    
    expanded_covered_tracts = sum(
      expanded_rail_within_half_mile
    ),
    
    original_disadvantaged_tracts = sum(
      geographic_disadvantage
    ),
    
    expanded_disadvantaged_tracts = sum(
      expanded_geographic_disadvantage
    ),
    
    tracts_with_closer_commuter_rail = sum(
      commuter_rail_closer
    ),
    
    newly_covered_tracts = sum(
      newly_covered_by_commuter_rail
    ),
    
    original_coverage_pct =
      original_covered_tracts /
      total_tracts * 100,
    
    expanded_coverage_pct =
      expanded_covered_tracts /
      total_tracts * 100,
    
    coverage_improvement_pp =
      expanded_coverage_pct -
      original_coverage_pct,
    
    geographic_disadvantage_reduction_pct =
      newly_covered_tracts /
      original_disadvantaged_tracts * 100
  )

combined_network_summary %>%
  print(width = Inf)

# Review distance reductions

tract_combined_accessibility %>%
  filter(commuter_rail_closer) %>%
  summarise(
    census_tracts = n(),
    
    mean_reduction_miles = mean(
      rail_distance_reduction_miles
    ),
    
    median_reduction_miles = median(
      rail_distance_reduction_miles
    ),
    
    maximum_reduction_miles = max(
      rail_distance_reduction_miles
    ),
    
    mean_reduction_pct = mean(
      rail_distance_reduction_pct,
      na.rm = TRUE
    )
  ) %>%
  print(width = Inf)

# Summarize accessibility improvements by borough

combined_borough_summary <-
  tract_combined_accessibility %>%
  group_by(borough) %>%
  summarise(
    census_tracts = n(),
    
    original_mean_distance = mean(
      nearest_rail_entrance_miles
    ),
    
    expanded_mean_distance = mean(
      nearest_expanded_rail_miles
    ),
    
    original_covered_tracts = sum(
      original_rail_within_half_mile
    ),
    
    expanded_covered_tracts = sum(
      expanded_rail_within_half_mile
    ),
    
    closer_commuter_rail_tracts = sum(
      commuter_rail_closer
    ),
    
    newly_covered_tracts = sum(
      newly_covered_by_commuter_rail
    ),
    
    remaining_disadvantaged_tracts = sum(
      expanded_geographic_disadvantage
    ),
    
    original_coverage_pct =
      original_covered_tracts /
      census_tracts * 100,
    
    expanded_coverage_pct =
      expanded_covered_tracts /
      census_tracts * 100,
    
    coverage_improvement_pp =
      expanded_coverage_pct -
      original_coverage_pct,
    
    .groups = "drop"
  )

combined_borough_summary %>%
  print(n = Inf, width = Inf)

# Review population in newly covered tracts

tract_combined_accessibility %>%
  filter(newly_covered_by_commuter_rail) %>%
  group_by(borough) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)

# Identify commuter stations filling geographic gaps

commuter_gap_station_summary <-
  tract_combined_accessibility %>%
  filter(newly_covered_by_commuter_rail) %>%
  group_by(
    nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_mode
  ) %>%
  summarise(
    newly_covered_tracts = n(),
    population = sum(population),
    
    mean_distance_reduction = mean(
      rail_distance_reduction_miles
    ),
    
    .groups = "drop"
  ) %>%
  arrange(desc(newly_covered_tracts))

commuter_gap_station_summary %>%
  print(n = Inf, width = Inf)

# Review newly covered census tracts

tract_combined_accessibility %>%
  filter(newly_covered_by_commuter_rail) %>%
  select(
    geoid,
    borough,
    neighborhood,
    census_tract,
    population,
    nearest_rail_station,
    nearest_rail_entrance_miles,
    nearest_commuter_station,
    nearest_commuter_station_miles,
    rail_distance_reduction_miles
  ) %>%
  arrange(desc(rail_distance_reduction_miles)) %>%
  slice_head(n = 20) %>%
  print(n = Inf, width = Inf)

# Review Rosedale case study

tract_combined_accessibility %>%
  filter(geoid == "36081066401") %>%
  select(
    geoid,
    neighborhood,
    nearest_rail_entrance_miles,
    nearest_commuter_station,
    nearest_commuter_station_miles,
    nearest_expanded_rail_miles,
    rail_distance_reduction_miles,
    rail_distance_reduction_pct,
    combined_accessibility_category,
    expanded_geographic_disadvantage
  ) %>%
  print(width = Inf)

# Summarize combined accessibility validation

combined_accessibility_validation <-
  tract_combined_accessibility %>%
  summarise(
    total_tracts = n(),
    
    unique_geoids = n_distinct(geoid),
    
    missing_expanded_distances = sum(
      is.na(nearest_expanded_rail_miles)
    ),
    
    missing_categories = sum(
      is.na(combined_accessibility_category)
    ),
    
    negative_distances = sum(
      nearest_expanded_rail_miles < 0
    ),
    
    distance_consistency = all(
      abs(
        nearest_expanded_rail_miles -
          pmin(
            nearest_rail_entrance_miles,
            nearest_commuter_station_miles
          )
      ) < 0.000001
    ),
    
    no_distance_increase = all(
      nearest_expanded_rail_miles <=
        nearest_rail_entrance_miles + 0.000001
    ),
    
    access_count_consistency = all(
      expanded_access_points_half_mile ==
        rail_entrances_half_mile +
        commuter_stations_half_mile
    ),
    
    threshold_consistency = all(
      expanded_rail_within_half_mile ==
        (
          original_rail_within_half_mile |
            commuter_rail_within_half_mile
        )
    ),
    
    geographic_flag_consistency = all(
      geographic_disadvantage ==
        !original_rail_within_half_mile
    ),
    
    newly_covered_consistency = all(
      newly_covered_by_commuter_rail ==
        (
          combined_accessibility_category ==
            "Commuter rail only"
        )
    ),
    
    remaining_gap_consistency = all(
      expanded_geographic_disadvantage ==
        (
          combined_accessibility_category ==
            "Neither network"
        )
    )
  )

combined_accessibility_validation %>%
  print(width = Inf)

# Confirm combined accessibility analysis

stopifnot(
  nrow(tract_combined_accessibility) == 2325,
  
  !anyDuplicated(
    tract_combined_accessibility$geoid
  ),
  
  !anyNA(
    tract_combined_accessibility$
      nearest_expanded_rail_miles
  ),
  
  !anyNA(
    tract_combined_accessibility$
      combined_accessibility_category
  ),
  
  all(
    is.finite(
      tract_combined_accessibility$
        nearest_expanded_rail_miles
    )
  ),
  
  all(
    tract_combined_accessibility$
      nearest_expanded_rail_miles >= 0
  ),
  
  combined_accessibility_validation$
    distance_consistency,
  
  combined_accessibility_validation$
    no_distance_increase,
  
  combined_accessibility_validation$
    access_count_consistency,
  
  combined_accessibility_validation$
    threshold_consistency,
  
  combined_accessibility_validation$
    geographic_flag_consistency,
  
  combined_accessibility_validation$
    newly_covered_consistency,
  
  combined_accessibility_validation$
    remaining_gap_consistency,
  
  sum(
    combined_accessibility_summary$census_tracts
  ) == 2325,
  
  sum(
    combined_accessibility_summary$population
  ) == sum(tracts_final_raw$population),
  
  combined_network_summary$
    original_covered_tracts == 1547,
  
  combined_network_summary$
    original_disadvantaged_tracts == 778,
  
  combined_network_summary$
    expanded_covered_tracts ==
    combined_network_summary$
    original_covered_tracts +
    combined_network_summary$
    newly_covered_tracts)

message("Combined rail accessibility analysis completed.")

# 7. Geographic accessibility sensitivity analysis ---------

# Integrate original disadvantage indicators

tract_expanded_disadvantage <- tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    neighborhood = ntaname,
    census_tract = ctlabel,
    population,
    environmental_disadvantage,
    geographic_disadvantage,
    financial_disadvantage_solo,
    financial_disadvantage_shared,
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared
  ) %>%
  left_join(
    tract_combined_accessibility %>%
      select(
        geoid,
        nearest_expanded_station,
        nearest_expanded_mode,
        nearest_expanded_rail_miles,
        combined_accessibility_category,
        newly_covered_by_commuter_rail,
        expanded_geographic_disadvantage
      ),
    by = "geoid"
  ) %>%
  mutate(
    cumulative_disadvantage_expanded_solo =
      as.integer(environmental_disadvantage) +
      as.integer(expanded_geographic_disadvantage) +
      as.integer(financial_disadvantage_solo),
    
    cumulative_disadvantage_expanded_shared =
      as.integer(environmental_disadvantage) +
      as.integer(expanded_geographic_disadvantage) +
      as.integer(financial_disadvantage_shared),
    
    disadvantage_reduction_solo =
      cumulative_disadvantage_score -
      cumulative_disadvantage_expanded_solo,
    
    disadvantage_reduction_shared =
      cumulative_disadvantage_shared -
      cumulative_disadvantage_expanded_shared,
    
    expanded_disadvantage_category = case_when(
      cumulative_disadvantage_expanded_solo == 0 ~
        "No identified disadvantage",
      cumulative_disadvantage_expanded_solo == 1 ~
        "One disadvantage",
      cumulative_disadvantage_expanded_solo == 2 ~
        "Two disadvantages",
      cumulative_disadvantage_expanded_solo == 3 ~
        "Three disadvantages",
      TRUE ~ "Insufficient data"
    )
  )

# Review expanded disadvantage indicators

dim(tract_expanded_disadvantage)

glimpse(tract_expanded_disadvantage)

# Review original and expanded scores

tract_expanded_disadvantage %>%
  count(cumulative_disadvantage_score)

tract_expanded_disadvantage %>%
  count(cumulative_disadvantage_expanded_solo)

tract_expanded_disadvantage %>%
  count(cumulative_disadvantage_shared)

tract_expanded_disadvantage %>%
  count(cumulative_disadvantage_expanded_shared)

# Compare all four scenarios

expanded_sensitivity_long <-
  tract_expanded_disadvantage %>%
  select(
    geoid,
    borough,
    population,
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_expanded_shared
  ) %>%
  pivot_longer(
    cols = starts_with("cumulative_disadvantage"),
    names_to = "scenario",
    values_to = "disadvantage_score"
  ) %>%
  mutate(
    scenario = recode(
      scenario,
      cumulative_disadvantage_score =
        "Original network - Solo",
      cumulative_disadvantage_shared =
        "Original network - Shared",
      cumulative_disadvantage_expanded_solo =
        "Expanded network - Solo",
      cumulative_disadvantage_expanded_shared =
        "Expanded network - Shared"
    )
  )

# Summarize disadvantage distributions

expanded_sensitivity_summary <-
  expanded_sensitivity_long %>%
  group_by(scenario, disadvantage_score) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  ) %>%
  group_by(scenario) %>%
  mutate(
    pct_all_tracts =
      census_tracts / sum(census_tracts) * 100,
    
    pct_all_population =
      population / sum(population) * 100,
    
    pct_complete_tracts = if_else(
      !is.na(disadvantage_score),
      census_tracts /
        sum(census_tracts[!is.na(disadvantage_score)]) *
        100,
      NA_real_
    )
  ) %>%
  ungroup()

expanded_sensitivity_summary %>%
  print(n = Inf, width = Inf)

# Summarize cumulative disadvantage by scenario

expanded_scenario_summary <-
  expanded_sensitivity_long %>%
  group_by(scenario) %>%
  summarise(
    total_tracts = n(),
    
    complete_tracts = sum(
      !is.na(disadvantage_score)
    ),
    
    incomplete_tracts = sum(
      is.na(disadvantage_score)
    ),
    
    complete_population = sum(
      population[!is.na(disadvantage_score)]
    ),
    
    mean_disadvantage_score = mean(
      disadvantage_score,
      na.rm = TRUE
    ),
    
    tracts_no_disadvantage = sum(
      disadvantage_score == 0,
      na.rm = TRUE
    ),
    
    tracts_one_or_more = sum(
      disadvantage_score >= 1,
      na.rm = TRUE
    ),
    
    tracts_two_or_more = sum(
      disadvantage_score >= 2,
      na.rm = TRUE
    ),
    
    tracts_three_disadvantages = sum(
      disadvantage_score == 3,
      na.rm = TRUE
    ),
    
    pct_two_or_more =
      tracts_two_or_more /
      complete_tracts * 100,
    
    pct_three_disadvantages =
      tracts_three_disadvantages /
      complete_tracts * 100,
    
    .groups = "drop"
  )

expanded_scenario_summary %>%
  print(n = Inf, width = Inf)

# Review score transitions for solo housing

expanded_solo_transition <-
  tract_expanded_disadvantage %>%
  count(
    cumulative_disadvantage_score,
    cumulative_disadvantage_expanded_solo,
    name = "census_tracts"
  )

expanded_solo_transition %>%
  print(n = Inf, width = Inf)

# Review score transitions for shared housing

expanded_shared_transition <-
  tract_expanded_disadvantage %>%
  count(
    cumulative_disadvantage_shared,
    cumulative_disadvantage_expanded_shared,
    name = "census_tracts"
  )

expanded_shared_transition %>%
  print(n = Inf, width = Inf)

# Review disadvantage reductions by borough

expanded_disadvantage_borough_summary <-
  tract_expanded_disadvantage %>%
  group_by(borough) %>%
  summarise(
    census_tracts = n(),
    
    newly_covered_tracts = sum(
      newly_covered_by_commuter_rail
    ),
    
    complete_solo_tracts = sum(
      !is.na(cumulative_disadvantage_score)
    ),
    
    reduced_solo_scores = sum(
      disadvantage_reduction_solo == 1,
      na.rm = TRUE
    ),
    
    reduced_shared_scores = sum(
      disadvantage_reduction_shared == 1,
      na.rm = TRUE
    ),
    
    original_triple_disadvantage = sum(
      cumulative_disadvantage_score == 3,
      na.rm = TRUE
    ),
    
    expanded_triple_disadvantage = sum(
      cumulative_disadvantage_expanded_solo == 3,
      na.rm = TRUE
    ),
    
    triple_disadvantage_reduction =
      original_triple_disadvantage -
      expanded_triple_disadvantage,
    
    .groups = "drop"
  )

expanded_disadvantage_borough_summary %>%
  print(n = Inf, width = Inf)

# Review newly covered tracts with missing indicators

tract_expanded_disadvantage %>%
  filter(newly_covered_by_commuter_rail) %>%
  summarise(
    newly_covered_tracts = n(),
    
    complete_solo_scores = sum(
      !is.na(cumulative_disadvantage_score)
    ),
    
    incomplete_solo_scores = sum(
      is.na(cumulative_disadvantage_score)
    ),
    
    complete_shared_scores = sum(
      !is.na(cumulative_disadvantage_shared)
    ),
    
    incomplete_shared_scores = sum(
      is.na(cumulative_disadvantage_shared)
    )
  ) %>%
  print(width = Inf)

# Review tracts leaving triple disadvantage

tract_expanded_disadvantage %>%
  filter(
    cumulative_disadvantage_score == 3,
    cumulative_disadvantage_expanded_solo == 2
  ) %>%
  select(
    geoid,
    borough,
    neighborhood,
    census_tract,
    population,
    nearest_expanded_station,
    nearest_expanded_rail_miles,
    cumulative_disadvantage_score,
    cumulative_disadvantage_expanded_solo
  ) %>%
  arrange(nearest_expanded_rail_miles) %>%
  print(n = Inf, width = Inf)

# Review selected Queens case studies

tract_expanded_disadvantage %>%
  filter(
    geoid %in% c(
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200",
      "36081147900",
      "36081148300"
    )
  ) %>%
  select(
    geoid,
    neighborhood,
    census_tract,
    environmental_disadvantage,
    geographic_disadvantage,
    expanded_geographic_disadvantage,
    financial_disadvantage_solo,
    cumulative_disadvantage_score,
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_expanded_shared
  ) %>%
  print(n = Inf, width = Inf)

# Validate expanded disadvantage indicators

expanded_disadvantage_validation <-
  tract_expanded_disadvantage %>%
  summarise(
    total_tracts = n(),
    
    unique_geoids = n_distinct(geoid),
    
    missing_geographic_flags = sum(
      is.na(expanded_geographic_disadvantage)
    ),
    
    newly_covered_tracts = sum(
      newly_covered_by_commuter_rail
    ),
    
    original_solo_missing = sum(
      is.na(cumulative_disadvantage_score)
    ),
    
    expanded_solo_missing = sum(
      is.na(cumulative_disadvantage_expanded_solo)
    ),
    
    solo_missingness_preserved = all(
      is.na(cumulative_disadvantage_score) ==
        is.na(cumulative_disadvantage_expanded_solo)
    ),
    
    shared_missingness_preserved = all(
      is.na(cumulative_disadvantage_shared) ==
        is.na(cumulative_disadvantage_expanded_shared)
    ),
    
    solo_score_range_valid = all(
      cumulative_disadvantage_expanded_solo %in% 0:3 |
        is.na(cumulative_disadvantage_expanded_solo)
    ),
    
    shared_score_range_valid = all(
      cumulative_disadvantage_expanded_shared %in% 0:3 |
        is.na(cumulative_disadvantage_expanded_shared)
    ),
    
    no_solo_score_increase = all(
      disadvantage_reduction_solo >= 0,
      na.rm = TRUE
    ),
    
    no_shared_score_increase = all(
      disadvantage_reduction_shared >= 0,
      na.rm = TRUE
    ),
    
    solo_reduction_consistency = all(
      disadvantage_reduction_solo ==
        as.integer(newly_covered_by_commuter_rail),
      na.rm = TRUE
    ),
    
    shared_reduction_consistency = all(
      disadvantage_reduction_shared ==
        as.integer(newly_covered_by_commuter_rail),
      na.rm = TRUE
    )
  )

expanded_disadvantage_validation %>%
  print(width = Inf)

# Confirm sensitivity analysis

stopifnot(
  nrow(tract_expanded_disadvantage) == 2325,
  
  !anyNA(tract_expanded_disadvantage$geoid),
  
  !anyDuplicated(
    tract_expanded_disadvantage$geoid
  ),
  
  nrow(expanded_sensitivity_long) == 9300,
  
  expanded_disadvantage_validation$
    missing_geographic_flags == 0,
  
  expanded_disadvantage_validation$
    newly_covered_tracts == 77,
  
  expanded_disadvantage_validation$
    original_solo_missing == 171,
  
  expanded_disadvantage_validation$
    expanded_solo_missing == 171,
  
  expanded_disadvantage_validation$
    solo_missingness_preserved,
  
  expanded_disadvantage_validation$
    shared_missingness_preserved,
  
  expanded_disadvantage_validation$
    solo_score_range_valid,
  
  expanded_disadvantage_validation$
    shared_score_range_valid,
  
  expanded_disadvantage_validation$
    no_solo_score_increase,
  
  expanded_disadvantage_validation$
    no_shared_score_increase,
  
  expanded_disadvantage_validation$
    solo_reduction_consistency,
  
  expanded_disadvantage_validation$
    shared_reduction_consistency
)

message("Geographic accessibility sensitivity analysis completed.")

# 8. NTA environmental indicator cleaning ------------------

# Import environmental indicators

nta_environmental_raw <- read_csv(
  "data_raw/nyc_nta_environmental_indicators.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

# Import environmental boundaries

nta_environmental_sf <- st_read(
  "data_raw/nyc_nta_environmental.gpkg",
  quiet = TRUE
) %>%
  clean_names()

# Import environmental data dictionary

environmental_dictionary <- read_excel(
  "references/nyc_urban_heat_data_dictionary.xlsx",
  sheet = "Sheet1"
) %>%
  clean_names()

# Identify temperature observation columns

surface_temp_columns <- names(
  nta_environmental_raw
) %>%
  str_subset("^st_[0-9]{8}$") %>%
  sort()

air_temp_columns <- names(
  nta_environmental_raw
) %>%
  str_subset("^at_[0-9]{8}$") %>%
  sort()

air_heat_index_columns <- names(
  nta_environmental_raw
) %>%
  str_subset("^ahi_[0-9]{8}$") %>%
  sort()

# Review available observation dates

environmental_observation_dates <- tibble(
  observation_date = as.Date(
    str_remove(surface_temp_columns, "^st_"),
    format = "%Y%m%d"
  )
)

environmental_observation_dates %>%
  print(n = Inf)

# Confirm matching observation dates

stopifnot(
  length(surface_temp_columns) == 23,
  length(air_temp_columns) == 23,
  length(air_heat_index_columns) == 23,
  
  setequal(
    str_remove(surface_temp_columns, "^st_"),
    str_remove(air_temp_columns, "^at_")
  ),
  
  setequal(
    str_remove(surface_temp_columns, "^st_"),
    str_remove(air_heat_index_columns, "^ahi_")
  )
)

# Define numeric environmental variables

environmental_numeric_columns <- c(
  surface_temp_columns,
  air_temp_columns,
  air_heat_index_columns,
  "percent_cool_roof_area",
  "nyc_heat_vulnerability",
  "percent_impervious_surface",
  "percent_permeable_surface",
  "percent_tree_cover",
  "mrt_2pm",
  "percent_mrt_less_than_110f",
  "avg_st_difference_from_parks",
  "outdooor_heat_exposure_index"
)

# Identify invalid environmental observations

environmental_invalid_values <-
  nta_environmental_raw %>%
  select(
    ntacode,
    ntaname,
    boroname,
    all_of(environmental_numeric_columns)
  ) %>%
  pivot_longer(
    cols = all_of(environmental_numeric_columns),
    names_to = "variable",
    values_to = "raw_value"
  ) %>%
  mutate(
    numeric_value = suppressWarnings(
      as.numeric(raw_value)
    ),
    
    issue = case_when(
      is.na(raw_value) ~ NA_character_,
      is.na(numeric_value) ~ "Non-numeric value",
      is.infinite(numeric_value) ~ "Infinite value",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(issue))

# Review invalid observations

environmental_invalid_values %>%
  count(
    variable,
    raw_value,
    issue,
    sort = TRUE
  ) %>%
  print(n = Inf, width = Inf)

# Review affected neighborhoods

environmental_invalid_values %>%
  distinct(ntacode, ntaname, boroname) %>%
  print(n = Inf, width = Inf)

# Define numeric cleaning function

clean_environmental_numeric <- function(x) {
  
  values <- suppressWarnings(
    as.numeric(x)
  )
  
  values[!is.finite(values)] <- NA_real_
  
  values
}

# Clean environmental indicators

nta_environmental_clean <-
  nta_environmental_raw %>%
  mutate(
    ntacode = str_trim(ntacode),
    ntaname = str_squish(ntaname),
    boroname = str_squish(boroname),
    
    across(
      all_of(environmental_numeric_columns),
      clean_environmental_numeric
    )
  )

# Review cleaned indicators

dim(nta_environmental_clean)

glimpse(nta_environmental_clean)

# Review numeric conversion

environmental_conversion_summary <- tibble(
  variable = environmental_numeric_columns,
  
  original_missing = map_int(
    environmental_numeric_columns,
    ~ sum(is.na(nta_environmental_raw[[.x]]))
  ),
  
  cleaned_missing = map_int(
    environmental_numeric_columns,
    ~ sum(is.na(nta_environmental_clean[[.x]]))
  )
) %>%
  mutate(
    additional_missing =
      cleaned_missing - original_missing
  )

environmental_conversion_summary %>%
  filter(
    original_missing > 0 |
      additional_missing > 0
  ) %>%
  print(n = Inf, width = Inf)

# Confirm invalid values were removed

stopifnot(
  nrow(environmental_invalid_values) == 29,
  
  n_distinct(
    environmental_invalid_values$ntacode
  ) == 19,
  
  sum(
    environmental_conversion_summary$
      additional_missing
  ) == nrow(environmental_invalid_values),
  
  all(
    map_lgl(
      nta_environmental_clean[
        environmental_numeric_columns
      ],
      ~ all(is.na(.x) | is.finite(.x))
    )
  )
)

# Define historical maximum function

environmental_maximum <- function(x) {
  
  valid_values <- x[is.finite(x)]
  
  if (length(valid_values) == 0) {
    return(NA_real_)
  }
  
  max(valid_values)
}

# Define maximum observation date function

environmental_maximum_date <- function(x, columns) {
  
  if (!any(is.finite(x))) {
    return(NA_character_)
  }
  
  x[!is.finite(x)] <- NA_real_
  
  str_remove(
    columns[which.max(x)],
    "^(st_|at_|ahi_)"
  )
}

# Calculate historical temperature summaries

nta_environmental_clean <-
  nta_environmental_clean %>%
  rowwise() %>%
  mutate(
    surface_observations = sum(
      is.finite(
        c_across(all_of(surface_temp_columns))
      )
    ),
    
    air_observations = sum(
      is.finite(
        c_across(all_of(air_temp_columns))
      )
    ),
    
    air_heat_index_observations = sum(
      is.finite(
        c_across(all_of(air_heat_index_columns))
      )
    ),
    
    historical_max_surface_temp_f =
      environmental_maximum(
        c_across(all_of(surface_temp_columns))
      ),
    
    historical_max_air_temp_f =
      environmental_maximum(
        c_across(all_of(air_temp_columns))
      ),
    
    historical_max_air_heat_index_f =
      environmental_maximum(
        c_across(all_of(air_heat_index_columns))
      ),
    
    historical_max_surface_date =
      environmental_maximum_date(
        c_across(all_of(surface_temp_columns)),
        surface_temp_columns
      ),
    
    historical_max_air_date =
      environmental_maximum_date(
        c_across(all_of(air_temp_columns)),
        air_temp_columns
      ),
    
    historical_max_air_heat_index_date =
      environmental_maximum_date(
        c_across(all_of(air_heat_index_columns)),
        air_heat_index_columns
      )
  ) %>%
  ungroup() %>%
  mutate(
    across(
      c(
        historical_max_surface_date,
        historical_max_air_date,
        historical_max_air_heat_index_date
      ),
      ~ as.Date(.x, format = "%Y%m%d")
    )
  )

# Prepare supplementary environmental indicators

nta_environmental_indicators <-
  nta_environmental_clean %>%
  transmute(
    environmental_nta_code = ntacode,
    environmental_nta_name = ntaname,
    environmental_borough = boroname,
    
    nta_surface_temp_20230902_f =
      st_20230902,
    
    nta_air_temp_20230902_f =
      at_20230902,
    
    nta_air_heat_index_20230902_f =
      ahi_20230902,
    
    historical_max_surface_temp_f,
    historical_max_surface_date,
    
    historical_max_air_temp_f,
    historical_max_air_date,
    
    historical_max_air_heat_index_f,
    historical_max_air_heat_index_date,
    
    surface_observations,
    air_observations,
    air_heat_index_observations,
    
    nta_tree_cover_pct =
      percent_tree_cover,
    
    nta_impervious_surface_pct =
      percent_impervious_surface,
    
    nta_permeable_surface_pct =
      percent_permeable_surface,
    
    nta_cool_roof_pct =
      percent_cool_roof_area,
    
    nta_mean_radiant_temp_f =
      mrt_2pm,
    
    nta_mrt_below_110_raw =
      percent_mrt_less_than_110f,
    
    nta_surface_temp_difference_parks_raw =
      avg_st_difference_from_parks,
    
    nta_outdoor_heat_exposure_index =
      outdooor_heat_exposure_index,
    
    nta_outdoor_heat_exposure_class =
      outdooor_heat_exposure_class
  )

# Review environmental indicator dataset

dim(nta_environmental_indicators)

glimpse(nta_environmental_indicators)

# Review environmental indicator distributions

nta_environmental_indicators %>%
  select(where(is.numeric)) %>%
  summary()

# Review missing environmental indicators

nta_environmental_indicators %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  print(n = Inf, width = Inf)

# Review historical observation completeness

nta_environmental_indicators %>%
  count(surface_observations, sort = TRUE)

nta_environmental_indicators %>%
  count(air_observations, sort = TRUE)

nta_environmental_indicators %>%
  count(air_heat_index_observations, sort = TRUE)

# Summarize observation completeness

environmental_observation_summary <- tibble(
  indicator = c(
    "Surface temperature",
    "Air temperature",
    "Air Heat Index"
  ),
  
  possible_observations =
    nrow(nta_environmental_indicators) * 23,
  
  valid_observations = c(
    sum(
      nta_environmental_indicators$
        surface_observations
    ),
    
    sum(
      nta_environmental_indicators$
        air_observations
    ),
    
    sum(
      nta_environmental_indicators$
        air_heat_index_observations
    )
  )
) %>%
  mutate(
    missing_observations =
      possible_observations - valid_observations,
    
    completeness_pct =
      valid_observations /
      possible_observations * 100
  )

environmental_observation_summary %>%
  print(width = Inf)

# Review historical maximum dates

nta_environmental_indicators %>%
  count(
    historical_max_surface_date,
    sort = TRUE
  )

nta_environmental_indicators %>%
  count(
    historical_max_air_date,
    sort = TRUE
  )

nta_environmental_indicators %>%
  count(
    historical_max_air_heat_index_date,
    sort = TRUE
  )

# Review highest surface temperatures

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_surface_temp_20230902_f,
    historical_max_surface_temp_f,
    historical_max_surface_date,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(historical_max_surface_temp_f)) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Review highest estimated air temperatures

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_air_temp_20230902_f,
    historical_max_air_temp_f,
    historical_max_air_date,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(historical_max_air_temp_f)) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Review highest estimated Air Heat Index

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_air_heat_index_20230902_f,
    historical_max_air_heat_index_f,
    historical_max_air_heat_index_date,
    air_heat_index_observations
  ) %>%
  arrange(desc(historical_max_air_heat_index_f)) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Review lowest tree canopy coverage

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_tree_cover_pct,
    nta_impervious_surface_pct,
    nta_surface_temp_20230902_f
  ) %>%
  arrange(nta_tree_cover_pct) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Calculate borough environmental summaries

nta_environmental_borough_summary <-
  nta_environmental_indicators %>%
  group_by(environmental_borough) %>%
  summarise(
    neighborhoods = n(),
    
    mean_surface_temp_f = mean(
      nta_surface_temp_20230902_f,
      na.rm = TRUE
    ),
    
    mean_air_temp_f = mean(
      nta_air_temp_20230902_f,
      na.rm = TRUE
    ),
    
    mean_air_heat_index_f = mean(
      nta_air_heat_index_20230902_f,
      na.rm = TRUE
    ),
    
    mean_tree_cover_pct = mean(
      nta_tree_cover_pct,
      na.rm = TRUE
    ),
    
    mean_impervious_surface_pct = mean(
      nta_impervious_surface_pct,
      na.rm = TRUE
    ),
    
    mean_cool_roof_pct = mean(
      nta_cool_roof_pct,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

nta_environmental_borough_summary %>%
  print(n = Inf, width = Inf)

# Prepare environmental neighborhood boundaries

nta_environmental_boundaries <-
  nta_environmental_sf %>%
  select(
    environmental_nta_code = ntacode
  ) %>%
  st_transform(2263)

# Join environmental indicators to boundaries

nta_environmental_integrated_sf <-
  nta_environmental_boundaries %>%
  left_join(
    nta_environmental_indicators,
    by = "environmental_nta_code"
  )

# Review integrated environmental boundaries

nta_environmental_integrated_sf

st_crs(nta_environmental_integrated_sf)$epsg

# Identify unmatched neighborhood boundaries

nta_environmental_integrated_sf %>%
  st_drop_geometry() %>%
  filter(is.na(environmental_nta_name)) %>%
  select(environmental_nta_code)

# Validate environmental indicators

environmental_indicator_validation <- tibble(
  indicator_records =
    nrow(nta_environmental_indicators),
  
  unique_nta_codes =
    n_distinct(
      nta_environmental_indicators$
        environmental_nta_code
    ),
  
  boundary_records =
    nrow(nta_environmental_integrated_sf),
  
  matched_boundaries = sum(
    !is.na(
      nta_environmental_integrated_sf$
        environmental_nta_name
    )
  ),
  
  unmatched_boundaries = sum(
    is.na(
      nta_environmental_integrated_sf$
        environmental_nta_name
    )
  ),
  
  invalid_source_values =
    nrow(environmental_invalid_values),
  
  affected_neighborhoods =
    n_distinct(
      environmental_invalid_values$ntacode
    ),
  
  additional_missing_values = sum(
    environmental_conversion_summary$
      additional_missing
  ),
  
  remaining_infinite_values = sum(
    map_int(
      nta_environmental_indicators %>%
        select(where(is.numeric)),
      ~ sum(is.infinite(.x))
    )
  ),
  
  valid_geometries = sum(
    st_is_valid(nta_environmental_integrated_sf)
  ),
  
  empty_geometries = sum(
    st_is_empty(nta_environmental_integrated_sf)
  ),
  
  epsg = st_crs(
    nta_environmental_integrated_sf
  )$epsg
)

environmental_indicator_validation %>%
  print(width = Inf)

# Validate percentage indicators

environmental_percentage_columns <- c(
  "nta_tree_cover_pct",
  "nta_impervious_surface_pct",
  "nta_permeable_surface_pct",
  "nta_cool_roof_pct"
)

environmental_percentage_validation <-
  nta_environmental_indicators %>%
  summarise(
    across(
      all_of(environmental_percentage_columns),
      ~ all(.x >= 0 & .x <= 100, na.rm = TRUE)
    )
  )

environmental_percentage_validation %>%
  print(width = Inf)

# Validate selected observation date

selected_temperature_columns <- c(
  "nta_surface_temp_20230902_f",
  "nta_air_temp_20230902_f",
  "nta_air_heat_index_20230902_f"
)

stopifnot(
  all(
    map_lgl(
      nta_environmental_indicators[
        selected_temperature_columns
      ],
      ~ all(is.finite(.x))
    )
  )
)

# Confirm historical maximum consistency

stopifnot(
  all(
    is.finite(
      nta_environmental_indicators$
        historical_max_surface_temp_f
    )
  ),
  
  all(
    is.finite(
      nta_environmental_indicators$
        historical_max_air_temp_f
    )
  ),
  
  all(
    is.finite(
      nta_environmental_indicators$
        historical_max_air_heat_index_f
    )
  ),
  
  all(
    nta_environmental_indicators$
      historical_max_surface_temp_f >=
      nta_environmental_indicators$
      nta_surface_temp_20230902_f
  ),
  
  all(
    nta_environmental_indicators$
      historical_max_air_temp_f >=
      nta_environmental_indicators$
      nta_air_temp_20230902_f
  ),
  
  all(
    nta_environmental_indicators$
      historical_max_air_heat_index_f >=
      nta_environmental_indicators$
      nta_air_heat_index_20230902_f
  )
)

# Confirm environmental indicator cleaning

stopifnot(
  nrow(nta_environmental_indicators) == 194,
  
  ncol(nta_environmental_indicators) == 24,
  
  !anyNA(
    nta_environmental_indicators$
      environmental_nta_code
  ),
  
  !anyDuplicated(
    nta_environmental_indicators$
      environmental_nta_code
  ),
  
  nrow(nta_environmental_integrated_sf) == 195,
  
  environmental_indicator_validation$
    matched_boundaries == 194,
  
  environmental_indicator_validation$
    unmatched_boundaries == 1,
  
  environmental_indicator_validation$
    additional_missing_values == 29,
  
  environmental_indicator_validation$
    remaining_infinite_values == 0,
  
  all(
    st_is_valid(nta_environmental_integrated_sf)
  ),
  
  !any(
    st_is_empty(nta_environmental_integrated_sf)
  ),
  
  all(
    unlist(environmental_percentage_validation)
  ),
  
  st_crs(
    nta_environmental_integrated_sf
  )$epsg == 2263
)

# Export environmental cleaning documentation

write_csv(
  environmental_invalid_values %>%
    select(-numeric_value),
  "documentation/environmental_invalid_observations.csv"
)

write_csv(
  environmental_conversion_summary,
  "documentation/environmental_conversion_summary.csv"
)

write_csv(
  environmental_observation_summary,
  "documentation/environmental_observation_summary.csv"
)

write_csv(
  environmental_indicator_validation,
  "documentation/environmental_indicator_validation.csv"
)

message("NTA environmental indicator cleaning completed.")

# Identify physically implausible temperature observations

environmental_temperature_outliers <-
  nta_environmental_clean %>%
  select(
    ntacode,
    ntaname,
    boroname,
    all_of(surface_temp_columns),
    all_of(air_temp_columns),
    all_of(air_heat_index_columns)
  ) %>%
  pivot_longer(
    cols = -c(ntacode, ntaname, boroname),
    names_to = "variable",
    values_to = "temperature_f"
  ) %>%
  mutate(
    temperature_type = case_when(
      str_starts(variable, "st_") ~
        "Surface temperature",
      str_starts(variable, "at_") ~
        "Air temperature",
      str_starts(variable, "ahi_") ~
        "Air Heat Index"
    ),
    
    observation_date = as.Date(
      str_remove(variable, "^(st_|at_|ahi_)"),
      format = "%Y%m%d"
    )
  ) %>%
  filter(
    !is.na(temperature_f),
    temperature_f < -50 |
      temperature_f > 200
  ) %>%
  arrange(desc(temperature_f))

# Review implausible observations

environmental_temperature_outliers %>%
  print(n = Inf, width = Inf)

# Summarize affected indicators

environmental_temperature_outliers %>%
  count(
    temperature_type,
    variable,
    sort = TRUE
  )

# Count affected neighborhoods

environmental_temperature_outliers %>%
  summarise(
    invalid_observations = n(),
    affected_neighborhoods = n_distinct(ntacode)
  )

# Review temperature ranges by indicator

nta_environmental_clean %>%
  select(
    all_of(surface_temp_columns),
    all_of(air_temp_columns),
    all_of(air_heat_index_columns)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "temperature_f"
  ) %>%
  mutate(
    temperature_type = case_when(
      str_starts(variable, "st_") ~
        "Surface temperature",
      str_starts(variable, "at_") ~
        "Air temperature",
      str_starts(variable, "ahi_") ~
        "Air Heat Index"
    )
  ) %>%
  group_by(temperature_type) %>%
  summarise(
    minimum = min(temperature_f, na.rm = TRUE),
    median = median(temperature_f, na.rm = TRUE),
    maximum = max(temperature_f, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# 8. NTA environmental indicator cleaning ------------------

# Import environmental indicators

nta_environmental_raw <- read_csv(
  "data_raw/nyc_nta_environmental_indicators.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

# Import environmental boundaries

nta_environmental_sf <- st_read(
  "data_raw/nyc_nta_environmental.gpkg",
  quiet = TRUE
) %>%
  clean_names()

# Import environmental data dictionary

environmental_dictionary <- read_excel(
  "references/nyc_urban_heat_data_dictionary.xlsx",
  sheet = "Sheet1"
) %>%
  clean_names()

# Identify temperature observation columns

surface_temp_columns <- names(
  nta_environmental_raw
) %>%
  str_subset("^st_[0-9]{8}$") %>%
  sort()

air_temp_columns <- names(
  nta_environmental_raw
) %>%
  str_subset("^at_[0-9]{8}$") %>%
  sort()

air_heat_index_columns <- names(
  nta_environmental_raw
) %>%
  str_subset("^ahi_[0-9]{8}$") %>%
  sort()

temperature_columns <- c(
  surface_temp_columns,
  air_temp_columns,
  air_heat_index_columns
)

# Review available observation dates

environmental_observation_dates <- tibble(
  observation_date = as.Date(
    str_remove(surface_temp_columns, "^st_"),
    format = "%Y%m%d"
  )
)

environmental_observation_dates %>%
  print(n = Inf)

# Confirm matching observation dates

stopifnot(
  length(surface_temp_columns) == 23,
  length(air_temp_columns) == 23,
  length(air_heat_index_columns) == 23,
  
  setequal(
    str_remove(surface_temp_columns, "^st_"),
    str_remove(air_temp_columns, "^at_")
  ),
  
  setequal(
    str_remove(surface_temp_columns, "^st_"),
    str_remove(air_heat_index_columns, "^ahi_")
  )
)

# Define numeric environmental variables

environmental_numeric_columns <- c(
  temperature_columns,
  "percent_cool_roof_area",
  "nyc_heat_vulnerability",
  "percent_impervious_surface",
  "percent_permeable_surface",
  "percent_tree_cover",
  "mrt_2pm",
  "percent_mrt_less_than_110f",
  "avg_st_difference_from_parks",
  "outdooor_heat_exposure_index"
)

# Define temperature plausibility bounds

temperature_min_f <- -50
temperature_max_f <- 200

# Identify invalid environmental observations

environmental_invalid_values <-
  nta_environmental_raw %>%
  select(
    ntacode,
    ntaname,
    boroname,
    all_of(environmental_numeric_columns)
  ) %>%
  pivot_longer(
    cols = all_of(environmental_numeric_columns),
    names_to = "variable",
    values_to = "raw_value"
  ) %>%
  mutate(
    numeric_value = suppressWarnings(
      as.numeric(raw_value)
    ),
    
    issue = case_when(
      is.na(raw_value) ~ NA_character_,
      
      is.na(numeric_value) ~
        "Non-numeric value",
      
      is.infinite(numeric_value) ~
        "Infinite value",
      
      variable %in% temperature_columns &
        (
          numeric_value < temperature_min_f |
            numeric_value > temperature_max_f
        ) ~
        "Physically implausible temperature",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(issue))

# Review invalid observations

environmental_invalid_values %>%
  count(issue, sort = TRUE)

environmental_invalid_values %>%
  count(
    variable,
    raw_value,
    issue,
    sort = TRUE
  ) %>%
  print(n = Inf, width = Inf)

# Review affected neighborhoods

environmental_invalid_values %>%
  distinct(ntacode, ntaname, boroname) %>%
  print(n = Inf, width = Inf)

# Define numeric cleaning function

clean_environmental_numeric <- function(x) {
  
  values <- suppressWarnings(
    as.numeric(x)
  )
  
  values[!is.finite(values)] <- NA_real_
  
  values
}

# Define temperature cleaning function

clean_environmental_temperature <- function(x) {
  
  values <- clean_environmental_numeric(x)
  
  values[
    !is.na(values) &
      (
        values < temperature_min_f |
          values > temperature_max_f
      )
  ] <- NA_real_
  
  values
}

# Clean environmental indicators

nta_environmental_clean <-
  nta_environmental_raw %>%
  mutate(
    ntacode = str_trim(ntacode),
    ntaname = str_squish(ntaname),
    boroname = str_squish(boroname),
    
    across(
      all_of(environmental_numeric_columns),
      clean_environmental_numeric
    ),
    
    across(
      all_of(temperature_columns),
      clean_environmental_temperature
    )
  )

# Review cleaned indicators

dim(nta_environmental_clean)

glimpse(nta_environmental_clean)

# Review numeric conversion

environmental_conversion_summary <- tibble(
  variable = environmental_numeric_columns,
  
  original_missing = map_int(
    environmental_numeric_columns,
    ~ sum(is.na(nta_environmental_raw[[.x]]))
  ),
  
  cleaned_missing = map_int(
    environmental_numeric_columns,
    ~ sum(is.na(nta_environmental_clean[[.x]]))
  )
) %>%
  mutate(
    additional_missing =
      cleaned_missing - original_missing
  )

environmental_conversion_summary %>%
  filter(
    original_missing > 0 |
      additional_missing > 0
  ) %>%
  print(n = Inf, width = Inf)

# Confirm invalid values were removed

stopifnot(
  nrow(environmental_invalid_values) == 34,
  
  sum(
    environmental_invalid_values$issue ==
      "Non-numeric value"
  ) == 16,
  
  sum(
    environmental_invalid_values$issue ==
      "Infinite value"
  ) == 13,
  
  sum(
    environmental_invalid_values$issue ==
      "Physically implausible temperature"
  ) == 5,
  
  sum(
    environmental_conversion_summary$
      additional_missing
  ) == nrow(environmental_invalid_values),
  
  all(
    map_lgl(
      nta_environmental_clean[
        environmental_numeric_columns
      ],
      ~ all(is.na(.x) | is.finite(.x))
    )
  ),
  
  all(
    map_lgl(
      nta_environmental_clean[
        temperature_columns
      ],
      ~ all(
        is.na(.x) |
          (
            .x >= temperature_min_f &
              .x <= temperature_max_f
          )
      )
    )
  )
)

# Review cleaned temperature ranges

environmental_temperature_range_summary <-
  nta_environmental_clean %>%
  select(all_of(temperature_columns)) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "temperature_f"
  ) %>%
  mutate(
    temperature_type = case_when(
      str_starts(variable, "st_") ~
        "Surface temperature",
      
      str_starts(variable, "at_") ~
        "Air temperature",
      
      str_starts(variable, "ahi_") ~
        "Air Heat Index"
    )
  ) %>%
  group_by(temperature_type) %>%
  summarise(
    minimum = min(temperature_f, na.rm = TRUE),
    median = median(temperature_f, na.rm = TRUE),
    mean = mean(temperature_f, na.rm = TRUE),
    maximum = max(temperature_f, na.rm = TRUE),
    valid_observations = sum(!is.na(temperature_f)),
    missing_observations = sum(is.na(temperature_f)),
    .groups = "drop"
  )

environmental_temperature_range_summary %>%
  print(width = Inf)

# Define historical maximum function

environmental_maximum <- function(x) {
  
  valid_values <- x[is.finite(x)]
  
  if (length(valid_values) == 0) {
    return(NA_real_)
  }
  
  max(valid_values)
}

# Define maximum observation date function

environmental_maximum_date <- function(x, columns) {
  
  if (!any(is.finite(x))) {
    return(NA_character_)
  }
  
  x[!is.finite(x)] <- NA_real_
  
  str_remove(
    columns[which.max(x)],
    "^(st_|at_|ahi_)"
  )
}

# Calculate historical temperature summaries

nta_environmental_clean <-
  nta_environmental_clean %>%
  rowwise() %>%
  mutate(
    surface_observations = sum(
      is.finite(
        c_across(all_of(surface_temp_columns))
      )
    ),
    
    air_observations = sum(
      is.finite(
        c_across(all_of(air_temp_columns))
      )
    ),
    
    air_heat_index_observations = sum(
      is.finite(
        c_across(all_of(air_heat_index_columns))
      )
    ),
    
    historical_max_surface_temp_f =
      environmental_maximum(
        c_across(all_of(surface_temp_columns))
      ),
    
    historical_max_air_temp_f =
      environmental_maximum(
        c_across(all_of(air_temp_columns))
      ),
    
    historical_max_air_heat_index_f =
      environmental_maximum(
        c_across(all_of(air_heat_index_columns))
      ),
    
    historical_max_surface_date =
      environmental_maximum_date(
        c_across(all_of(surface_temp_columns)),
        surface_temp_columns
      ),
    
    historical_max_air_date =
      environmental_maximum_date(
        c_across(all_of(air_temp_columns)),
        air_temp_columns
      ),
    
    historical_max_air_heat_index_date =
      environmental_maximum_date(
        c_across(all_of(air_heat_index_columns)),
        air_heat_index_columns
      )
  ) %>%
  ungroup() %>%
  mutate(
    across(
      c(
        historical_max_surface_date,
        historical_max_air_date,
        historical_max_air_heat_index_date
      ),
      ~ as.Date(.x, format = "%Y%m%d")
    )
  )

# Prepare supplementary environmental indicators

nta_environmental_indicators <-
  nta_environmental_clean %>%
  transmute(
    environmental_nta_code = ntacode,
    environmental_nta_name = ntaname,
    environmental_borough = boroname,
    
    nta_surface_temp_20230902_f =
      st_20230902,
    
    nta_air_temp_20230902_f =
      at_20230902,
    
    nta_air_heat_index_20230902_f =
      ahi_20230902,
    
    historical_max_surface_temp_f,
    historical_max_surface_date,
    
    historical_max_air_temp_f,
    historical_max_air_date,
    
    historical_max_air_heat_index_f,
    historical_max_air_heat_index_date,
    
    surface_observations,
    air_observations,
    air_heat_index_observations,
    
    nta_tree_cover_pct =
      percent_tree_cover,
    
    nta_impervious_surface_pct =
      percent_impervious_surface,
    
    nta_permeable_surface_pct =
      percent_permeable_surface,
    
    nta_cool_roof_pct =
      percent_cool_roof_area,
    
    nta_mean_radiant_temp_f =
      mrt_2pm,
    
    nta_mrt_below_110_raw =
      percent_mrt_less_than_110f,
    
    nta_surface_temp_difference_parks_raw =
      avg_st_difference_from_parks,
    
    nta_outdoor_heat_exposure_index =
      outdooor_heat_exposure_index,
    
    nta_outdoor_heat_exposure_class =
      outdooor_heat_exposure_class
  )

# Review environmental indicator dataset

dim(nta_environmental_indicators)

glimpse(nta_environmental_indicators)

# Review environmental indicator distributions

nta_environmental_indicators %>%
  select(where(is.numeric)) %>%
  summary()

# Review missing environmental indicators

nta_environmental_indicators %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  print(n = Inf, width = Inf)

# Review historical observation completeness

nta_environmental_indicators %>%
  count(surface_observations, sort = TRUE)

nta_environmental_indicators %>%
  count(air_observations, sort = TRUE)

nta_environmental_indicators %>%
  count(air_heat_index_observations, sort = TRUE)

# Summarize observation completeness

environmental_observation_summary <- tibble(
  indicator = c(
    "Surface temperature",
    "Air temperature",
    "Air Heat Index"
  ),
  
  possible_observations =
    nrow(nta_environmental_indicators) * 23,
  
  valid_observations = c(
    sum(
      nta_environmental_indicators$
        surface_observations
    ),
    
    sum(
      nta_environmental_indicators$
        air_observations
    ),
    
    sum(
      nta_environmental_indicators$
        air_heat_index_observations
    )
  )
) %>%
  mutate(
    missing_observations =
      possible_observations - valid_observations,
    
    completeness_pct =
      valid_observations /
      possible_observations * 100
  )

environmental_observation_summary %>%
  print(width = Inf)

# Review historical maximum dates

nta_environmental_indicators %>%
  count(
    historical_max_surface_date,
    sort = TRUE
  )

nta_environmental_indicators %>%
  count(
    historical_max_air_date,
    sort = TRUE
  )

nta_environmental_indicators %>%
  count(
    historical_max_air_heat_index_date,
    sort = TRUE
  )

# Review highest surface temperatures

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_surface_temp_20230902_f,
    historical_max_surface_temp_f,
    historical_max_surface_date,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(historical_max_surface_temp_f)) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Review highest estimated air temperatures

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_air_temp_20230902_f,
    historical_max_air_temp_f,
    historical_max_air_date,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(historical_max_air_temp_f)) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Review highest estimated Air Heat Index

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_air_heat_index_20230902_f,
    historical_max_air_heat_index_f,
    historical_max_air_heat_index_date,
    air_heat_index_observations
  ) %>%
  arrange(desc(historical_max_air_heat_index_f)) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Review lowest tree canopy coverage

nta_environmental_indicators %>%
  select(
    environmental_nta_name,
    environmental_borough,
    nta_tree_cover_pct,
    nta_impervious_surface_pct,
    nta_surface_temp_20230902_f
  ) %>%
  arrange(nta_tree_cover_pct) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Calculate borough environmental summaries

nta_environmental_borough_summary <-
  nta_environmental_indicators %>%
  group_by(environmental_borough) %>%
  summarise(
    neighborhoods = n(),
    
    mean_surface_temp_f = mean(
      nta_surface_temp_20230902_f,
      na.rm = TRUE
    ),
    
    mean_air_temp_f = mean(
      nta_air_temp_20230902_f,
      na.rm = TRUE
    ),
    
    mean_air_heat_index_f = mean(
      nta_air_heat_index_20230902_f,
      na.rm = TRUE
    ),
    
    mean_tree_cover_pct = mean(
      nta_tree_cover_pct,
      na.rm = TRUE
    ),
    
    mean_impervious_surface_pct = mean(
      nta_impervious_surface_pct,
      na.rm = TRUE
    ),
    
    mean_cool_roof_pct = mean(
      nta_cool_roof_pct,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

nta_environmental_borough_summary %>%
  print(n = Inf, width = Inf)

# Prepare environmental neighborhood boundaries

nta_environmental_boundaries <-
  nta_environmental_sf %>%
  select(
    environmental_nta_code = ntacode
  ) %>%
  mutate(
    environmental_nta_code =
      str_trim(environmental_nta_code)
  ) %>%
  st_transform(2263)

# Join environmental indicators to boundaries

nta_environmental_integrated_sf <-
  nta_environmental_boundaries %>%
  left_join(
    nta_environmental_indicators,
    by = "environmental_nta_code"
  )

nta_environmental_integrated_sf

st_crs(nta_environmental_integrated_sf)$epsg

# Identify unmatched neighborhood boundaries

nta_environmental_integrated_sf %>%
  st_drop_geometry() %>%
  filter(is.na(environmental_nta_name)) %>%
  select(environmental_nta_code)

# Validate environmental indicators

environmental_indicator_validation <- tibble(
  indicator_records =
    nrow(nta_environmental_indicators),
  
  unique_nta_codes =
    n_distinct(
      nta_environmental_indicators$
        environmental_nta_code
    ),
  
  boundary_records =
    nrow(nta_environmental_integrated_sf),
  
  matched_boundaries = sum(
    !is.na(
      nta_environmental_integrated_sf$
        environmental_nta_name
    )
  ),
  
  unmatched_boundaries = sum(
    is.na(
      nta_environmental_integrated_sf$
        environmental_nta_name
    )
  ),
  
  invalid_source_values =
    nrow(environmental_invalid_values),
  
  affected_neighborhoods =
    n_distinct(
      environmental_invalid_values$ntacode
    ),
  
  additional_missing_values = sum(
    environmental_conversion_summary$
      additional_missing
  ),
  
  remaining_infinite_values = sum(
    map_int(
      nta_environmental_clean %>%
        select(all_of(environmental_numeric_columns)),
      ~ sum(is.infinite(.x))
    )
  ),
  
  remaining_implausible_temperatures = sum(
    map_int(
      nta_environmental_clean %>%
        select(all_of(temperature_columns)),
      ~ sum(
        .x < temperature_min_f |
          .x > temperature_max_f,
        na.rm = TRUE
      )
    )
  ),
  
  valid_geometries = sum(
    st_is_valid(nta_environmental_integrated_sf)
  ),
  
  empty_geometries = sum(
    st_is_empty(nta_environmental_integrated_sf)
  ),
  
  epsg = st_crs(
    nta_environmental_integrated_sf
  )$epsg
)

environmental_indicator_validation %>%
  print(width = Inf)

# Validate percentage indicators

environmental_percentage_columns <- c(
  "nta_tree_cover_pct",
  "nta_impervious_surface_pct",
  "nta_permeable_surface_pct",
  "nta_cool_roof_pct"
)

environmental_percentage_validation <-
  nta_environmental_indicators %>%
  summarise(
    across(
      all_of(environmental_percentage_columns),
      ~ all(.x >= 0 & .x <= 100, na.rm = TRUE)
    )
  )

environmental_percentage_validation %>%
  print(width = Inf)

# Validate selected observation date

selected_temperature_columns <- c(
  "nta_surface_temp_20230902_f",
  "nta_air_temp_20230902_f",
  "nta_air_heat_index_20230902_f"
)

stopifnot(
  all(
    map_lgl(
      nta_environmental_indicators[
        selected_temperature_columns
      ],
      ~ all(is.finite(.x))
    )
  )
)

# Confirm historical maximum consistency

stopifnot(
  all(
    is.finite(
      nta_environmental_indicators$
        historical_max_surface_temp_f
    )
  ),
  
  all(
    is.finite(
      nta_environmental_indicators$
        historical_max_air_temp_f
    )
  ),
  
  all(
    is.finite(
      nta_environmental_indicators$
        historical_max_air_heat_index_f
    )
  ),
  
  all(
    nta_environmental_indicators$
      historical_max_surface_temp_f >=
      nta_environmental_indicators$
      nta_surface_temp_20230902_f
  ),
  
  all(
    nta_environmental_indicators$
      historical_max_air_temp_f >=
      nta_environmental_indicators$
      nta_air_temp_20230902_f
  ),
  
  all(
    nta_environmental_indicators$
      historical_max_air_heat_index_f >=
      nta_environmental_indicators$
      nta_air_heat_index_20230902_f
  )
)

# Confirm observation completeness

stopifnot(
  all(
    environmental_observation_summary$
      valid_observations ==
      c(4425, 4443, 4447)
  ),
  
  all(
    environmental_observation_summary$
      missing_observations ==
      c(37, 19, 15)
  )
)

# Confirm environmental indicator cleaning

stopifnot(
  nrow(nta_environmental_indicators) == 194,
  
  ncol(nta_environmental_indicators) == 24,
  
  !anyNA(
    nta_environmental_indicators$
      environmental_nta_code
  ),
  
  !anyDuplicated(
    nta_environmental_indicators$
      environmental_nta_code
  ),
  
  !anyDuplicated(
    nta_environmental_boundaries$
      environmental_nta_code
  ),
  
  nrow(nta_environmental_integrated_sf) == 195,
  
  environmental_indicator_validation$
    matched_boundaries == 194,
  
  environmental_indicator_validation$
    unmatched_boundaries == 1,
  
  environmental_indicator_validation$
    additional_missing_values == 34,
  
  environmental_indicator_validation$
    remaining_infinite_values == 0,
  
  environmental_indicator_validation$
    remaining_implausible_temperatures == 0,
  
  all(
    st_is_valid(nta_environmental_integrated_sf)
  ),
  
  !any(
    st_is_empty(nta_environmental_integrated_sf)
  ),
  
  all(
    unlist(environmental_percentage_validation)
  ),
  
  st_crs(
    nta_environmental_integrated_sf
  )$epsg == 2263
)

# Document temperature cleaning methodology

environmental_cleaning_parameters <- tibble(
  parameter = c(
    "Minimum plausible temperature",
    "Maximum plausible temperature",
    "Invalid observation treatment",
    "Historical maximum definition",
    "Maximum date tie treatment",
    "Selected observation date",
    "Screening threshold source"
  ),
  
  value = c(
    as.character(temperature_min_f),
    as.character(temperature_max_f),
    "Convert invalid observations to NA",
    "Highest valid NTA-average value across 23 available dates",
    "Earliest available date when maximum values are tied",
    "2023-09-02",
    "Analyst-defined preliminary plausibility bounds"
  )
)

# Export environmental cleaning documentation

write_csv(
  environmental_invalid_values,
  "documentation/environmental_invalid_observations.csv"
)

write_csv(
  environmental_conversion_summary,
  "documentation/environmental_conversion_summary.csv"
)

write_csv(
  environmental_observation_summary,
  "documentation/environmental_observation_summary.csv"
)

write_csv(
  environmental_indicator_validation,
  "documentation/environmental_indicator_validation.csv"
)

write_csv(
  environmental_temperature_range_summary,
  "documentation/environmental_temperature_range_summary.csv"
)

write_csv(
  environmental_cleaning_parameters,
  "documentation/environmental_cleaning_parameters.csv"
)

message("NTA environmental indicator cleaning completed.")

# 9. NTA-to-census-tract spatial matching -------------------

# Prepare census tract boundaries

tract_environmental_boundaries <-
  tracts_final_sf %>%
  select(geoid)

tract_environmental_boundaries <-
  tract_environmental_boundaries %>%
  mutate(
    tract_area_m2 = as.numeric(
      units::set_units(
        st_area(st_geometry(tract_environmental_boundaries)),
        m^2
      )
    )
  )

# Prepare environmental NTA boundaries

environmental_matching_boundaries <-
  nta_environmental_integrated_sf %>%
  select(environmental_nta_code)

# Confirm coordinate systems

stopifnot(
  st_crs(tract_environmental_boundaries)$epsg == 2263,
  st_crs(environmental_matching_boundaries)$epsg == 2263,
  all(tract_environmental_boundaries$tract_area_m2 > 0)
)

# Calculate geographic intersections

tract_nta_intersections <- st_intersection(
  tract_environmental_boundaries,
  environmental_matching_boundaries
)

# Calculate overlapping areas

tract_nta_overlap <- tract_nta_intersections %>%
  mutate(
    overlap_area_m2 = as.numeric(
      units::set_units(
        st_area(st_geometry(tract_nta_intersections)),
        m^2
      )
    ),
    
    environmental_nta_overlap_pct =
      overlap_area_m2 / tract_area_m2 * 100
  ) %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  filter(overlap_area_m2 > 0)

# Review geographic intersections

dim(tract_nta_overlap)

glimpse(tract_nta_overlap)

summary(
  tract_nta_overlap$environmental_nta_overlap_pct
)

# Review number of intersecting NTAs per tract

tract_nta_overlap %>%
  count(geoid, name = "intersecting_ntas") %>%
  count(intersecting_ntas, name = "tracts")

# Select largest overlapping NTA

tract_nta_assignment <- tract_nta_overlap %>%
  group_by(geoid) %>%
  arrange(
    desc(overlap_area_m2),
    environmental_nta_code,
    .by_group = TRUE
  ) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  select(
    geoid,
    environmental_nta_code,
    environmental_nta_overlap_pct
  )

# Review largest overlap assignments

dim(tract_nta_assignment)

summary(
  tract_nta_assignment$environmental_nta_overlap_pct
)

# Define reliable assignment threshold

environmental_overlap_threshold <- 50

# Join environmental indicators to census tracts

tract_environmental_indicators <-
  tracts_final_raw %>%
  select(geoid) %>%
  left_join(
    tract_nta_assignment,
    by = "geoid"
  ) %>%
  left_join(
    nta_environmental_indicators,
    by = "environmental_nta_code"
  ) %>%
  mutate(
    environmental_nta_assignment_reliable =
      !is.na(environmental_nta_overlap_pct) &
      environmental_nta_overlap_pct >=
      environmental_overlap_threshold,
    
    environmental_nta_data_available =
      !is.na(environmental_nta_name),
    
    environmental_nta_usable =
      environmental_nta_assignment_reliable &
      environmental_nta_data_available,
    
    environmental_nta_assignment_status = case_when(
      is.na(environmental_nta_code) ~
        "No geographic overlap",
      
      !environmental_nta_assignment_reliable ~
        "Insufficient geographic overlap",
      
      !environmental_nta_data_available ~
        "Environmental data unavailable",
      
      TRUE ~
        "Reliable assignment"
    )
  )

# Identify environmental measurement columns

nta_measurement_columns <- setdiff(
  names(nta_environmental_indicators),
  c(
    "environmental_nta_code",
    "environmental_nta_name",
    "environmental_borough"
  )
)

# Restrict indicators to reliable assignments

tract_environmental_indicators <-
  tract_environmental_indicators %>%
  mutate(
    across(
      all_of(nta_measurement_columns),
      ~ replace(
        .x,
        !environmental_nta_usable,
        NA
      )
    )
  )

# Review tract environmental indicators

dim(tract_environmental_indicators)

glimpse(tract_environmental_indicators)

# Summarize assignment outcomes

environmental_nta_matching_summary <-
  tract_environmental_indicators %>%
  count(
    environmental_nta_assignment_status,
    name = "tracts"
  ) %>%
  mutate(
    pct_tracts = tracts / sum(tracts) * 100
  )

environmental_nta_matching_summary %>%
  print(n = Inf, width = Inf)

# Review geographic overlap distribution

tract_environmental_indicators %>%
  summarise(
    minimum_overlap = min(
      environmental_nta_overlap_pct,
      na.rm = TRUE
    ),
    
    median_overlap = median(
      environmental_nta_overlap_pct,
      na.rm = TRUE
    ),
    
    mean_overlap = mean(
      environmental_nta_overlap_pct,
      na.rm = TRUE
    ),
    
    maximum_overlap = max(
      environmental_nta_overlap_pct,
      na.rm = TRUE
    ),
    
    missing_overlap = sum(
      is.na(environmental_nta_overlap_pct)
    )
  ) %>%
  print(width = Inf)

# Prepare matching review dataset

tract_environmental_review <-
  tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    census_tract = ctlabel,
    neighborhood = ntaname,
    population
  ) %>%
  left_join(
    tract_environmental_indicators,
    by = "geoid"
  )

# Review unreliable assignments

tract_environmental_review %>%
  filter(!environmental_nta_usable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    environmental_nta_code,
    environmental_nta_name,
    environmental_nta_overlap_pct,
    environmental_nta_assignment_status,
    population
  ) %>%
  arrange(environmental_nta_overlap_pct) %>%
  print(n = Inf, width = Inf)

# Summarize environmental coverage by borough

environmental_nta_borough_summary <-
  tract_environmental_review %>%
  group_by(borough) %>%
  summarise(
    total_tracts = n(),
    
    assigned_tracts = sum(
      !is.na(environmental_nta_code)
    ),
    
    reliable_assignments = sum(
      environmental_nta_assignment_reliable
    ),
    
    usable_assignments = sum(
      environmental_nta_usable
    ),
    
    unavailable_assignments = sum(
      !environmental_nta_usable
    ),
    
    usable_pct =
      usable_assignments / total_tracts * 100,
    
    total_population = sum(
      population,
      na.rm = TRUE
    ),
    
    population_in_usable_tracts = sum(
      population[environmental_nta_usable],
      na.rm = TRUE
    ),
    
    population_coverage_pct =
      population_in_usable_tracts /
      total_population * 100,
    
    .groups = "drop"
  )

environmental_nta_borough_summary %>%
  print(n = Inf, width = Inf)

# Review selected southeastern Queens census tracts

tract_environmental_review %>%
  filter(
    geoid %in% c(
      "36081029400",
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200"
    )
  ) %>%
  select(
    geoid,
    census_tract,
    neighborhood,
    environmental_nta_name,
    environmental_nta_overlap_pct,
    environmental_nta_assignment_status,
    nta_surface_temp_20230902_f,
    historical_max_surface_temp_f,
    historical_max_surface_date,
    nta_tree_cover_pct,
    nta_impervious_surface_pct,
    nta_cool_roof_pct
  ) %>%
  print(n = Inf, width = Inf)

# Review missing environmental measurements

environmental_nta_missing_summary <-
  tract_environmental_indicators %>%
  summarise(
    across(
      all_of(nta_measurement_columns),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_tracts"
  )

environmental_nta_missing_summary %>%
  print(n = Inf, width = Inf)

# Validate environmental matching

environmental_nta_matching_validation <- tibble(
  total_tracts =
    nrow(tract_environmental_indicators),
  
  unique_tracts =
    n_distinct(tract_environmental_indicators$geoid),
  
  intersecting_tracts =
    n_distinct(tract_nta_overlap$geoid),
  
  assigned_tracts = sum(
    !is.na(
      tract_environmental_indicators$
        environmental_nta_code
    )
  ),
  
  reliable_assignments = sum(
    tract_environmental_indicators$
      environmental_nta_assignment_reliable
  ),
  
  usable_assignments = sum(
    tract_environmental_indicators$
      environmental_nta_usable
  ),
  
  unavailable_assignments = sum(
    !tract_environmental_indicators$
      environmental_nta_usable
  ),
  
  missing_surface_temperature = sum(
    is.na(
      tract_environmental_indicators$
        nta_surface_temp_20230902_f
    )
  ),
  
  missing_tree_cover = sum(
    is.na(
      tract_environmental_indicators$
        nta_tree_cover_pct
    )
  ),
  
  duplicate_geoids = sum(
    duplicated(
      tract_environmental_indicators$geoid
    )
  )
)

environmental_nta_matching_validation %>%
  print(width = Inf)

# Confirm environmental matching

stopifnot(
  nrow(tract_environmental_indicators) == 2325,
  
  !anyNA(tract_environmental_indicators$geoid),
  
  !anyDuplicated(
    tract_environmental_indicators$geoid
  ),
  
  setequal(
    tract_environmental_indicators$geoid,
    tracts_final_raw$geoid
  ),
  
  all(
    tract_nta_assignment$
      environmental_nta_overlap_pct > 0
  ),
  
  all(
    tract_nta_assignment$
      environmental_nta_overlap_pct <= 100.0001
  ),
  
  sum(environmental_nta_matching_summary$tracts) ==
    2325,
  
  all(
    environmental_nta_missing_summary$
      missing_tracts ==
      environmental_nta_matching_validation$
      unavailable_assignments
  ),
  
  sum(
    environmental_nta_borough_summary$
      total_population
  ) == sum(
    tracts_final_raw$population,
    na.rm = TRUE
  )
)

# Document spatial matching methodology

environmental_nta_matching_parameters <- tibble(
  parameter = c(
    "Spatial matching method",
    "Overlap denominator",
    "Reliable overlap threshold",
    "Equal overlap tie treatment",
    "Unmatched boundary treatment",
    "Environmental measurement geography",
    "Primary disadvantage score"
  ),
  
  value = c(
    "Largest polygon intersection area",
    "Total census tract polygon area",
    "50 percent",
    "Ascending environmental NTA code",
    "Retain boundary and preserve missing indicators",
    "Assigned environmental NTA, not individual census tract",
    "Unchanged"
  )
)

# Export spatial matching documentation

write_csv(
  environmental_nta_matching_summary,
  "documentation/environmental_nta_matching_summary.csv"
)

write_csv(
  environmental_nta_borough_summary,
  "documentation/environmental_nta_borough_summary.csv"
)

write_csv(
  environmental_nta_matching_validation,
  "documentation/environmental_nta_matching_validation.csv"
)

write_csv(
  environmental_nta_matching_parameters,
  "documentation/environmental_nta_matching_parameters.csv"
)

message("NTA-to-census-tract spatial matching completed.")

# 10. Census tract surface temperature extraction ----------

# Import surface temperature raster

surface_temp_raster <- terra::rast(
  "data_raw/nyc_surface_temperature_20230902.geotiff"
)

# Review raster properties

surface_temp_raster

terra::res(surface_temp_raster)

terra::crs(surface_temp_raster)

# Confirm raster properties

stopifnot(
  terra::nlyr(surface_temp_raster) == 1,
  all(terra::res(surface_temp_raster) == c(30, 30))
)

# Rename raster layer

names(surface_temp_raster) <- "surface_temp_f"

# Prepare census tract boundaries

surface_temp_tracts_sf <-
  tracts_final_sf %>%
  select(geoid) %>%
  st_transform(terra::crs(surface_temp_raster))

# Calculate tract polygon areas

surface_temp_tracts_sf$tract_area_m2 <-
  as.numeric(
    units::set_units(
      st_area(surface_temp_tracts_sf),
      m^2
    )
  )

# Convert boundaries to SpatVector

surface_temp_tracts_vect <- terra::vect(
  surface_temp_tracts_sf
)

# Calculate raster cell area

surface_temp_cell_area_m2 <- prod(
  terra::res(surface_temp_raster)
)

surface_temp_cell_area_m2

# Extract raster values and overlap fractions

if (!exists("surface_temp_extracted")) {
  
  surface_temp_extracted <- terra::extract(
    surface_temp_raster,
    surface_temp_tracts_vect,
    cells = TRUE,
    exact = TRUE,
    ID = TRUE
  ) %>%
    as_tibble()
  
} else {
  
  message("Reusing existing surface temperature extraction.")
  
  surface_temp_extracted <-
    surface_temp_extracted %>%
    as_tibble() %>%
    select(
      ID,
      surface_temp_f,
      cell,
      fraction
    )
}

# Review extracted raster observations

dim(surface_temp_extracted)

glimpse(surface_temp_extracted)

head(surface_temp_extracted)

# Confirm extraction columns

stopifnot(
  all(
    c(
      "ID",
      "surface_temp_f",
      "cell",
      "fraction"
    ) %in% names(surface_temp_extracted)
  )
)

# Prepare census tract lookup

surface_temp_tract_lookup <-
  surface_temp_tracts_sf %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  mutate(ID = row_number()) %>%
  select(
    ID,
    geoid,
    tract_area_m2
  )

# Define temperature plausibility bounds

surface_temp_min_f <- -50

surface_temp_max_f <- 200

# Identify valid raster observations

surface_temp_extracted <-
  surface_temp_extracted %>%
  left_join(
    surface_temp_tract_lookup,
    by = "ID"
  ) %>%
  mutate(
    overlap_area_m2 =
      fraction * surface_temp_cell_area_m2,
    
    valid_temperature =
      is.finite(surface_temp_f) &
      surface_temp_f >= surface_temp_min_f &
      surface_temp_f <= surface_temp_max_f &
      !is.na(fraction) &
      fraction > 0
  )

# Review invalid raster observations

surface_temp_extracted %>%
  summarise(
    extracted_records = n(),
    
    missing_temperature_records = sum(
      is.na(surface_temp_f)
    ),
    
    invalid_nonmissing_records = sum(
      !is.na(surface_temp_f) &
        !valid_temperature
    ),
    
    valid_temperature_records = sum(
      valid_temperature
    )
  ) %>%
  as_tibble() %>%
  print(width = Inf)

# Define weighted standard deviation function

surface_weighted_sd <- function(x, w) {
  
  weighted_average <- weighted.mean(x, w)
  
  sqrt(
    weighted.mean(
      (x - weighted_average)^2,
      w
    )
  )
}

# Calculate tract-level surface temperature indicators

surface_temp_summary <-
  surface_temp_extracted %>%
  filter(valid_temperature) %>%
  group_by(geoid) %>%
  summarise(
    surface_temp_valid_cells =
      n_distinct(cell),
    
    surface_temp_valid_area_m2 =
      sum(overlap_area_m2),
    
    tract_surface_temp_mean_f =
      weighted.mean(
        surface_temp_f,
        overlap_area_m2
      ),
    
    tract_surface_temp_min_f =
      min(surface_temp_f),
    
    tract_surface_temp_max_f =
      max(surface_temp_f),
    
    tract_surface_temp_sd_f =
      surface_weighted_sd(
        surface_temp_f,
        overlap_area_m2
      ),
    
    .groups = "drop"
  ) %>%
  as_tibble()

# Define minimum raster coverage threshold

surface_temp_coverage_threshold <- 50

# Integrate surface temperature indicators

tract_surface_temperature <-
  surface_temp_tract_lookup %>%
  select(
    geoid,
    tract_area_m2
  ) %>%
  left_join(
    surface_temp_summary,
    by = "geoid"
  ) %>%
  mutate(
    surface_temp_valid_cells =
      replace_na(
        surface_temp_valid_cells,
        0L
      ),
    
    surface_temp_valid_area_m2 =
      replace_na(
        surface_temp_valid_area_m2,
        0
      ),
    
    surface_temp_coverage_pct =
      surface_temp_valid_area_m2 /
      tract_area_m2 * 100,
    
    surface_temp_coverage_reliable =
      surface_temp_coverage_pct >=
      surface_temp_coverage_threshold,
    
    surface_temp_coverage_status = case_when(
      surface_temp_valid_cells == 0 ~
        "No valid raster measurements",
      
      !surface_temp_coverage_reliable ~
        "Insufficient raster coverage",
      
      TRUE ~
        "Reliable raster coverage"
    )
  ) %>%
  as_tibble()

# Review coverage before applying threshold

summary(
  tract_surface_temperature$
    surface_temp_coverage_pct
)

# Confirm raster coverage range

stopifnot(
  all(
    tract_surface_temperature$
      surface_temp_coverage_pct >= 0
  ),
  
  all(
    tract_surface_temperature$
      surface_temp_coverage_pct <= 100.01
  )
)

# Restrict indicators to reliable raster coverage

surface_temp_measurement_columns <- c(
  "tract_surface_temp_mean_f",
  "tract_surface_temp_min_f",
  "tract_surface_temp_max_f",
  "tract_surface_temp_sd_f"
)

tract_surface_temperature <-
  tract_surface_temperature %>%
  mutate(
    surface_temp_coverage_pct =
      pmin(surface_temp_coverage_pct, 100),
    
    across(
      all_of(surface_temp_measurement_columns),
      ~ replace(
        .x,
        !surface_temp_coverage_reliable,
        NA_real_
      )
    )
  ) %>%
  select(-tract_area_m2) %>%
  as_tibble()

# Review tract-level surface temperature dataset

dim(tract_surface_temperature)

glimpse(tract_surface_temperature)

# Review temperature distributions

tract_surface_temperature %>%
  select(
    all_of(surface_temp_measurement_columns),
    surface_temp_coverage_pct,
    surface_temp_valid_cells
  ) %>%
  summary()

# Summarize raster coverage

surface_temp_coverage_summary <-
  tract_surface_temperature %>%
  count(
    surface_temp_coverage_status,
    name = "tracts"
  ) %>%
  mutate(
    pct_tracts = tracts / sum(tracts) * 100
  ) %>%
  as_tibble()

surface_temp_coverage_summary %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Prepare surface temperature review dataset

tract_surface_temp_review <-
  tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    census_tract = ctlabel,
    neighborhood = ntaname,
    population
  ) %>%
  left_join(
    tract_surface_temperature,
    by = "geoid"
  ) %>%
  left_join(
    tract_environmental_indicators %>%
      select(
        geoid,
        environmental_nta_name,
        nta_surface_temp_20230902_f,
        nta_tree_cover_pct
      ),
    by = "geoid"
  ) %>%
  as_tibble()

# Review insufficient raster coverage

tract_surface_temp_review %>%
  filter(!surface_temp_coverage_reliable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    surface_temp_coverage_pct,
    surface_temp_coverage_status
  ) %>%
  arrange(surface_temp_coverage_pct) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review hottest census tracts

tract_surface_temp_review %>%
  filter(surface_temp_coverage_reliable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    tract_surface_temp_mean_f,
    tract_surface_temp_max_f,
    surface_temp_coverage_pct
  ) %>%
  arrange(desc(tract_surface_temp_mean_f)) %>%
  slice_head(n = 10) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review hottest populated census tracts

tract_surface_temp_review %>%
  filter(
    surface_temp_coverage_reliable,
    population > 0
  ) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    tract_surface_temp_mean_f,
    tract_surface_temp_max_f,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(tract_surface_temp_mean_f)) %>%
  slice_head(n = 10) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Summarize surface temperature by borough

surface_temp_borough_summary <-
  tract_surface_temp_review %>%
  group_by(borough) %>%
  summarise(
    total_tracts = n(),
    
    reliable_tracts = sum(
      surface_temp_coverage_reliable
    ),
    
    mean_tract_surface_temp_f = mean(
      tract_surface_temp_mean_f,
      na.rm = TRUE
    ),
    
    median_tract_surface_temp_f = median(
      tract_surface_temp_mean_f,
      na.rm = TRUE
    ),
    
    mean_raster_coverage_pct = mean(
      surface_temp_coverage_pct
    ),
    
    total_population = sum(
      population,
      na.rm = TRUE
    ),
    
    population_in_reliable_tracts = sum(
      population[surface_temp_coverage_reliable],
      na.rm = TRUE
    ),
    
    population_coverage_pct =
      population_in_reliable_tracts /
      total_population * 100,
    
    .groups = "drop"
  ) %>%
  as_tibble()

surface_temp_borough_summary %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review southeastern Queens census tracts

tract_surface_temp_review %>%
  filter(
    geoid %in% c(
      "36081029400",
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200"
    )
  ) %>%
  select(
    geoid,
    census_tract,
    neighborhood,
    environmental_nta_name,
    tract_surface_temp_mean_f,
    tract_surface_temp_min_f,
    tract_surface_temp_max_f,
    tract_surface_temp_sd_f,
    nta_surface_temp_20230902_f,
    nta_tree_cover_pct,
    surface_temp_coverage_pct
  ) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Validate surface temperature extraction

surface_temp_validation <- tibble(
  total_tracts =
    nrow(tract_surface_temperature),
  
  unique_tracts =
    n_distinct(tract_surface_temperature$geoid),
  
  reliable_tracts = sum(
    tract_surface_temperature$
      surface_temp_coverage_reliable
  ),
  
  unavailable_tracts = sum(
    !tract_surface_temperature$
      surface_temp_coverage_reliable
  ),
  
  missing_mean_temperature = sum(
    is.na(
      tract_surface_temperature$
        tract_surface_temp_mean_f
    )
  ),
  
  duplicate_geoids = sum(
    duplicated(
      tract_surface_temperature$geoid
    )
  ),
  
  minimum_coverage_pct = min(
    tract_surface_temperature$
      surface_temp_coverage_pct
  ),
  
  maximum_coverage_pct = max(
    tract_surface_temperature$
      surface_temp_coverage_pct
  )
)

surface_temp_validation %>%
  as_tibble() %>%
  print(width = Inf)

# Confirm surface temperature consistency

stopifnot(
  nrow(tract_surface_temperature) == 2325,
  
  !anyNA(tract_surface_temperature$geoid),
  
  !anyDuplicated(
    tract_surface_temperature$geoid
  ),
  
  setequal(
    tract_surface_temperature$geoid,
    tracts_final_raw$geoid
  ),
  
  all(
    tract_surface_temperature$
      tract_surface_temp_min_f <=
      tract_surface_temperature$
      tract_surface_temp_mean_f + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    tract_surface_temperature$
      tract_surface_temp_mean_f <=
      tract_surface_temperature$
      tract_surface_temp_max_f + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    tract_surface_temperature$
      tract_surface_temp_sd_f >= 0,
    na.rm = TRUE
  ),
  
  surface_temp_validation$
    missing_mean_temperature ==
    surface_temp_validation$
    unavailable_tracts,
  
  sum(surface_temp_coverage_summary$tracts) ==
    2325,
  
  sum(
    surface_temp_borough_summary$total_population
  ) == sum(
    tracts_final_raw$population,
    na.rm = TRUE
  )
)

# Document surface temperature methodology

surface_temp_parameters <- tibble(
  parameter = c(
    "Observation date",
    "Raster resolution",
    "Temperature unit",
    "Extraction method",
    "Coverage denominator",
    "Minimum valid raster coverage",
    "Temperature screening bounds",
    "Standard deviation method",
    "Missing measurement treatment",
    "Borough summary method"
  ),
  
  value = c(
    "2023-09-02",
    "30 meters",
    "Presumed Fahrenheit; pending cross-validation",
    "Exact cell overlap area-weighted extraction",
    "Total census tract polygon area",
    "50 percent",
    "-50 to 200 degrees Fahrenheit",
    "Area-weighted population standard deviation",
    "Preserve NA for unavailable indicators",
    "Unweighted average of census tract means"
  )
)

# Export surface temperature documentation

write_csv(
  surface_temp_coverage_summary,
  "documentation/surface_temp_coverage_summary.csv"
)

write_csv(
  surface_temp_borough_summary,
  "documentation/surface_temp_borough_summary.csv"
)

write_csv(
  surface_temp_validation,
  "documentation/surface_temp_validation.csv"
)

write_csv(
  surface_temp_parameters,
  "documentation/surface_temp_parameters.csv"
)

# Release extracted raster observations

rm(surface_temp_extracted)

gc()

message("Census tract surface temperature extraction completed.")

# 11. Census tract air temperature extraction --------------

# Import air temperature raster

air_temp_raster <- terra::rast(
  "data_raw/nyc_air_temperature_20230902.tif"
)

# Review raster properties

air_temp_raster

terra::res(air_temp_raster)

terra::crs(air_temp_raster)

# Confirm raster properties

stopifnot(
  terra::nlyr(air_temp_raster) == 1,
  st_crs(terra::crs(air_temp_raster))$epsg == 3857
)

# Rename raster layer

names(air_temp_raster) <- "air_temp_f"

# Prepare census tract boundaries

air_temp_tracts_sf <-
  tracts_final_sf %>%
  select(geoid) %>%
  st_transform(terra::crs(air_temp_raster))

# Calculate projected polygon areas

air_temp_tracts_sf$tract_projected_area <-
  as.numeric(
    st_area(air_temp_tracts_sf)
  )

# Convert boundaries to SpatVector

air_temp_tracts_vect <- terra::vect(
  air_temp_tracts_sf
)

# Calculate projected raster cell area

air_temp_cell_area <- prod(
  terra::res(air_temp_raster)
)

air_temp_cell_area

# Extract raster values and overlap fractions

air_temp_extracted <- terra::extract(
  air_temp_raster,
  air_temp_tracts_vect,
  cells = TRUE,
  exact = TRUE,
  ID = TRUE
) %>%
  as_tibble()

# Review extracted raster observations

dim(air_temp_extracted)

glimpse(air_temp_extracted)

head(air_temp_extracted)

# Confirm extraction columns

stopifnot(
  all(
    c(
      "ID",
      "air_temp_f",
      "cell",
      "fraction"
    ) %in% names(air_temp_extracted)
  )
)

# Prepare census tract lookup

air_temp_tract_lookup <-
  air_temp_tracts_sf %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  mutate(ID = row_number()) %>%
  select(
    ID,
    geoid,
    tract_projected_area
  )

# Define temperature plausibility bounds

air_temp_min_f <- -50

air_temp_max_f <- 200

# Identify valid raster observations

air_temp_extracted <-
  air_temp_extracted %>%
  left_join(
    air_temp_tract_lookup,
    by = "ID"
  ) %>%
  mutate(
    overlap_projected_area =
      fraction * air_temp_cell_area,
    
    valid_temperature =
      is.finite(air_temp_f) &
      air_temp_f >= air_temp_min_f &
      air_temp_f <= air_temp_max_f &
      !is.na(fraction) &
      fraction > 0
  )

# Review invalid raster observations

air_temp_extracted %>%
  summarise(
    extracted_records = n(),
    
    missing_temperature_records = sum(
      is.na(air_temp_f)
    ),
    
    invalid_nonmissing_records = sum(
      !is.na(air_temp_f) &
        !valid_temperature
    ),
    
    valid_temperature_records = sum(
      valid_temperature
    )
  ) %>%
  as_tibble() %>%
  print(width = Inf)

# Calculate tract-level air temperature indicators

air_temp_summary <-
  air_temp_extracted %>%
  filter(valid_temperature) %>%
  group_by(geoid) %>%
  summarise(
    air_temp_valid_cells =
      n_distinct(cell),
    
    air_temp_valid_projected_area =
      sum(overlap_projected_area),
    
    tract_air_temp_mean_f =
      weighted.mean(
        air_temp_f,
        overlap_projected_area
      ),
    
    tract_air_temp_min_f =
      min(air_temp_f),
    
    tract_air_temp_max_f =
      max(air_temp_f),
    
    tract_air_temp_sd_f =
      surface_weighted_sd(
        air_temp_f,
        overlap_projected_area
      ),
    
    .groups = "drop"
  ) %>%
  as_tibble()

# Define minimum raster coverage threshold

air_temp_coverage_threshold <- 50

# Integrate air temperature indicators

tract_air_temperature <-
  air_temp_tract_lookup %>%
  select(
    geoid,
    tract_projected_area
  ) %>%
  left_join(
    air_temp_summary,
    by = "geoid"
  ) %>%
  mutate(
    air_temp_valid_cells =
      replace_na(
        air_temp_valid_cells,
        0L
      ),
    
    air_temp_valid_projected_area =
      replace_na(
        air_temp_valid_projected_area,
        0
      ),
    
    air_temp_coverage_pct =
      air_temp_valid_projected_area /
      tract_projected_area * 100,
    
    air_temp_coverage_reliable =
      air_temp_coverage_pct >=
      air_temp_coverage_threshold,
    
    air_temp_coverage_status = case_when(
      air_temp_valid_cells == 0 ~
        "No valid raster measurements",
      
      !air_temp_coverage_reliable ~
        "Insufficient raster coverage",
      
      TRUE ~
        "Reliable raster coverage"
    )
  ) %>%
  as_tibble()

# Review raster coverage

summary(
  tract_air_temperature$
    air_temp_coverage_pct
)

# Confirm raster coverage range

stopifnot(
  all(
    tract_air_temperature$
      air_temp_coverage_pct >= 0
  ),
  
  all(
    tract_air_temperature$
      air_temp_coverage_pct <= 100.01
  )
)

# Restrict indicators to reliable raster coverage

air_temp_measurement_columns <- c(
  "tract_air_temp_mean_f",
  "tract_air_temp_min_f",
  "tract_air_temp_max_f",
  "tract_air_temp_sd_f"
)

tract_air_temperature <-
  tract_air_temperature %>%
  mutate(
    air_temp_coverage_pct =
      pmin(air_temp_coverage_pct, 100),
    
    across(
      all_of(air_temp_measurement_columns),
      ~ replace(
        .x,
        !air_temp_coverage_reliable,
        NA_real_
      )
    )
  ) %>%
  select(-tract_projected_area) %>%
  as_tibble()

# Review tract-level air temperature dataset

dim(tract_air_temperature)

glimpse(tract_air_temperature)

# Review temperature distributions

tract_air_temperature %>%
  select(
    all_of(air_temp_measurement_columns),
    air_temp_coverage_pct,
    air_temp_valid_cells
  ) %>%
  summary()

# Summarize raster coverage

air_temp_coverage_summary <-
  tract_air_temperature %>%
  count(
    air_temp_coverage_status,
    name = "tracts"
  ) %>%
  mutate(
    pct_tracts = tracts / sum(tracts) * 100
  ) %>%
  as_tibble()

air_temp_coverage_summary %>%
  print(n = Inf, width = Inf)

# Prepare air temperature review dataset

tract_air_temp_review <-
  tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    census_tract = ctlabel,
    neighborhood = ntaname,
    population
  ) %>%
  left_join(
    tract_air_temperature,
    by = "geoid"
  ) %>%
  left_join(
    tract_surface_temperature %>%
      select(
        geoid,
        tract_surface_temp_mean_f
      ),
    by = "geoid"
  ) %>%
  left_join(
    tract_environmental_indicators %>%
      select(
        geoid,
        environmental_nta_name,
        nta_air_temp_20230902_f,
        nta_tree_cover_pct
      ),
    by = "geoid"
  ) %>%
  mutate(
    surface_air_temp_difference_f =
      tract_surface_temp_mean_f -
      tract_air_temp_mean_f
  ) %>%
  as_tibble()

# Review insufficient raster coverage

tract_air_temp_review %>%
  filter(!air_temp_coverage_reliable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    air_temp_coverage_pct,
    air_temp_coverage_status
  ) %>%
  arrange(air_temp_coverage_pct) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review hottest census tracts

tract_air_temp_review %>%
  filter(air_temp_coverage_reliable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    tract_air_temp_mean_f,
    tract_surface_temp_mean_f,
    surface_air_temp_difference_f
  ) %>%
  arrange(desc(tract_air_temp_mean_f)) %>%
  slice_head(n = 10) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review hottest populated census tracts

tract_air_temp_review %>%
  filter(
    air_temp_coverage_reliable,
    population > 0
  ) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    tract_air_temp_mean_f,
    tract_surface_temp_mean_f,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(tract_air_temp_mean_f)) %>%
  slice_head(n = 10) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review surface and air temperature differences

summary(
  tract_air_temp_review$
    surface_air_temp_difference_f
)

# Summarize air temperature by borough

air_temp_borough_summary <-
  tract_air_temp_review %>%
  group_by(borough) %>%
  summarise(
    total_tracts = n(),
    
    reliable_tracts = sum(
      air_temp_coverage_reliable
    ),
    
    mean_tract_air_temp_f = mean(
      tract_air_temp_mean_f,
      na.rm = TRUE
    ),
    
    median_tract_air_temp_f = median(
      tract_air_temp_mean_f,
      na.rm = TRUE
    ),
    
    mean_surface_air_difference_f = mean(
      surface_air_temp_difference_f,
      na.rm = TRUE
    ),
    
    mean_raster_coverage_pct = mean(
      air_temp_coverage_pct
    ),
    
    total_population = sum(
      population,
      na.rm = TRUE
    ),
    
    population_in_reliable_tracts = sum(
      population[air_temp_coverage_reliable],
      na.rm = TRUE
    ),
    
    population_coverage_pct =
      population_in_reliable_tracts /
      total_population * 100,
    
    .groups = "drop"
  ) %>%
  as_tibble()

air_temp_borough_summary %>%
  print(n = Inf, width = Inf)

# Review southeastern Queens census tracts

tract_air_temp_review %>%
  filter(
    geoid %in% c(
      "36081029400",
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200"
    )
  ) %>%
  select(
    geoid,
    census_tract,
    neighborhood,
    tract_air_temp_mean_f,
    tract_air_temp_min_f,
    tract_air_temp_max_f,
    tract_air_temp_sd_f,
    tract_surface_temp_mean_f,
    surface_air_temp_difference_f,
    nta_air_temp_20230902_f,
    nta_tree_cover_pct,
    air_temp_coverage_pct
  ) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Validate air temperature extraction

air_temp_validation <- tibble(
  total_tracts =
    nrow(tract_air_temperature),
  
  unique_tracts =
    n_distinct(tract_air_temperature$geoid),
  
  reliable_tracts = sum(
    tract_air_temperature$
      air_temp_coverage_reliable
  ),
  
  unavailable_tracts = sum(
    !tract_air_temperature$
      air_temp_coverage_reliable
  ),
  
  missing_mean_temperature = sum(
    is.na(
      tract_air_temperature$
        tract_air_temp_mean_f
    )
  ),
  
  duplicate_geoids = sum(
    duplicated(
      tract_air_temperature$geoid
    )
  ),
  
  minimum_coverage_pct = min(
    tract_air_temperature$
      air_temp_coverage_pct
  ),
  
  maximum_coverage_pct = max(
    tract_air_temperature$
      air_temp_coverage_pct
  )
)

air_temp_validation %>%
  print(width = Inf)

# Confirm air temperature consistency

stopifnot(
  nrow(tract_air_temperature) == 2325,
  
  !anyNA(tract_air_temperature$geoid),
  
  !anyDuplicated(
    tract_air_temperature$geoid
  ),
  
  setequal(
    tract_air_temperature$geoid,
    tracts_final_raw$geoid
  ),
  
  all(
    tract_air_temperature$
      tract_air_temp_min_f <=
      tract_air_temperature$
      tract_air_temp_mean_f + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    tract_air_temperature$
      tract_air_temp_mean_f <=
      tract_air_temperature$
      tract_air_temp_max_f + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    tract_air_temperature$
      tract_air_temp_sd_f >= 0,
    na.rm = TRUE
  ),
  
  air_temp_validation$
    missing_mean_temperature ==
    air_temp_validation$
    unavailable_tracts,
  
  sum(air_temp_coverage_summary$tracts) ==
    2325,
  
  sum(
    air_temp_borough_summary$total_population
  ) == sum(
    tracts_final_raw$population,
    na.rm = TRUE
  )
)

# Document air temperature methodology

air_temp_parameters <- tibble(
  parameter = c(
    "Observation date",
    "Raster coordinate system",
    "Raster resolution",
    "Temperature unit",
    "Extraction method",
    "Area interpretation",
    "Coverage denominator",
    "Minimum valid raster coverage",
    "Temperature screening bounds",
    "Standard deviation method",
    "Missing measurement treatment",
    "Borough summary method",
    "Surface-air temperature comparison"
  ),
  
  value = c(
    "2023-09-02",
    "EPSG:3857",
    paste(
      round(terra::res(air_temp_raster), 4),
      collapse = " x "
    ),
    "Presumed Fahrenheit; pending cross-validation",
    "Exact projected cell overlap-weighted extraction",
    "Web Mercator projected area, not true ground area",
    "Total projected census tract polygon area",
    "50 percent",
    "-50 to 200 degrees Fahrenheit",
    "Overlap-weighted population standard deviation",
    "Preserve NA for unavailable indicators",
    "Unweighted average of census tract means",
    "Descriptive comparison; observation timing pending verification"
  )
)

# Export air temperature documentation

write_csv(
  air_temp_coverage_summary,
  "documentation/air_temp_coverage_summary.csv"
)

write_csv(
  air_temp_borough_summary,
  "documentation/air_temp_borough_summary.csv"
)

write_csv(
  air_temp_validation,
  "documentation/air_temp_validation.csv"
)

write_csv(
  air_temp_parameters,
  "documentation/air_temp_parameters.csv"
)

# Release extracted raster observations

rm(air_temp_extracted)

gc()

message("Census tract air temperature extraction completed.")

# 12. Census tract Air Heat Index extraction ---------------

# Import Air Heat Index raster

air_heat_index_raster <- terra::rast(
  "data_raw/nyc_air_heat_index_20230902.tif"
)

# Review raster properties

air_heat_index_raster

terra::res(air_heat_index_raster)

terra::crs(air_heat_index_raster)

# Confirm raster properties

stopifnot(
  terra::nlyr(air_heat_index_raster) == 1,
  st_crs(terra::crs(air_heat_index_raster))$epsg == 3857
)

# Rename raster layer

names(air_heat_index_raster) <- "air_heat_index_f"

# Prepare census tract boundaries

air_heat_index_tracts_sf <-
  tracts_final_sf %>%
  select(geoid) %>%
  st_transform(terra::crs(air_heat_index_raster))

# Calculate projected polygon areas

air_heat_index_tracts_sf$tract_projected_area <-
  as.numeric(
    st_area(air_heat_index_tracts_sf)
  )

# Convert boundaries to SpatVector

air_heat_index_tracts_vect <- terra::vect(
  air_heat_index_tracts_sf
)

# Calculate projected raster cell area

air_heat_index_cell_area <- prod(
  terra::res(air_heat_index_raster)
)

air_heat_index_cell_area

# Extract raster values and overlap fractions

air_heat_index_extracted <- terra::extract(
  air_heat_index_raster,
  air_heat_index_tracts_vect,
  cells = TRUE,
  exact = TRUE,
  ID = TRUE
) %>%
  as_tibble()

# Review extracted raster observations

dim(air_heat_index_extracted)

glimpse(air_heat_index_extracted)

head(air_heat_index_extracted)

# Confirm extraction columns

stopifnot(
  all(
    c(
      "ID",
      "air_heat_index_f",
      "cell",
      "fraction"
    ) %in% names(air_heat_index_extracted)
  )
)

# Prepare census tract lookup

air_heat_index_tract_lookup <-
  air_heat_index_tracts_sf %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  mutate(ID = row_number()) %>%
  select(
    ID,
    geoid,
    tract_projected_area
  )

# Define provisional plausibility bounds

air_heat_index_min_f <- -50

air_heat_index_max_f <- 200

# Identify valid raster observations

air_heat_index_extracted <-
  air_heat_index_extracted %>%
  left_join(
    air_heat_index_tract_lookup,
    by = "ID"
  ) %>%
  mutate(
    overlap_projected_area =
      fraction * air_heat_index_cell_area,
    
    valid_temperature =
      is.finite(air_heat_index_f) &
      air_heat_index_f >= air_heat_index_min_f &
      air_heat_index_f <= air_heat_index_max_f &
      !is.na(fraction) &
      fraction > 0
  )

# Review invalid raster observations

air_heat_index_extracted %>%
  summarise(
    extracted_records = n(),
    
    missing_temperature_records = sum(
      is.na(air_heat_index_f)
    ),
    
    invalid_nonmissing_records = sum(
      !is.na(air_heat_index_f) &
        !valid_temperature
    ),
    
    valid_temperature_records = sum(
      valid_temperature
    )
  ) %>%
  as_tibble() %>%
  print(width = Inf)

# Calculate tract-level Air Heat Index indicators

air_heat_index_summary <-
  air_heat_index_extracted %>%
  filter(valid_temperature) %>%
  group_by(geoid) %>%
  summarise(
    air_heat_index_valid_cells =
      n_distinct(cell),
    
    air_heat_index_valid_projected_area =
      sum(overlap_projected_area),
    
    tract_air_heat_index_mean_f =
      weighted.mean(
        air_heat_index_f,
        overlap_projected_area
      ),
    
    tract_air_heat_index_min_f =
      min(air_heat_index_f),
    
    tract_air_heat_index_max_f =
      max(air_heat_index_f),
    
    tract_air_heat_index_sd_f =
      surface_weighted_sd(
        air_heat_index_f,
        overlap_projected_area
      ),
    
    .groups = "drop"
  ) %>%
  as_tibble()

# Define minimum raster coverage threshold

air_heat_index_coverage_threshold <- 50

# Integrate Air Heat Index indicators

tract_air_heat_index <-
  air_heat_index_tract_lookup %>%
  select(
    geoid,
    tract_projected_area
  ) %>%
  left_join(
    air_heat_index_summary,
    by = "geoid"
  ) %>%
  mutate(
    air_heat_index_valid_cells =
      replace_na(
        air_heat_index_valid_cells,
        0L
      ),
    
    air_heat_index_valid_projected_area =
      replace_na(
        air_heat_index_valid_projected_area,
        0
      ),
    
    air_heat_index_coverage_pct =
      air_heat_index_valid_projected_area /
      tract_projected_area * 100,
    
    air_heat_index_coverage_reliable =
      air_heat_index_coverage_pct >=
      air_heat_index_coverage_threshold,
    
    air_heat_index_coverage_status = case_when(
      air_heat_index_valid_cells == 0 ~
        "No valid raster measurements",
      
      !air_heat_index_coverage_reliable ~
        "Insufficient raster coverage",
      
      TRUE ~
        "Reliable raster coverage"
    )
  ) %>%
  as_tibble()

# Review raster coverage

summary(
  tract_air_heat_index$
    air_heat_index_coverage_pct
)

# Confirm raster coverage range

stopifnot(
  all(
    tract_air_heat_index$
      air_heat_index_coverage_pct >= 0
  ),
  
  all(
    tract_air_heat_index$
      air_heat_index_coverage_pct <= 100.01
  )
)

# Restrict indicators to reliable raster coverage

air_heat_index_measurement_columns <- c(
  "tract_air_heat_index_mean_f",
  "tract_air_heat_index_min_f",
  "tract_air_heat_index_max_f",
  "tract_air_heat_index_sd_f"
)

tract_air_heat_index <-
  tract_air_heat_index %>%
  mutate(
    air_heat_index_coverage_pct =
      pmin(air_heat_index_coverage_pct, 100),
    
    across(
      all_of(air_heat_index_measurement_columns),
      ~ replace(
        .x,
        !air_heat_index_coverage_reliable,
        NA_real_
      )
    )
  ) %>%
  select(-tract_projected_area) %>%
  as_tibble()

# Review tract-level Air Heat Index dataset

dim(tract_air_heat_index)

glimpse(tract_air_heat_index)

# Review Air Heat Index distributions

tract_air_heat_index %>%
  select(
    all_of(air_heat_index_measurement_columns),
    air_heat_index_coverage_pct,
    air_heat_index_valid_cells
  ) %>%
  summary()

# Summarize raster coverage

air_heat_index_coverage_summary <-
  tract_air_heat_index %>%
  count(
    air_heat_index_coverage_status,
    name = "tracts"
  ) %>%
  mutate(
    pct_tracts = tracts / sum(tracts) * 100
  ) %>%
  as_tibble()

air_heat_index_coverage_summary %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Prepare Air Heat Index review dataset

tract_air_heat_index_review <-
  tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    census_tract = ctlabel,
    neighborhood = ntaname,
    population
  ) %>%
  left_join(
    tract_air_heat_index,
    by = "geoid"
  ) %>%
  left_join(
    tract_surface_temperature %>%
      select(
        geoid,
        tract_surface_temp_mean_f
      ),
    by = "geoid"
  ) %>%
  left_join(
    tract_air_temperature %>%
      select(
        geoid,
        tract_air_temp_mean_f
      ),
    by = "geoid"
  ) %>%
  left_join(
    tract_environmental_indicators %>%
      select(
        geoid,
        environmental_nta_name,
        nta_air_heat_index_20230902_f,
        nta_tree_cover_pct
      ),
    by = "geoid"
  ) %>%
  mutate(
    air_heat_index_difference_f =
      tract_air_heat_index_mean_f -
      tract_air_temp_mean_f
  ) %>%
  as_tibble()

# Review insufficient raster coverage

tract_air_heat_index_review %>%
  filter(!air_heat_index_coverage_reliable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    air_heat_index_coverage_pct,
    air_heat_index_coverage_status
  ) %>%
  arrange(air_heat_index_coverage_pct) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review highest Air Heat Index values

tract_air_heat_index_review %>%
  filter(air_heat_index_coverage_reliable) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    tract_air_heat_index_mean_f,
    tract_air_temp_mean_f,
    tract_surface_temp_mean_f,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(tract_air_heat_index_mean_f)) %>%
  slice_head(n = 10) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review highest values in populated tracts

tract_air_heat_index_review %>%
  filter(
    air_heat_index_coverage_reliable,
    population > 0
  ) %>%
  select(
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    tract_air_heat_index_mean_f,
    tract_air_temp_mean_f,
    tract_surface_temp_mean_f,
    nta_tree_cover_pct
  ) %>%
  arrange(desc(tract_air_heat_index_mean_f)) %>%
  slice_head(n = 10) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review differences from air temperature

summary(
  tract_air_heat_index_review$
    air_heat_index_difference_f
)

# Summarize numerical comparison

air_heat_index_comparison_summary <-
  tract_air_heat_index_review %>%
  summarise(
    comparable_tracts = sum(
      !is.na(air_heat_index_difference_f)
    ),
    
    index_below_air_temperature = sum(
      air_heat_index_difference_f < 0,
      na.rm = TRUE
    ),
    
    index_equal_air_temperature = sum(
      air_heat_index_difference_f == 0,
      na.rm = TRUE
    ),
    
    index_above_air_temperature = sum(
      air_heat_index_difference_f > 0,
      na.rm = TRUE
    ),
    
    mean_difference = mean(
      air_heat_index_difference_f,
      na.rm = TRUE
    ),
    
    median_difference = median(
      air_heat_index_difference_f,
      na.rm = TRUE
    ),
    
    minimum_difference = min(
      air_heat_index_difference_f,
      na.rm = TRUE
    ),
    
    maximum_difference = max(
      air_heat_index_difference_f,
      na.rm = TRUE
    )
  ) %>%
  as_tibble()

air_heat_index_comparison_summary %>%
  as_tibble() %>%
  print(width = Inf)

# Summarize Air Heat Index by borough

air_heat_index_borough_summary <-
  tract_air_heat_index_review %>%
  group_by(borough) %>%
  summarise(
    total_tracts = n(),
    
    reliable_tracts = sum(
      air_heat_index_coverage_reliable
    ),
    
    mean_tract_air_heat_index_f = mean(
      tract_air_heat_index_mean_f,
      na.rm = TRUE
    ),
    
    median_tract_air_heat_index_f = median(
      tract_air_heat_index_mean_f,
      na.rm = TRUE
    ),
    
    mean_index_air_difference_f = mean(
      air_heat_index_difference_f,
      na.rm = TRUE
    ),
    
    mean_raster_coverage_pct = mean(
      air_heat_index_coverage_pct
    ),
    
    total_population = sum(
      population,
      na.rm = TRUE
    ),
    
    population_in_reliable_tracts = sum(
      population[air_heat_index_coverage_reliable],
      na.rm = TRUE
    ),
    
    population_coverage_pct =
      population_in_reliable_tracts /
      total_population * 100,
    
    .groups = "drop"
  ) %>%
  as_tibble()

air_heat_index_borough_summary %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Review southeastern Queens census tracts

tract_air_heat_index_review %>%
  filter(
    geoid %in% c(
      "36081029400",
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200"
    )
  ) %>%
  select(
    geoid,
    census_tract,
    neighborhood,
    tract_air_heat_index_mean_f,
    tract_air_heat_index_min_f,
    tract_air_heat_index_max_f,
    tract_air_heat_index_sd_f,
    tract_air_temp_mean_f,
    tract_surface_temp_mean_f,
    air_heat_index_difference_f,
    nta_air_heat_index_20230902_f,
    nta_tree_cover_pct,
    air_heat_index_coverage_pct
  ) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Validate Air Heat Index extraction

air_heat_index_validation <- tibble(
  total_tracts =
    nrow(tract_air_heat_index),
  
  unique_tracts =
    n_distinct(tract_air_heat_index$geoid),
  
  reliable_tracts = sum(
    tract_air_heat_index$
      air_heat_index_coverage_reliable
  ),
  
  unavailable_tracts = sum(
    !tract_air_heat_index$
      air_heat_index_coverage_reliable
  ),
  
  missing_mean_index = sum(
    is.na(
      tract_air_heat_index$
        tract_air_heat_index_mean_f
    )
  ),
  
  duplicate_geoids = sum(
    duplicated(
      tract_air_heat_index$geoid
    )
  ),
  
  minimum_coverage_pct = min(
    tract_air_heat_index$
      air_heat_index_coverage_pct
  ),
  
  maximum_coverage_pct = max(
    tract_air_heat_index$
      air_heat_index_coverage_pct
  )
)

air_heat_index_validation %>%
  as_tibble() %>%
  print(width = Inf)

# Confirm Air Heat Index consistency

stopifnot(
  nrow(tract_air_heat_index) == 2325,
  
  !anyNA(tract_air_heat_index$geoid),
  
  !anyDuplicated(
    tract_air_heat_index$geoid
  ),
  
  setequal(
    tract_air_heat_index$geoid,
    tracts_final_raw$geoid
  ),
  
  all(
    tract_air_heat_index$
      tract_air_heat_index_min_f <=
      tract_air_heat_index$
      tract_air_heat_index_mean_f + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    tract_air_heat_index$
      tract_air_heat_index_mean_f <=
      tract_air_heat_index$
      tract_air_heat_index_max_f + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    tract_air_heat_index$
      tract_air_heat_index_sd_f >= 0,
    na.rm = TRUE
  ),
  
  air_heat_index_validation$
    missing_mean_index ==
    air_heat_index_validation$
    unavailable_tracts,
  
  sum(
    air_heat_index_coverage_summary$tracts
  ) == 2325,
  
  sum(
    air_heat_index_borough_summary$total_population
  ) == sum(
    tracts_final_raw$population,
    na.rm = TRUE
  )
)

# Document Air Heat Index methodology

air_heat_index_parameters <- tibble(
  parameter = c(
    "Observation date",
    "Raster coordinate system",
    "Raster resolution",
    "Indicator definition",
    "Temperature unit",
    "Extraction method",
    "Area interpretation",
    "Coverage denominator",
    "Minimum valid raster coverage",
    "Temperature screening bounds",
    "Standard deviation method",
    "Missing measurement treatment",
    "Borough summary method",
    "Air temperature comparison",
    "Cumulative disadvantage treatment"
  ),
  
  value = c(
    "2023-09-02",
    "EPSG:3857",
    paste(
      round(
        terra::res(air_heat_index_raster),
        4
      ),
      collapse = " x "
    ),
    "Source-defined Air Heat Index; methodology pending verification",
    "Presumed Fahrenheit; pending cross-validation",
    "Exact projected cell overlap-weighted extraction",
    "Web Mercator projected area, not true ground area",
    "Total projected census tract polygon area",
    "50 percent",
    "-50 to 200; provisional numerical screening",
    "Overlap-weighted population standard deviation",
    "Preserve NA for unavailable indicators",
    "Unweighted average of census tract means",
    "Numerical comparison only; physical interpretation pending verification",
    "Supplementary indicator; original disadvantage score unchanged"
  )
)

# Export Air Heat Index documentation

write_csv(
  air_heat_index_coverage_summary,
  "documentation/air_heat_index_coverage_summary.csv"
)

write_csv(
  air_heat_index_borough_summary,
  "documentation/air_heat_index_borough_summary.csv"
)

write_csv(
  air_heat_index_comparison_summary,
  "documentation/air_heat_index_comparison_summary.csv"
)

write_csv(
  air_heat_index_validation,
  "documentation/air_heat_index_validation.csv"
)

write_csv(
  air_heat_index_parameters,
  "documentation/air_heat_index_parameters.csv"
)

# Release extracted raster observations

rm(air_heat_index_extracted)

gc()

message("Census tract Air Heat Index extraction completed.")

# 13. Environmental cross-validation -----------------------

# Integrate census tract environmental estimates

tract_environmental_comparison <-
  tracts_final_raw %>%
  select(
    geoid,
    borough = boroname,
    census_tract = ctlabel,
    neighborhood = ntaname,
    population
  ) %>%
  left_join(
    tract_environmental_indicators,
    by = "geoid"
  ) %>%
  left_join(
    tract_surface_temperature %>%
      select(
        geoid,
        tract_surface_temp_mean_f,
        surface_temp_coverage_pct,
        surface_temp_coverage_reliable
      ),
    by = "geoid"
  ) %>%
  left_join(
    tract_air_temperature %>%
      select(
        geoid,
        tract_air_temp_mean_f,
        air_temp_coverage_pct,
        air_temp_coverage_reliable
      ),
    by = "geoid"
  ) %>%
  left_join(
    tract_air_heat_index %>%
      select(
        geoid,
        tract_air_heat_index_mean_f,
        air_heat_index_coverage_pct,
        air_heat_index_coverage_reliable
      ),
    by = "geoid"
  ) %>%
  mutate(
    surface_temp_difference_f =
      tract_surface_temp_mean_f -
      nta_surface_temp_20230902_f,
    
    air_temp_difference_f =
      tract_air_temp_mean_f -
      nta_air_temp_20230902_f,
    
    air_heat_index_nta_difference_f =
      tract_air_heat_index_mean_f -
      nta_air_heat_index_20230902_f,
    
    surface_air_temp_difference_f =
      tract_surface_temp_mean_f -
      tract_air_temp_mean_f,
    
    air_heat_index_difference_f =
      tract_air_heat_index_mean_f -
      tract_air_temp_mean_f
  ) %>%
  as_tibble()

# Review integrated environmental indicators

dim(tract_environmental_comparison)

glimpse(tract_environmental_comparison)

# Confirm census tract consistency

stopifnot(
  nrow(tract_environmental_comparison) == 2325,
  
  !anyNA(tract_environmental_comparison$geoid),
  
  !anyDuplicated(
    tract_environmental_comparison$geoid
  ),
  
  setequal(
    tract_environmental_comparison$geoid,
    tracts_final_raw$geoid
  )
)

# Define numerical comparison function

environmental_comparison_metrics <- function(
    observed,
    reference
) {
  
  valid <-
    is.finite(observed) &
    is.finite(reference)
  
  observed <- observed[valid]
  
  reference <- reference[valid]
  
  if (length(observed) == 0) {
    
    return(
      tibble(
        comparable_units = 0L,
        mean_raster = NA_real_,
        mean_reference = NA_real_,
        mean_bias = NA_real_,
        median_difference = NA_real_,
        mean_absolute_error = NA_real_,
        root_mean_squared_error = NA_real_,
        pearson_correlation = NA_real_,
        spearman_correlation = NA_real_,
        minimum_difference = NA_real_,
        maximum_difference = NA_real_
      )
    )
    
  }
  
  difference <- observed - reference
  
  correlation_available <-
    length(observed) >= 2 &&
    sd(observed) > 0 &&
    sd(reference) > 0
  
  tibble(
    comparable_units = length(observed),
    
    mean_raster = mean(observed),
    
    mean_reference = mean(reference),
    
    mean_bias = mean(difference),
    
    median_difference = median(difference),
    
    mean_absolute_error = mean(
      abs(difference)
    ),
    
    root_mean_squared_error = sqrt(
      mean(difference^2)
    ),
    
    pearson_correlation = if (
      correlation_available
    ) {
      cor(
        observed,
        reference,
        method = "pearson"
      )
    } else {
      NA_real_
    },
    
    spearman_correlation = if (
      correlation_available
    ) {
      cor(
        observed,
        reference,
        method = "spearman"
      )
    } else {
      NA_real_
    },
    
    minimum_difference = min(difference),
    
    maximum_difference = max(difference)
  )
  
}

# Compare tract estimates with assigned NTA values

tract_environmental_comparison_summary <-
  bind_rows(
    
    environmental_comparison_metrics(
      tract_environmental_comparison$
        tract_surface_temp_mean_f,
      
      tract_environmental_comparison$
        nta_surface_temp_20230902_f
    ) %>%
      mutate(
        indicator = "Surface temperature"
      ),
    
    environmental_comparison_metrics(
      tract_environmental_comparison$
        tract_air_temp_mean_f,
      
      tract_environmental_comparison$
        nta_air_temp_20230902_f
    ) %>%
      mutate(
        indicator = "Air temperature"
      ),
    
    environmental_comparison_metrics(
      tract_environmental_comparison$
        tract_air_heat_index_mean_f,
      
      tract_environmental_comparison$
        nta_air_heat_index_20230902_f
    ) %>%
      mutate(
        indicator = "Air Heat Index"
      )
    
  ) %>%
  relocate(indicator) %>%
  as_tibble()

tract_environmental_comparison_summary %>%
  print(n = Inf, width = Inf)

# Prepare environmental NTA boundaries

environmental_validation_boundaries <-
  nta_environmental_integrated_sf %>%
  select(environmental_nta_code)

# Confirm unique NTA identifiers

stopifnot(
  nrow(environmental_validation_boundaries) == 195,
  
  !anyNA(
    environmental_validation_boundaries$
      environmental_nta_code
  ),
  
  !anyDuplicated(
    environmental_validation_boundaries$
      environmental_nta_code
  )
)

# Define direct NTA raster extraction function

extract_nta_environmental <- function(
    raster,
    boundaries,
    indicator,
    coverage_threshold = 50
) {
  
  names(raster) <- "raster_value"
  
  boundaries_projected <-
    boundaries %>%
    st_transform(
      terra::crs(raster)
    )
  
  boundaries_projected$projected_area <-
    as.numeric(
      st_area(boundaries_projected)
    )
  
  boundary_lookup <-
    boundaries_projected %>%
    st_drop_geometry() %>%
    as_tibble() %>%
    mutate(ID = row_number())
  
  boundaries_vect <- terra::vect(
    boundaries_projected
  )
  
  cell_area <- prod(
    terra::res(raster)
  )
  
  extracted <-
    terra::extract(
      raster,
      boundaries_vect,
      cells = TRUE,
      exact = TRUE,
      ID = TRUE
    ) %>%
    as_tibble() %>%
    left_join(
      boundary_lookup,
      by = "ID"
    ) %>%
    mutate(
      overlap_area =
        fraction * cell_area,
      
      valid_value =
        is.finite(raster_value) &
        raster_value >= -50 &
        raster_value <= 200 &
        !is.na(fraction) &
        fraction > 0
    )
  
  extracted_summary <-
    extracted %>%
    filter(valid_value) %>%
    group_by(environmental_nta_code) %>%
    summarise(
      valid_cells = n_distinct(cell),
      
      valid_area = sum(overlap_area),
      
      raster_mean = weighted.mean(
        raster_value,
        overlap_area
      ),
      
      .groups = "drop"
    )
  
  result <-
    boundary_lookup %>%
    select(
      environmental_nta_code,
      projected_area
    ) %>%
    left_join(
      extracted_summary,
      by = "environmental_nta_code"
    ) %>%
    mutate(
      valid_cells =
        replace_na(valid_cells, 0L),
      
      valid_area =
        replace_na(valid_area, 0),
      
      coverage_pct =
        valid_area /
        projected_area * 100
    ) %>%
    as_tibble()
  
  stopifnot(
    all(result$coverage_pct >= 0),
    
    all(result$coverage_pct <= 100.01)
  )
  
  result <-
    result %>%
    mutate(
      coverage_pct =
        pmin(coverage_pct, 100),
      
      coverage_reliable =
        coverage_pct >= coverage_threshold,
      
      raster_mean = if_else(
        coverage_reliable,
        raster_mean,
        NA_real_
      ),
      
      indicator = indicator
    ) %>%
    select(
      environmental_nta_code,
      indicator,
      valid_cells,
      coverage_pct,
      coverage_reliable,
      raster_mean
    ) %>%
    as_tibble()
  
  return(result)
  
}

# Extract surface temperature by environmental NTA

message(
  "Extracting surface temperature by NTA..."
)

nta_surface_raster_validation <-
  extract_nta_environmental(
    surface_temp_raster,
    environmental_validation_boundaries,
    "Surface temperature"
  )

dim(nta_surface_raster_validation)

summary(
  nta_surface_raster_validation$raster_mean
)

# Extract air temperature by environmental NTA

message(
  "Extracting air temperature by NTA..."
)

nta_air_raster_validation <-
  extract_nta_environmental(
    air_temp_raster,
    environmental_validation_boundaries,
    "Air temperature"
  )

dim(nta_air_raster_validation)

summary(
  nta_air_raster_validation$raster_mean
)

# Extract Air Heat Index by environmental NTA

message(
  "Extracting Air Heat Index by NTA..."
)

nta_air_heat_index_raster_validation <-
  extract_nta_environmental(
    air_heat_index_raster,
    environmental_validation_boundaries,
    "Air Heat Index"
  )

dim(nta_air_heat_index_raster_validation)

summary(
  nta_air_heat_index_raster_validation$raster_mean
)

# Combine direct NTA raster estimates

nta_raster_validation_long <-
  bind_rows(
    nta_surface_raster_validation,
    nta_air_raster_validation,
    nta_air_heat_index_raster_validation
  ) %>%
  as_tibble()

dim(nta_raster_validation_long)

# Prepare published NTA environmental indicators

nta_published_validation_long <-
  nta_environmental_indicators %>%
  select(
    environmental_nta_code,
    environmental_nta_name,
    environmental_borough,
    
    `Surface temperature` =
      nta_surface_temp_20230902_f,
    
    `Air temperature` =
      nta_air_temp_20230902_f,
    
    `Air Heat Index` =
      nta_air_heat_index_20230902_f
  ) %>%
  pivot_longer(
    cols = c(
      `Surface temperature`,
      `Air temperature`,
      `Air Heat Index`
    ),
    
    names_to = "indicator",
    
    values_to = "published_mean"
  ) %>%
  as_tibble()

dim(nta_published_validation_long)

# Compare direct raster estimates with published values

nta_environmental_comparison <-
  nta_raster_validation_long %>%
  left_join(
    nta_published_validation_long,
    by = c(
      "environmental_nta_code",
      "indicator"
    )
  ) %>%
  mutate(
    difference =
      raster_mean - published_mean,
    
    absolute_difference =
      abs(difference),
    
    comparable =
      coverage_reliable &
      is.finite(raster_mean) &
      is.finite(published_mean)
  ) %>%
  as_tibble()

dim(nta_environmental_comparison)

glimpse(nta_environmental_comparison)

# Review NTA raster coverage

nta_environmental_coverage_summary <-
  nta_environmental_comparison %>%
  group_by(indicator) %>%
  summarise(
    total_ntas = n(),
    
    reliable_ntas = sum(
      coverage_reliable
    ),
    
    published_values = sum(
      !is.na(published_mean)
    ),
    
    comparable_ntas = sum(
      comparable
    ),
    
    minimum_coverage_pct = min(
      coverage_pct
    ),
    
    mean_coverage_pct = mean(
      coverage_pct
    ),
    
    .groups = "drop"
  ) %>%
  as_tibble()

nta_environmental_coverage_summary %>%
  print(n = Inf, width = Inf)

# Calculate direct NTA comparison metrics

nta_environmental_comparison_summary <-
  nta_environmental_comparison %>%
  filter(comparable) %>%
  group_by(indicator) %>%
  group_modify(
    ~ environmental_comparison_metrics(
      .x$raster_mean,
      .x$published_mean
    )
  ) %>%
  ungroup() %>%
  as_tibble()

nta_environmental_comparison_summary %>%
  print(n = Inf, width = Inf)

# Compare both geographic scales

environmental_cross_validation_summary <-
  bind_rows(
    
    tract_environmental_comparison_summary %>%
      mutate(
        comparison_scale =
          "Census tract versus assigned NTA"
      ),
    
    nta_environmental_comparison_summary %>%
      mutate(
        comparison_scale =
          "Direct NTA versus published NTA"
      )
    
  ) %>%
  relocate(
    comparison_scale,
    indicator
  ) %>%
  arrange(
    indicator,
    comparison_scale
  ) %>%
  as_tibble()

environmental_cross_validation_summary %>%
  print(n = Inf, width = Inf)

# Review largest NTA discrepancies

nta_environmental_discrepancies <-
  nta_environmental_comparison %>%
  filter(comparable) %>%
  group_by(indicator) %>%
  arrange(
    desc(absolute_difference),
    .by_group = TRUE
  ) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(
    indicator,
    environmental_nta_code,
    environmental_nta_name,
    environmental_borough,
    raster_mean,
    published_mean,
    difference,
    absolute_difference,
    coverage_pct
  ) %>%
  as_tibble()

nta_environmental_discrepancies %>%
  print(n = Inf, width = Inf)

# Review unavailable NTA comparisons

nta_environmental_comparison %>%
  filter(!comparable) %>%
  select(
    environmental_nta_code,
    indicator,
    raster_mean,
    published_mean,
    coverage_pct,
    coverage_reliable
  ) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Compare raster estimates by borough

environmental_cross_validation_borough <-
  nta_environmental_comparison %>%
  filter(comparable) %>%
  group_by(
    environmental_borough,
    indicator
  ) %>%
  group_modify(
    ~ environmental_comparison_metrics(
      .x$raster_mean,
      .x$published_mean
    )
  ) %>%
  ungroup() %>%
  as_tibble()

environmental_cross_validation_borough %>%
  print(n = Inf, width = Inf)

# Review southeastern Queens census tracts

tract_environmental_comparison %>%
  filter(
    geoid %in% c(
      "36081029400",
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200"
    )
  ) %>%
  select(
    geoid,
    census_tract,
    neighborhood,
    environmental_nta_name,
    
    tract_surface_temp_mean_f,
    nta_surface_temp_20230902_f,
    surface_temp_difference_f,
    
    tract_air_temp_mean_f,
    nta_air_temp_20230902_f,
    air_temp_difference_f,
    
    tract_air_heat_index_mean_f,
    nta_air_heat_index_20230902_f,
    air_heat_index_nta_difference_f,
    
    nta_tree_cover_pct
  ) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

# Prepare NTA comparison plots

environmental_validation_plot <-
  nta_environmental_comparison %>%
  filter(comparable) %>%
  ggplot(
    aes(
      x = published_mean,
      y = raster_mean
    )
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_point(
    aes(color = indicator),
    alpha = 0.65,
    size = 1.8
  ) +
  facet_wrap(
    ~ indicator,
    scales = "free"
  ) +
  scale_color_manual(
    values = c(
      "Surface temperature" = "#D97757",
      "Air temperature" = "#6595B8",
      "Air Heat Index" = "#779B7A"
    )
  ) +
  labs(
    title = "Comparing raster estimates with published NTA indicators",
    
    subtitle = "September 2, 2023",
    
    x = "Published NTA mean",
    
    y = "Raster-derived NTA mean",
    
    caption = paste(
      "Dashed line indicates numerical agreement.",
      "Temperature units remain provisional."
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      face = "bold"
    )
  )

environmental_validation_plot

# Save diagnostic plot

ggsave(
  filename =
    "documentation/environmental_cross_validation.png",
  
  plot = environmental_validation_plot,
  
  width = 12,
  
  height = 5,
  
  dpi = 300,
  
  bg = "white"
)

# Validate environmental cross-validation

environmental_cross_validation_checks <- tibble(
  
  census_tracts =
    nrow(tract_environmental_comparison),
  
  unique_census_tracts =
    n_distinct(
      tract_environmental_comparison$geoid
    ),
  
  environmental_ntas =
    n_distinct(
      nta_environmental_comparison$
        environmental_nta_code
    ),
  
  raster_nta_records =
    nrow(nta_raster_validation_long),
  
  published_nta_records =
    nrow(nta_published_validation_long),
  
  comparison_records =
    nrow(nta_environmental_comparison),
  
  duplicate_comparison_records =
    sum(
      duplicated(
        nta_environmental_comparison %>%
          select(
            environmental_nta_code,
            indicator
          )
      )
    ),
  
  comparable_records =
    sum(
      nta_environmental_comparison$comparable
    ),
  
  unavailable_records =
    sum(
      !nta_environmental_comparison$comparable
    ),
  
  comparison_summary_rows =
    nrow(
      environmental_cross_validation_summary
    )
)

environmental_cross_validation_checks %>%
  print(width = Inf)

# Confirm cross-validation consistency

stopifnot(
  
  environmental_cross_validation_checks$
    census_tracts == 2325,
  
  environmental_cross_validation_checks$
    unique_census_tracts == 2325,
  
  environmental_cross_validation_checks$
    environmental_ntas == 195,
  
  environmental_cross_validation_checks$
    raster_nta_records == 585,
  
  environmental_cross_validation_checks$
    published_nta_records == 582,
  
  environmental_cross_validation_checks$
    comparison_records == 585,
  
  environmental_cross_validation_checks$
    duplicate_comparison_records == 0,
  
  environmental_cross_validation_checks$
    comparable_records +
    environmental_cross_validation_checks$
    unavailable_records == 585,
  
  environmental_cross_validation_checks$
    comparison_summary_rows == 6,
  
  all(
    environmental_cross_validation_summary$
      mean_absolute_error >= 0,
    na.rm = TRUE
  ),
  
  all(
    environmental_cross_validation_summary$
      root_mean_squared_error >= 0,
    na.rm = TRUE
  ),
  
  all(
    abs(
      environmental_cross_validation_summary$
        pearson_correlation
    ) <= 1 + 1e-8,
    na.rm = TRUE
  ),
  
  all(
    abs(
      environmental_cross_validation_summary$
        spearman_correlation
    ) <= 1 + 1e-8,
    na.rm = TRUE
  )
)

# Document environmental cross-validation methodology

environmental_cross_validation_parameters <- tibble(
  
  parameter = c(
    "Observation date",
    "Comparison scale 1",
    "Comparison scale 2",
    "Raster extraction",
    "Area weighting",
    "Minimum raster coverage",
    "Mean bias",
    "Mean absolute error",
    "Root mean squared error",
    "Pearson correlation",
    "Spearman correlation",
    "Missing data",
    "Temperature units",
    "Air Heat Index interpretation",
    "Validation interpretation",
    "Cumulative disadvantage treatment"
  ),
  
  value = c(
    "2023-09-02",
    
    "Census tract raster mean versus assigned environmental NTA mean",
    
    "Direct NTA raster mean versus published environmental NTA mean",
    
    "Exact raster cell overlap extraction",
    
    "Native projected overlap area; Web Mercator is not true ground area",
    
    "50 percent",
    
    "Mean raster value minus published value",
    
    "Mean absolute numerical difference",
    
    "Square root of mean squared numerical difference",
    
    "Linear association",
    
    "Rank association",
    
    "Exclude unavailable pairs without imputation",
    
    "Presumed Fahrenheit; source confirmation required",
    
    "Source-defined indicator; conventional heat index interpretation unverified",
    
    "Internal numerical consistency assessment, not independent ground-truth validation",
    
    "Supplementary environmental indicators; original score unchanged"
  )
)

# Export cross-validation documentation

write_csv(
  environmental_cross_validation_summary,
  "documentation/environmental_cross_validation_summary.csv"
)

write_csv(
  nta_environmental_comparison,
  "documentation/environmental_nta_raster_comparison.csv"
)

write_csv(
  nta_environmental_coverage_summary,
  "documentation/environmental_nta_raster_coverage.csv"
)

write_csv(
  nta_environmental_discrepancies,
  "documentation/environmental_nta_discrepancies.csv"
)

write_csv(
  environmental_cross_validation_borough,
  "documentation/environmental_cross_validation_borough.csv"
)

write_csv(
  environmental_cross_validation_checks,
  "documentation/environmental_cross_validation_checks.csv"
)

write_csv(
  environmental_cross_validation_parameters,
  "documentation/environmental_cross_validation_parameters.csv"
)

gc()

message(
  "Environmental cross-validation completed."
)

# 13A. Environmental data alignment investigation ------------

# Define alignment comparison function

compare_environmental_alignment <- function(data, offset) {
  
  raster_values <- data$raster_mean
  
  published_values <- data$published_mean
  
  if (offset > 0) {
    
    published_values <- lead(
      published_values,
      n = offset
    )
    
  } else if (offset < 0) {
    
    published_values <- lag(
      published_values,
      n = abs(offset)
    )
    
  }
  
  environmental_comparison_metrics(
    raster_values,
    published_values
  ) %>%
    mutate(row_offset = offset) %>%
    relocate(row_offset)
  
}

# Test potential row displacement

environmental_alignment_tests <-
  nta_environmental_comparison %>%
  group_by(indicator) %>%
  group_modify(
    ~ map_dfr(
      -5:5,
      function(offset) {
        compare_environmental_alignment(
          .x,
          offset
        )
      }
    )
  ) %>%
  ungroup() %>%
  as_tibble()

# Review all alignment results

environmental_alignment_tests %>%
  select(
    indicator,
    row_offset,
    comparable_units,
    mean_bias,
    mean_absolute_error,
    root_mean_squared_error,
    pearson_correlation,
    spearman_correlation
  ) %>%
  print(n = Inf, width = Inf)

# Identify strongest alignment by indicator

environmental_best_alignment <-
  environmental_alignment_tests %>%
  group_by(indicator) %>%
  slice_max(
    order_by = pearson_correlation,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

environmental_best_alignment %>%
  print(n = Inf, width = Inf)

# Compare original and strongest alignment

environmental_alignment_summary <-
  bind_rows(
    
    environmental_alignment_tests %>%
      filter(row_offset == 0) %>%
      mutate(alignment = "Original"),
    
    environmental_best_alignment %>%
      mutate(alignment = "Best tested alignment")
    
  ) %>%
  select(
    indicator,
    alignment,
    row_offset,
    comparable_units,
    mean_absolute_error,
    root_mean_squared_error,
    pearson_correlation,
    spearman_correlation
  ) %>%
  arrange(indicator, alignment)

environmental_alignment_summary %>%
  print(n = Inf, width = Inf)

# Review neighboring published values

environmental_alignment_review <-
  nta_environmental_comparison %>%
  group_by(indicator) %>%
  mutate(
    
    previous_nta_code =
      lag(environmental_nta_code),
    
    previous_published_mean =
      lag(published_mean),
    
    next_nta_code =
      lead(environmental_nta_code),
    
    next_published_mean =
      lead(published_mean),
    
    previous_difference =
      raster_mean - previous_published_mean,
    
    next_difference =
      raster_mean - next_published_mean
    
  ) %>%
  ungroup()

environmental_alignment_review %>%
  group_by(indicator) %>%
  slice_head(n = 15) %>%
  ungroup() %>%
  select(
    indicator,
    environmental_nta_code,
    raster_mean,
    published_mean,
    previous_nta_code,
    previous_published_mean,
    previous_difference,
    next_nta_code,
    next_published_mean,
    next_difference
  ) %>%
  print(n = Inf, width = Inf)

# Plot correlation by row offset

environmental_alignment_plot <-
  environmental_alignment_tests %>%
  ggplot(
    aes(
      x = row_offset,
      y = pearson_correlation,
      color = indicator
    )
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  scale_x_continuous(
    breaks = -5:5
  ) +
  scale_color_manual(
    values = c(
      "Surface temperature" = "#D97757",
      "Air temperature" = "#6595B8",
      "Air Heat Index" = "#779B7A"
    )
  ) +
  labs(
    title = "Testing environmental data alignment",
    subtitle = "Diagnostic comparison of alternative row offsets",
    x = "Published data row offset",
    y = "Pearson correlation",
    color = NULL,
    caption = "Row displacement tests do not establish correct geographic attribution."
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

environmental_alignment_plot

# Export diagnostic results

write_csv(
  environmental_alignment_tests,
  "documentation/environmental_alignment_tests.csv"
)

write_csv(
  environmental_alignment_summary,
  "documentation/environmental_alignment_summary.csv"
)

write_csv(
  environmental_alignment_review,
  "documentation/environmental_alignment_review.csv"
)

ggsave(
  filename =
    "documentation/environmental_alignment_diagnostic.png",
  plot = environmental_alignment_plot,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

message(
  "Environmental data alignment investigation completed."
)

# 13B. Environmental source alignment verification ------------

# Import original environmental sources

environmental_csv_source <-
  read_csv(
    "data_raw/nyc_nta_environmental_indicators.csv",
    col_types = cols(.default = col_character())
  ) %>%
  clean_names()

environmental_gpkg_source <-
  st_read(
    "data_raw/nyc_nta_environmental.gpkg",
    layer = "NTA_Level_GeoPackage",
    quiet = TRUE
  ) %>%
  clean_names()

# Review original source dimensions

dim(environmental_csv_source)

dim(environmental_gpkg_source)

names(environmental_csv_source)

names(environmental_gpkg_source)

# Prepare original CSV identifiers

environmental_csv_order <-
  environmental_csv_source %>%
  mutate(
    csv_row = row_number()
  ) %>%
  transmute(
    csv_row,
    environmental_nta_code = str_trim(ntacode),
    csv_nta_name = ntaname
  )

# Prepare original GeoPackage identifiers

environmental_gpkg_order <-
  environmental_gpkg_source %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  mutate(
    gpkg_row = row_number()
  ) %>%
  transmute(
    gpkg_row,
    environmental_nta_code = str_trim(ntacode),
    gpkg_nta_name = ntaname
  )

# Confirm unique identifiers

stopifnot(
  !anyDuplicated(
    environmental_csv_order$environmental_nta_code
  ),
  !anyDuplicated(
    environmental_gpkg_order$environmental_nta_code
  )
)

# Compare original source ordering

environmental_source_order <-
  environmental_gpkg_order %>%
  full_join(
    environmental_csv_order,
    by = "environmental_nta_code"
  ) %>%
  mutate(
    row_difference = gpkg_row - csv_row,
    name_match = gpkg_nta_name == csv_nta_name
  ) %>%
  arrange(gpkg_row) %>%
  as_tibble()

environmental_source_order %>%
  slice_head(n = 20) %>%
  print(n = Inf, width = Inf)

environmental_source_order %>%
  count(row_difference) %>%
  print(n = Inf, width = Inf)

# Review unmatched source identifiers

environmental_source_order %>%
  filter(
    is.na(csv_row) |
      is.na(gpkg_row)
  ) %>%
  print(n = Inf, width = Inf)

# Review source name consistency

environmental_source_order %>%
  count(name_match) %>%
  print(n = Inf, width = Inf)

# Identify original environmental attribute fields

environmental_attribute_fields <-
  names(environmental_gpkg_source) %>%
  str_subset(
    "20230902|tree|impervious|permeable|cool_roof"
  )

environmental_attribute_fields

# Identify matching GeoPackage temperature fields

environmental_temperature_field_lookup <- tibble(
  indicator = c(
    "Surface temperature",
    "Air temperature",
    "Air Heat Index"
  ),
  csv_field = c(
    "st_20230902",
    "at_20230902",
    "ahi_20230902"
  )
) %>%
  mutate(
    gpkg_candidates = map(
      csv_field,
      function(field) {
        names(environmental_gpkg_source) %>%
          str_subset(
            paste0("(^|_)", field, "$")
          )
      }
    ),
    candidate_count = lengths(gpkg_candidates),
    gpkg_field = map_chr(
      gpkg_candidates,
      function(fields) {
        if (length(fields) == 1) {
          fields
        } else {
          NA_character_
        }
      }
    )
  )

environmental_temperature_field_lookup %>%
  select(-gpkg_candidates) %>%
  print(n = Inf, width = Inf)

# Prepare original GeoPackage attributes

environmental_gpkg_attributes <-
  environmental_gpkg_source %>%
  st_drop_geometry() %>%
  as_tibble()

# Compare original CSV and GeoPackage temperatures

environmental_source_attribute_comparison <-
  map_dfr(
    seq_len(
      nrow(environmental_temperature_field_lookup)
    ),
    function(i) {
      
      indicator_name <-
        environmental_temperature_field_lookup$
        indicator[i]
      
      csv_field <-
        environmental_temperature_field_lookup$
        csv_field[i]
      
      gpkg_field <-
        environmental_temperature_field_lookup$
        gpkg_field[i]
      
      if (is.na(gpkg_field)) {
        
        return(
          tibble(
            indicator = indicator_name,
            environmental_nta_code = NA_character_,
            csv_value = NA_real_,
            gpkg_value = NA_real_,
            difference = NA_real_,
            comparison_status =
              "GeoPackage field unresolved"
          )
        )
        
      }
      
      csv_values <-
        environmental_csv_source %>%
        transmute(
          environmental_nta_code =
            str_trim(ntacode),
          
          csv_value =
            suppressWarnings(
              as.numeric(.data[[csv_field]])
            )
        )
      
      gpkg_values <-
        environmental_gpkg_attributes %>%
        transmute(
          environmental_nta_code =
            str_trim(ntacode),
          
          gpkg_value =
            suppressWarnings(
              as.numeric(
                as.character(.data[[gpkg_field]])
              )
            )
        )
      
      csv_values %>%
        full_join(
          gpkg_values,
          by = "environmental_nta_code"
        ) %>%
        mutate(
          indicator = indicator_name,
          
          difference =
            gpkg_value - csv_value,
          
          comparison_status = case_when(
            !is.finite(csv_value) |
              !is.finite(gpkg_value) ~
              "Unavailable",
            
            abs(difference) <= 0.01 ~
              "Agreement",
            
            TRUE ~ "Disagreement"
          )
        ) %>%
        relocate(indicator)
      
    }
  )

# Summarise source attribute agreement

environmental_source_attribute_summary <-
  environmental_source_attribute_comparison %>%
  count(
    indicator,
    comparison_status
  ) %>%
  as_tibble()

environmental_source_attribute_summary %>%
  print(n = Inf, width = Inf)

# Select independent geographic verification cases

environmental_verification_codes <- c(
  "BK43",
  "BK75",
  "BX40",
  "BK88",
  "BK96",
  "BK72",
  "QN98",
  "QN99"
)

# Prepare original NTA polygons

environmental_verification_boundaries <-
  environmental_gpkg_source %>%
  transmute(
    environmental_nta_code = str_trim(ntacode),
    environmental_nta_name = ntaname
  ) %>%
  filter(
    environmental_nta_code %in%
      environmental_verification_codes
  )

stopifnot(
  nrow(environmental_verification_boundaries) ==
    length(environmental_verification_codes)
)

# Define independent single-polygon extraction

extract_single_nta_temperature <- function(
    raster,
    nta_code,
    indicator_name
) {
  
  boundary <-
    environmental_verification_boundaries %>%
    filter(
      environmental_nta_code == nta_code
    ) %>%
    st_transform(
      terra::crs(raster)
    )
  
  stopifnot(nrow(boundary) == 1)
  
  names(raster) <- "raster_value"
  
  extracted <-
    terra::extract(
      raster,
      terra::vect(boundary),
      cells = TRUE,
      exact = TRUE,
      ID = TRUE
    ) %>%
    as_tibble() %>%
    filter(
      is.finite(raster_value),
      between(raster_value, -50, 200),
      is.finite(fraction),
      fraction > 0
    )
  
  tibble(
    environmental_nta_code = nta_code,
    
    indicator = indicator_name,
    
    independent_valid_cells =
      n_distinct(extracted$cell),
    
    independent_mean =
      if (nrow(extracted) > 0) {
        
        weighted.mean(
          extracted$raster_value,
          extracted$fraction
        )
        
      } else {
        
        NA_real_
        
      }
  )
  
}

# Independently verify surface temperature

message(
  "Verifying individual NTA surface temperatures..."
)

environmental_independent_surface <-
  map_dfr(
    environmental_verification_codes,
    function(nta_code) {
      extract_single_nta_temperature(
        surface_temp_raster,
        nta_code,
        "Surface temperature"
      )
    }
  )

# Independently verify air temperature

message(
  "Verifying individual NTA air temperatures..."
)

environmental_independent_air <-
  map_dfr(
    environmental_verification_codes,
    function(nta_code) {
      extract_single_nta_temperature(
        air_temp_raster,
        nta_code,
        "Air temperature"
      )
    }
  )

# Independently verify Air Heat Index

message(
  "Verifying individual NTA Air Heat Index..."
)

environmental_independent_ahi <-
  map_dfr(
    environmental_verification_codes,
    function(nta_code) {
      extract_single_nta_temperature(
        air_heat_index_raster,
        nta_code,
        "Air Heat Index"
      )
    }
  )

# Combine independent verification results

environmental_independent_verification <-
  bind_rows(
    environmental_independent_surface,
    environmental_independent_air,
    environmental_independent_ahi
  ) %>%
  left_join(
    environmental_alignment_review %>%
      select(
        environmental_nta_code,
        indicator,
        raster_mean,
        published_mean,
        previous_nta_code,
        previous_published_mean,
        next_nta_code,
        next_published_mean
      ),
    by = c(
      "environmental_nta_code",
      "indicator"
    )
  ) %>%
  mutate(
    batch_difference =
      independent_mean - raster_mean,
    
    published_difference =
      independent_mean - published_mean,
    
    previous_published_difference =
      independent_mean - previous_published_mean,
    
    next_published_difference =
      independent_mean - next_published_mean
  ) %>%
  as_tibble()

# Review independent verification results

environmental_independent_verification %>%
  select(
    indicator,
    environmental_nta_code,
    independent_mean,
    raster_mean,
    published_mean,
    previous_published_mean,
    batch_difference,
    published_difference,
    previous_published_difference
  ) %>%
  arrange(
    indicator,
    environmental_nta_code
  ) %>%
  print(n = Inf, width = Inf)

# Compare independent extraction with alternative sources

environmental_independent_summary <-
  environmental_independent_verification %>%
  group_by(indicator) %>%
  summarise(
    verification_cases = n(),
    
    batch_mae =
      mean(
        abs(batch_difference),
        na.rm = TRUE
      ),
    
    published_mae =
      mean(
        abs(published_difference),
        na.rm = TRUE
      ),
    
    previous_published_mae =
      mean(
        abs(previous_published_difference),
        na.rm = TRUE
      ),
    
    next_published_mae =
      mean(
        abs(next_published_difference),
        na.rm = TRUE
      ),
    
    maximum_batch_difference =
      max(
        abs(batch_difference),
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  as_tibble()

environmental_independent_summary %>%
  print(n = Inf, width = Inf)

# Validate diagnostic structure

environmental_source_verification_checks <- tibble(
  csv_records =
    nrow(environmental_csv_source),
  
  gpkg_records =
    nrow(environmental_gpkg_source),
  
  verification_ntas =
    n_distinct(
      environmental_independent_verification$
        environmental_nta_code
    ),
  
  verification_records =
    nrow(environmental_independent_verification),
  
  duplicate_verification_records =
    sum(
      duplicated(
        environmental_independent_verification %>%
          select(
            environmental_nta_code,
            indicator
          )
      )
    ),
  
  missing_independent_values =
    sum(
      is.na(
        environmental_independent_verification$
          independent_mean
      )
    ),
  
  unresolved_gpkg_fields =
    sum(
      is.na(
        environmental_temperature_field_lookup$
          gpkg_field
      )
    )
)

environmental_source_verification_checks %>%
  print(width = Inf)

stopifnot(
  environmental_source_verification_checks$
    csv_records == 194,
  
  environmental_source_verification_checks$
    gpkg_records == 195,
  
  environmental_source_verification_checks$
    verification_ntas == 8,
  
  environmental_source_verification_checks$
    verification_records == 24,
  
  environmental_source_verification_checks$
    duplicate_verification_records == 0
)

# Export source verification documentation

write_csv(
  environmental_source_order,
  "documentation/environmental_source_order.csv"
)

write_csv(
  environmental_temperature_field_lookup %>%
    select(-gpkg_candidates),
  "documentation/environmental_source_field_lookup.csv"
)

write_csv(
  environmental_source_attribute_comparison,
  "documentation/environmental_source_attribute_comparison.csv"
)

write_csv(
  environmental_source_attribute_summary,
  "documentation/environmental_source_attribute_summary.csv"
)

write_csv(
  environmental_independent_verification,
  "documentation/environmental_independent_verification.csv"
)

write_csv(
  environmental_independent_summary,
  "documentation/environmental_independent_summary.csv"
)

write_csv(
  environmental_source_verification_checks,
  "documentation/environmental_source_verification_checks.csv"
)

gc()

message(
  "Environmental source alignment verification completed."
)

# 13C. Environmental indicator quality control ----------------

# Establish environmental indicator quality register

environmental_quality_register <- tribble(
  ~indicator, ~source, ~status, ~reason,
  
  "Heat Vulnerability Index",
  "NYC DOHMH",
  "Retain",
  "Independent source used in original disadvantage analysis",
  
  "Surface temperature",
  "September 2, 2023 raster",
  "Retain",
  "Independent and batch raster extractions agree",
  
  "Air temperature",
  "September 2, 2023 raster",
  "Retain",
  "Independent and batch raster extractions agree",
  
  "Air Heat Index",
  "September 2, 2023 raster",
  "Retain with qualification",
  "Source-defined indicator requiring methodological qualification",
  
  "Published NTA surface temperature",
  "NTA environmental dataset",
  "Exclude",
  "Systematic geographic alignment discrepancy",
  
  "Published NTA air temperature",
  "NTA environmental dataset",
  "Exclude",
  "Systematic geographic alignment discrepancy",
  
  "Published NTA Air Heat Index",
  "NTA environmental dataset",
  "Exclude",
  "Systematic geographic alignment discrepancy",
  
  "Historical maximum surface temperature",
  "NTA environmental dataset",
  "Withhold",
  "Historical geographic attribution not independently verified",
  
  "Historical maximum air temperature",
  "NTA environmental dataset",
  "Withhold",
  "Historical geographic attribution not independently verified",
  
  "Historical maximum Air Heat Index",
  "NTA environmental dataset",
  "Withhold",
  "Historical geographic attribution not independently verified",
  
  "Tree canopy coverage",
  "NTA environmental dataset",
  "Withhold",
  "Geographic attribution not independently verified",
  
  "Impervious surface coverage",
  "NTA environmental dataset",
  "Withhold",
  "Geographic attribution not independently verified",
  
  "Permeable surface coverage",
  "NTA environmental dataset",
  "Withhold",
  "Geographic attribution not independently verified",
  
  "Cool roof coverage",
  "NTA environmental dataset",
  "Withhold",
  "Geographic attribution and denominator require verification",
  
  "Mean radiant temperature",
  "NTA environmental dataset",
  "Withhold",
  "Geographic attribution not independently verified",
  
  "Outdoor Heat Exposure Index",
  "NTA environmental dataset",
  "Withhold",
  "Source inconsistency and geographic attribution concerns"
)

# Review quality-control decisions

environmental_quality_register %>%
  print(n = Inf, width = Inf)

environmental_quality_register %>%
  count(status) %>%
  print(n = Inf)

# Prepare source alignment findings

environmental_alignment_findings <-
  environmental_alignment_summary %>%
  select(
    indicator,
    alignment,
    row_offset,
    comparable_units,
    mean_absolute_error,
    root_mean_squared_error,
    pearson_correlation
  ) %>%
  pivot_wider(
    names_from = alignment,
    values_from = c(
      row_offset,
      comparable_units,
      mean_absolute_error,
      root_mean_squared_error,
      pearson_correlation
    )
  ) %>%
  clean_names() %>%
  mutate(
    mae_reduction_pct = 100 * (
      1 -
        mean_absolute_error_best_tested_alignment /
        mean_absolute_error_original
    )
  )

environmental_alignment_findings %>%
  print(n = Inf, width = Inf)

# Prepare retained environmental indicators

tract_environmental_validated <-
  tracts_final_raw %>%
  select(geoid) %>%
  left_join(
    tract_surface_temperature,
    by = "geoid"
  ) %>%
  left_join(
    tract_air_temperature,
    by = "geoid"
  ) %>%
  left_join(
    tract_air_heat_index,
    by = "geoid"
  ) %>%
  mutate(
    surface_air_temp_difference_f =
      tract_surface_temp_mean_f -
      tract_air_temp_mean_f,
    
    environmental_observation_date =
      as.Date("2023-09-02"),
    
    environmental_temperature_source =
      "Direct raster extraction",
    
    environmental_temperature_unit_status =
      "Fahrenheit inferred from source documentation and values",
    
    nta_environmental_attributes_status =
      "Withheld pending geographic attribution verification"
  )

# Review retained indicators

dim(tract_environmental_validated)

names(tract_environmental_validated)

tract_environmental_validated %>%
  select(
    geoid,
    tract_surface_temp_mean_f,
    tract_air_temp_mean_f,
    surface_air_temp_difference_f
  ) %>%
  slice_head(n = 10) %>%
  print(n = Inf, width = Inf)

# Validate retained environmental indicators

environmental_quality_validation <- tibble(
  expected_tracts =
    nrow(tracts_final_raw),
  
  retained_tracts =
    nrow(tract_environmental_validated),
  
  unique_tracts =
    n_distinct(
      tract_environmental_validated$geoid
    ),
  
  duplicate_tracts =
    sum(
      duplicated(
        tract_environmental_validated$geoid
      )
    ),
  
  missing_surface_temperature =
    sum(
      is.na(
        tract_environmental_validated$
          tract_surface_temp_mean_f
      )
    ),
  
  missing_air_temperature =
    sum(
      is.na(
        tract_environmental_validated$
          tract_air_temp_mean_f
      )
    ),
  
  verified_alignment_indicators =
    nrow(environmental_best_alignment),
  
  maximum_independent_batch_difference =
    max(
      abs(
        environmental_independent_verification$
          batch_difference
      ),
      na.rm = TRUE
    )
)

environmental_quality_validation %>%
  print(width = Inf)

stopifnot(
  nrow(tract_environmental_validated) == 2325,
  
  !anyDuplicated(
    tract_environmental_validated$geoid
  ),
  
  setequal(
    tract_environmental_validated$geoid,
    tracts_final_raw$geoid
  ),
  
  all(
    environmental_best_alignment$row_offset == -1
  ),
  
  all(
    environmental_best_alignment$
      pearson_correlation > 0.99
  ),
  
  environmental_quality_validation$
    maximum_independent_batch_difference < 0.000001
)

# Export quality-control documentation

write_csv(
  environmental_quality_register,
  "documentation/environmental_quality_register.csv"
)

write_csv(
  environmental_alignment_findings,
  "documentation/environmental_alignment_findings.csv"
)

write_csv(
  environmental_quality_validation,
  "documentation/environmental_quality_validation.csv"
)

# Export retained environmental indicators

write_csv(
  tract_environmental_validated,
  "data_processed/nyc_tract_validated_environmental_indicators.csv",
  na = ""
)

message(
  "Environmental indicator quality control completed."
)

# 14. Final supplementary data integration ------------------

# Validate supplementary datasets

supplementary_integration_inputs <- list(
  original = tracts_final_raw,
  accessibility = tract_combined_accessibility,
  disadvantage = tract_expanded_disadvantage,
  environmental = tract_environmental_validated
)

supplementary_input_validation <-
  imap_dfr(
    supplementary_integration_inputs,
    function(data, dataset) {
      tibble(
        dataset = dataset,
        records = nrow(data),
        columns = ncol(data),
        unique_geoids = n_distinct(data$geoid),
        missing_geoids = sum(is.na(data$geoid)),
        duplicate_geoids = sum(duplicated(data$geoid)),
        matching_geoids = setequal(
          data$geoid,
          tracts_final_raw$geoid
        )
      )
    }
  )

supplementary_input_validation %>%

  print(n = Inf, width = Inf)

stopifnot(
  all(supplementary_input_validation$records == 2325),
  all(supplementary_input_validation$unique_geoids == 2325),
  all(supplementary_input_validation$missing_geoids == 0),
  all(supplementary_input_validation$duplicate_geoids == 0),
  all(supplementary_input_validation$matching_geoids)
)

# Prepare additional accessibility indicators

supplementary_accessibility_fields <-
  setdiff(
    names(tract_combined_accessibility),
    c(
      names(tracts_final_raw),
      "borough",
      "neighborhood",
      "census_tract"
    )
  )

tract_accessibility_supplement <-
  tract_combined_accessibility %>%
  select(
    geoid,
    all_of(supplementary_accessibility_fields)
  )

# Prepare additional disadvantage indicators

supplementary_disadvantage_fields <-
  setdiff(
    names(tract_expanded_disadvantage),
    c(
      names(tracts_final_raw),
      names(tract_accessibility_supplement),
      "borough",
      "neighborhood",
      "census_tract"
    )
  )

tract_disadvantage_supplement <-
  tract_expanded_disadvantage %>%
  select(
    geoid,
    all_of(supplementary_disadvantage_fields)
  )

# Prepare retained environmental indicators

supplementary_environmental_fields <-
  setdiff(
    names(tract_environmental_validated),
    c(
      names(tracts_final_raw),
      names(tract_accessibility_supplement),
      names(tract_disadvantage_supplement)
    )
  )

tract_environmental_supplement <-
  tract_environmental_validated %>%
  select(
    geoid,
    all_of(supplementary_environmental_fields)
  )

# Prepare supplementary field inventory

supplementary_field_inventory <- bind_rows(
  tibble(
    component = "Expanded rail accessibility",
    field = supplementary_accessibility_fields
  ),
  tibble(
    component = "Expanded disadvantage",
    field = supplementary_disadvantage_fields
  ),
  tibble(
    component = "Environmental indicators",
    field = supplementary_environmental_fields
  )
)

supplementary_field_inventory %>%
  count(component) %>%
  print(n = Inf)

stopifnot(
  !anyDuplicated(supplementary_field_inventory$field)
)

# Integrate supplementary indicators

tracts_supplementary_final <-
  tracts_final_raw %>%
  left_join(
    tract_accessibility_supplement,
    by = "geoid"
  ) %>%
  left_join(
    tract_disadvantage_supplement,
    by = "geoid"
  ) %>%
  left_join(
    tract_environmental_supplement,
    by = "geoid"
  ) %>%
  as_tibble()

dim(tracts_supplementary_final)

# Confirm original indicators remain unchanged

original_indicator_preservation <-
  map_dfr(
    names(tracts_final_raw),
    function(field) {
      tibble(
        field = field,
        unchanged = identical(
          tracts_final_raw[[field]],
          tracts_supplementary_final[[field]]
        )
      )
    }
  )

original_indicator_preservation %>%
  count(unchanged) %>%
  print(n = Inf)

stopifnot(
  all(original_indicator_preservation$unchanged)
)

# Review original and expanded accessibility

supplementary_accessibility_summary <-
  tracts_supplementary_final %>%
  summarise(
    total_tracts = n(),
    
    original_covered =
      sum(original_rail_within_half_mile),
    
    expanded_covered =
      sum(expanded_rail_within_half_mile),
    
    newly_covered =
      sum(newly_covered_by_commuter_rail),
    
    original_coverage_pct =
      original_covered / total_tracts * 100,
    
    expanded_coverage_pct =
      expanded_covered / total_tracts * 100,
    
    coverage_change_pp =
      expanded_coverage_pct -
      original_coverage_pct,
    
    original_mean_distance =
      mean(nearest_rail_entrance_miles),
    
    expanded_mean_distance =
      mean(nearest_expanded_rail_miles),
    
    population_in_newly_covered_tracts =
      sum(
        population[newly_covered_by_commuter_rail],
        na.rm = TRUE
      )
  )

supplementary_accessibility_summary %>%
  print(width = Inf)

# Review expanded network categories

supplementary_network_summary <-
  tracts_supplementary_final %>%
  group_by(combined_accessibility_category) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    tract_pct =
      census_tracts / sum(census_tracts) * 100,
    
    population_pct =
      population / sum(population) * 100
  )

supplementary_network_summary %>%
  print(n = Inf, width = Inf)

# Compare disadvantage scenarios

supplementary_disadvantage_summary <-
  tracts_supplementary_final %>%
  select(
    geoid,
    population,
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_expanded_shared
  ) %>%
  pivot_longer(
    cols = starts_with("cumulative_disadvantage"),
    names_to = "scenario",
    values_to = "score"
  ) %>%
  mutate(
    scenario = recode(
      scenario,
      
      cumulative_disadvantage_score =
        "Original rail - solo housing",
      
      cumulative_disadvantage_shared =
        "Original rail - shared housing",
      
      cumulative_disadvantage_expanded_solo =
        "Expanded rail - solo housing",
      
      cumulative_disadvantage_expanded_shared =
        "Expanded rail - shared housing"
    )
  ) %>%
  group_by(scenario, score) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(scenario) %>%
  mutate(
    tract_pct =
      census_tracts / sum(census_tracts) * 100,
    
    population_pct =
      population / sum(population) * 100
  ) %>%
  ungroup()

supplementary_disadvantage_summary %>%
  print(n = Inf, width = Inf)

# Review environmental indicators by borough

supplementary_environmental_summary <-
  tracts_supplementary_final %>%
  group_by(boroname) %>%
  summarise(
    census_tracts = n(),
    
    mean_surface_temperature =
      mean(tract_surface_temp_mean_f, na.rm = TRUE),
    
    median_surface_temperature =
      median(tract_surface_temp_mean_f, na.rm = TRUE),
    
    mean_air_temperature =
      mean(tract_air_temp_mean_f, na.rm = TRUE),
    
    median_air_temperature =
      median(tract_air_temp_mean_f, na.rm = TRUE),
    
    mean_air_heat_index =
      mean(tract_air_heat_index_mean_f, na.rm = TRUE),
    
    mean_surface_air_difference =
      mean(surface_air_temp_difference_f, na.rm = TRUE),
    
    population = sum(population, na.rm = TRUE),
    
    .groups = "drop"
  )

supplementary_environmental_summary %>%
  print(n = Inf, width = Inf)

# Compare temperatures by rail accessibility

environmental_accessibility_summary <-
  tracts_supplementary_final %>%
  filter(population > 0) %>%
  group_by(combined_accessibility_category) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(population, na.rm = TRUE),
    
    mean_surface_temperature =
      mean(tract_surface_temp_mean_f, na.rm = TRUE),
    
    median_surface_temperature =
      median(tract_surface_temp_mean_f, na.rm = TRUE),
    
    mean_air_temperature =
      mean(tract_air_temp_mean_f, na.rm = TRUE),
    
    median_air_temperature =
      median(tract_air_temp_mean_f, na.rm = TRUE),
    
    mean_rail_distance =
      mean(nearest_expanded_rail_miles, na.rm = TRUE),
    
    .groups = "drop"
  )

environmental_accessibility_summary %>%
  print(n = Inf, width = Inf)

# Compare temperatures by disadvantage score

environmental_disadvantage_summary <-
  tracts_supplementary_final %>%
  filter(
    population > 0,
    !is.na(cumulative_disadvantage_score)
  ) %>%
  group_by(cumulative_disadvantage_score) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(population, na.rm = TRUE),
    
    mean_surface_temperature =
      mean(tract_surface_temp_mean_f, na.rm = TRUE),
    
    median_surface_temperature =
      median(tract_surface_temp_mean_f, na.rm = TRUE),
    
    mean_air_temperature =
      mean(tract_air_temp_mean_f, na.rm = TRUE),
    
    median_air_temperature =
      median(tract_air_temp_mean_f, na.rm = TRUE),
    
    mean_surface_air_difference =
      mean(surface_air_temp_difference_f, na.rm = TRUE),
    
    .groups = "drop"
  )

environmental_disadvantage_summary %>%
  print(n = Inf, width = Inf)

# Review southeastern Queens case studies

supplementary_case_studies <-
  tracts_supplementary_final %>%
  filter(
    geoid %in% c(
      "36081029400",
      "36081066401",
      "36081065401",
      "36081063800",
      "36081068200"
    )
  ) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    
    nearest_rail_station,
    nearest_rail_entrance_miles,
    
    nearest_commuter_station,
    nearest_commuter_station_miles,
    
    nearest_expanded_station,
    nearest_expanded_mode,
    nearest_expanded_rail_miles,
    
    combined_accessibility_category,
    
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared,
    
    cumulative_disadvantage_score,
    cumulative_disadvantage_expanded_solo,
    
    tract_surface_temp_mean_f,
    tract_air_temp_mean_f,
    tract_air_heat_index_mean_f
  ) %>%
  arrange(geoid)

supplementary_case_studies %>%
  print(n = Inf, width = Inf)

# Identify missing supplementary values

supplementary_missing_summary <-
  map_dfr(
    supplementary_field_inventory$field,
    function(field) {
      tibble(
        field = field,
        
        missing_values = sum(
          is.na(tracts_supplementary_final[[field]])
        ),
        
        missing_pct = mean(
          is.na(tracts_supplementary_final[[field]])
        ) * 100
      )
    }
  ) %>%
  left_join(
    supplementary_field_inventory,
    by = "field"
  ) %>%
  relocate(component) %>%
  arrange(desc(missing_values))

supplementary_missing_summary %>%
  filter(missing_values > 0) %>%
  print(n = Inf, width = Inf)

# Validate final supplementary integration

supplementary_integration_validation <- tibble(
  original_records =
    nrow(tracts_final_raw),
  
  final_records =
    nrow(tracts_supplementary_final),
  
  original_columns =
    ncol(tracts_final_raw),
  
  final_columns =
    ncol(tracts_supplementary_final),
  
  additional_columns =
    final_columns - original_columns,
  
  unique_geoids =
    n_distinct(tracts_supplementary_final$geoid),
  
  duplicate_geoids =
    sum(duplicated(tracts_supplementary_final$geoid)),
  
  duplicate_columns =
    sum(duplicated(names(tracts_supplementary_final))),
  
  unchanged_original_columns =
    sum(original_indicator_preservation$unchanged),
  
  original_population =
    sum(tracts_final_raw$population, na.rm = TRUE),
  
  final_population =
    sum(tracts_supplementary_final$population, na.rm = TRUE),
  
  newly_covered_tracts =
    sum(
      tracts_supplementary_final$newly_covered_by_commuter_rail
    ),
  
  missing_surface_temperature =
    sum(is.na(
      tracts_supplementary_final$tract_surface_temp_mean_f
    )),
  
  missing_air_temperature =
    sum(is.na(
      tracts_supplementary_final$tract_air_temp_mean_f
    )),
  
  missing_air_heat_index =
    sum(is.na(
      tracts_supplementary_final$tract_air_heat_index_mean_f
    ))
)

supplementary_integration_validation %>%
  print(width = Inf)

# Confirm final supplementary consistency

stopifnot(
  nrow(tracts_supplementary_final) == 2325,
  
  ncol(tracts_supplementary_final) == 284,
  
  !anyDuplicated(tracts_supplementary_final$geoid),
  
  !anyDuplicated(names(tracts_supplementary_final)),
  
  setequal(
    tracts_supplementary_final$geoid,
    tracts_final_raw$geoid
  ),
  
  supplementary_integration_validation$additional_columns ==
    nrow(supplementary_field_inventory),
  
  supplementary_integration_validation$original_population ==
    supplementary_integration_validation$final_population,
  
  supplementary_integration_validation$newly_covered_tracts == 77,
  
  supplementary_integration_validation$missing_surface_temperature == 0,
  
  supplementary_integration_validation$missing_air_temperature == 0,
  
  supplementary_integration_validation$missing_air_heat_index == 0,
  
  nrow(supplementary_case_studies) == 5,
  
  all(
    tracts_supplementary_final$nearest_expanded_rail_miles <=
      tracts_supplementary_final$nearest_rail_entrance_miles + 1e-8
  ),
  
  all(
    tracts_supplementary_final$cumulative_disadvantage_expanded_solo <=
      tracts_supplementary_final$cumulative_disadvantage_score,
    na.rm = TRUE
  ),
  
  all(
    tracts_supplementary_final$cumulative_disadvantage_expanded_shared <=
      tracts_supplementary_final$cumulative_disadvantage_shared,
    na.rm = TRUE
  ),
  
  identical(
    is.na(
      tracts_supplementary_final$cumulative_disadvantage_expanded_solo
    ),
    is.na(
      tracts_supplementary_final$cumulative_disadvantage_score
    )
  ),
  
  identical(
    is.na(
      tracts_supplementary_final$cumulative_disadvantage_expanded_shared
    ),
    is.na(
      tracts_supplementary_final$cumulative_disadvantage_shared
    )
  )
)

# Document integration methodology

supplementary_integration_parameters <- tribble(
  ~parameter, ~value,
  
  "Integration identifier",
  "2020 census tract GEOID",
  
  "Original indicators",
  "Preserved without modification",
  
  "Original rail network",
  "NYC Subway and Staten Island Railway entrances",
  
  "Expanded rail network",
  "Original network plus eligible LIRR and Metro-North station points",
  
  "Geographic accessibility threshold",
  "Half-mile straight-line distance",
  
  "Commuter rail affordability",
  "Not incorporated into geographic-only expanded disadvantage scenario",
  
  "Environmental observation date",
  "2023-09-02",
  
  "Environmental temperature source",
  "Direct raster extraction",
  
  "Temperature units",
  "Presumed Fahrenheit pending definitive source confirmation",
  
  "Air Heat Index",
  "Source-defined supplementary indicator",
  
  "Environmental aggregation",
  "Unweighted census tract means in summary tables",
  
  "Published NTA environmental attributes",
  "Withheld or excluded following geographic alignment investigation",
  
  "Primary cumulative disadvantage score",
  "Unchanged",
  
  "Population interpretation",
  "Population residing in classified census tracts, not individual exposure or accessibility"
)

# Export integration documentation

write_csv(
  supplementary_input_validation,
  "documentation/supplementary_input_validation.csv"
)

write_csv(
  supplementary_field_inventory,
  "documentation/supplementary_field_inventory.csv"
)

write_csv(
  original_indicator_preservation,
  "documentation/original_indicator_preservation.csv"
)

write_csv(
  supplementary_missing_summary,
  "documentation/supplementary_missing_summary.csv"
)

write_csv(
  supplementary_integration_validation,
  "documentation/supplementary_integration_validation.csv"
)

write_csv(
  supplementary_integration_parameters,
  "documentation/supplementary_integration_parameters.csv"
)

message(
  "Final supplementary data integration completed."
)

# 15. Final supplementary validation and export --------------

# Prepare output directories

dir.create(
  "data_processed",
  showWarnings = FALSE
)

dir.create(
  "documentation",
  showWarnings = FALSE
)

# Prepare final supplementary spatial dataset

tracts_supplementary_sf <-
  tracts_final_sf %>%
  select(geoid) %>%
  left_join(
    tracts_supplementary_final,
    by = "geoid"
  )

dim(tracts_supplementary_sf)

st_crs(tracts_supplementary_sf)

# Validate supplementary spatial dataset

stopifnot(
  nrow(tracts_supplementary_sf) == 2325,
  
  ncol(tracts_supplementary_sf) == 285,
  
  !anyDuplicated(tracts_supplementary_sf$geoid),
  
  all(st_is_valid(tracts_supplementary_sf)),
  
  !any(st_is_empty(tracts_supplementary_sf)),
  
  st_crs(tracts_supplementary_sf)$epsg == 2263,
  
  setequal(
    tracts_supplementary_sf$geoid,
    tracts_supplementary_final$geoid
  )
)

# Prepare supplementary spatial layers

supplementary_spatial_layers <- list(
  census_tracts_supplementary =
    tracts_supplementary_sf,
  
  rail_entrances =
    rail_entrances_sf,
  
  commuter_rail_stations =
    commuter_rail_sf,
  
  commuter_rail_eligible_stations =
    commuter_rail_eligible,
  
  commuter_rail_branches =
    commuter_branches_sf,
  
  expanded_rail_access_points =
    expanded_rail_sf,
  
  tract_representative_points =
    tract_points_sf
)

# Validate spatial layer inventory

supplementary_spatial_layer_inventory <-
  imap_dfr(
    supplementary_spatial_layers,
    function(data, layer) {
      
      tibble(
        layer = layer,
        
        records = nrow(data),
        
        columns = ncol(data),
        
        geometry_type = paste(
          unique(as.character(st_geometry_type(data))),
          collapse = ", "
        ),
        
        epsg = st_crs(data)$epsg,
        
        invalid_geometries =
          sum(!st_is_valid(data)),
        
        empty_geometries =
          sum(st_is_empty(data))
      )
    }
  )

supplementary_spatial_layer_inventory %>%
  print(n = Inf, width = Inf)

stopifnot(
  all(
    supplementary_spatial_layer_inventory$epsg == 2263
  ),
  
  all(
    supplementary_spatial_layer_inventory$invalid_geometries == 0
  ),
  
  all(
    supplementary_spatial_layer_inventory$empty_geometries == 0
  )
)

# Prepare CSV export datasets

supplementary_csv_exports <- list(
  nyc_tract_supplementary_indicators =
    tracts_supplementary_final,
  
  nyc_commuter_rail_stations_clean =
    commuter_rail_clean,
  
  nyc_supplementary_accessibility_summary =
    supplementary_accessibility_summary,
  
  nyc_supplementary_network_summary =
    supplementary_network_summary,
  
  nyc_supplementary_disadvantage_summary =
    supplementary_disadvantage_summary,
  
  nyc_supplementary_environmental_summary =
    supplementary_environmental_summary,
  
  nyc_environmental_accessibility_summary =
    environmental_accessibility_summary,
  
  nyc_environmental_disadvantage_summary =
    environmental_disadvantage_summary,
  
  nyc_supplementary_case_studies =
    supplementary_case_studies
)

# Export supplementary CSV files

iwalk(
  supplementary_csv_exports,
  function(data, filename) {
    
    write_csv(
      data,
      file.path(
        "data_processed",
        paste0(filename, ".csv")
      ),
      na = ""
    )
  }
)

# Define supplementary GeoPackage

supplementary_gpkg_path <-
  "data_processed/nyc_subway_equity_supplementary.gpkg"

# Export supplementary spatial layers

iwalk(
  supplementary_spatial_layers,
  function(data, layer) {
    
    st_write(
      data,
      dsn = supplementary_gpkg_path,
      layer = layer,
      delete_layer = TRUE,
      quiet = TRUE
    )
  }
)

# Review exported GeoPackage

st_layers(supplementary_gpkg_path)

# Reimport supplementary CSV

supplementary_csv_check <- read_csv(
  "data_processed/nyc_tract_supplementary_indicators.csv",
  
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()
  ),
  
  show_col_types = FALSE
)

# Reimport supplementary spatial dataset

supplementary_sf_check <- st_read(
  supplementary_gpkg_path,
  layer = "census_tracts_supplementary",
  quiet = TRUE
)

# Align records for comparison

supplementary_csv_check <-
  supplementary_csv_check %>%
  arrange(geoid)

supplementary_sf_check <-
  supplementary_sf_check %>%
  arrange(geoid)

supplementary_original_check <-
  tracts_supplementary_final %>%
  arrange(geoid)

# Define important analytical fields

supplementary_check_fields <- c(
  "population",
  
  "nearest_rail_entrance_miles",
  
  "nearest_commuter_station_miles",
  
  "nearest_expanded_rail_miles",
  
  "combined_accessibility_category",
  
  "cumulative_disadvantage_score",
  
  "cumulative_disadvantage_shared",
  
  "cumulative_disadvantage_expanded_solo",
  
  "cumulative_disadvantage_expanded_shared",
  
  "monthly_residual_after_transit_solo",
  
  "monthly_residual_after_transit_shared",
  
  "tract_surface_temp_mean_f",
  
  "tract_air_temp_mean_f",
  
  "tract_air_heat_index_mean_f"
)

# Compare important analytical fields

supplementary_field_export_check <-
  map_dfr(
    supplementary_check_fields,
    function(field) {
      
      tibble(
        field = field,
        
        csv_matches = isTRUE(
          all.equal(
            supplementary_original_check[[field]],
            supplementary_csv_check[[field]],
            tolerance = 1e-8,
            check.attributes = FALSE
          )
        ),
        
        gpkg_matches = isTRUE(
          all.equal(
            supplementary_original_check[[field]],
            supplementary_sf_check[[field]],
            tolerance = 1e-8,
            check.attributes = FALSE
          )
        )
      )
    }
  )

supplementary_field_export_check %>%
  print(n = Inf, width = Inf)

# Validate all exported spatial layers

supplementary_layer_export_check <-
  imap_dfr(
    supplementary_spatial_layers,
    function(data, layer) {
      
      exported <- st_read(
        supplementary_gpkg_path,
        layer = layer,
        quiet = TRUE
      )
      
      tibble(
        layer = layer,
        
        expected_records = nrow(data),
        
        exported_records = nrow(exported),
        
        matching_records =
          nrow(data) == nrow(exported),
        
        matching_crs =
          st_crs(data) == st_crs(exported),
        
        invalid_geometries =
          sum(!st_is_valid(exported)),
        
        empty_geometries =
          sum(st_is_empty(exported))
      )
    }
  )

supplementary_layer_export_check %>%
  print(n = Inf, width = Inf)

# Prepare final export validation

supplementary_export_validation <- tibble(
  csv_records =
    nrow(supplementary_csv_check),
  
  csv_columns =
    ncol(supplementary_csv_check),
  
  gpkg_records =
    nrow(supplementary_sf_check),
  
  gpkg_columns =
    ncol(supplementary_sf_check),
  
  csv_unique_geoids =
    n_distinct(supplementary_csv_check$geoid),
  
  gpkg_unique_geoids =
    n_distinct(supplementary_sf_check$geoid),
  
  csv_parsing_problems =
    nrow(problems(supplementary_csv_check)),
  
  csv_population =
    sum(supplementary_csv_check$population),
  
  gpkg_population =
    sum(supplementary_sf_check$population),
  
  gpkg_epsg =
    st_crs(supplementary_sf_check)$epsg,
  
  csv_fields_matching =
    sum(supplementary_field_export_check$csv_matches),
  
  gpkg_fields_matching =
    sum(supplementary_field_export_check$gpkg_matches),
  
  spatial_layers_matching =
    sum(supplementary_layer_export_check$matching_records)
)

supplementary_export_validation %>%
  print(width = Inf)

# Confirm successful supplementary exports

stopifnot(
  nrow(supplementary_csv_check) == 2325,
  
  ncol(supplementary_csv_check) == 284,
  
  nrow(supplementary_sf_check) == 2325,
  
  ncol(supplementary_sf_check) == 285,
  
  !anyDuplicated(supplementary_csv_check$geoid),
  
  !anyDuplicated(supplementary_sf_check$geoid),
  
  identical(
    supplementary_csv_check$geoid,
    supplementary_original_check$geoid
  ),
  
  identical(
    supplementary_sf_check$geoid,
    supplementary_original_check$geoid
  ),
  
  nrow(problems(supplementary_csv_check)) == 0,
  
  sum(supplementary_csv_check$population) == 8483844,
  
  sum(supplementary_sf_check$population) == 8483844,
  
  all(supplementary_field_export_check$csv_matches),
  
  all(supplementary_field_export_check$gpkg_matches),
  
  all(supplementary_layer_export_check$matching_records),
  
  all(supplementary_layer_export_check$matching_crs),
  
  all(
    supplementary_layer_export_check$invalid_geometries == 0
  ),
  
  all(
    supplementary_layer_export_check$empty_geometries == 0
  )
)

# Prepare exported file inventory

supplementary_export_paths <- c(
  file.path(
    "data_processed",
    paste0(
      names(supplementary_csv_exports),
      ".csv"
    )
  ),
  
  supplementary_gpkg_path
)

supplementary_export_inventory <- tibble(
  file = supplementary_export_paths,
  
  exists = file.exists(supplementary_export_paths),
  
  size_mb =
    file.info(supplementary_export_paths)$size / 1e6
)

supplementary_export_inventory %>%
  print(n = Inf, width = Inf)

stopifnot(
  all(supplementary_export_inventory$exists),
  
  all(supplementary_export_inventory$size_mb > 0)
)

# Export validation documentation

write_csv(
  supplementary_export_validation,
  "documentation/supplementary_export_validation.csv"
)

write_csv(
  supplementary_spatial_layer_inventory,
  "documentation/supplementary_spatial_layer_inventory.csv"
)

write_csv(
  supplementary_export_inventory,
  "documentation/supplementary_export_inventory.csv"
)

write_csv(
  supplementary_field_export_check,
  "documentation/supplementary_field_export_check.csv"
)

write_csv(
  supplementary_layer_export_check,
  "documentation/supplementary_layer_export_check.csv"
)

# Complete supplementary data integration

message(
  "Supplementary data validation and export completed."
)