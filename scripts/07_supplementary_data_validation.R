# ============================================================
# Mind the Gap: Mapping Cumulative Urban Disadvantage in NYC
# 07 - Supplementary Data Validation
# Author: Manfred Yuen
# ============================================================

# 1. Setup ----------------------------------------------------

source("scripts/00_setup.R")

library(tidyverse)
library(janitor)
library(sf)
library(terra)
library(readxl)

# Verify working directory

getwd()

# 2. File availability and sizes -----------------------------

supplementary_files <- tibble(
  file_path = c("data_raw/mta_commuter_rail_stations.csv",
    "data_raw/mta_commuter_rail_branches.kml",
    "data_raw/nyc_outdoor_heat_index.csv",
    "data_raw/nyc_surface_temperature_20230902.geotiff",
    "data_raw/nyc_air_temperature_20230902.tif",
    "data_raw/nyc_air_heat_index_20230902.tif",
    "data_raw/nyc_cool_roof_2020.tif",
    "data_raw/nyc_tree_canopy.tif",
    "data_raw/nyc_nta_environmental_indicators.csv",
    "data_raw/nyc_nta_environmental.gpkg",
    "references/nyc_urban_heat_data_dictionary.xlsx")
) %>%
  mutate(
    file_name = basename(file_path),
    exists = file.exists(file_path),
    size_mb = round(file.size(file_path) / 1024^2, 2),
    github_size_limit = case_when(
      !exists ~ "File missing",
      file.size(file_path) > 100 * 1024^2 ~ "Exceeds limit",
      file.size(file_path) > 50 * 1024^2 ~ "Large file",
      TRUE ~ "Within limit"))

# Review file availability and sizes

supplementary_files %>%
  select(file_name, exists, size_mb, github_size_limit) %>%
  print(n = Inf, width = Inf)

# Count available and missing files

supplementary_files %>%
  count(exists)

# Calculate total supplementary data size

supplementary_files %>%
  summarise(total_files = n(),
    available_files = sum(exists),
    missing_files = sum(!exists),
    total_size_mb = sum(size_mb, na.rm = TRUE))

# Identify files exceeding GitHub's size limit

supplementary_files %>%
  filter(github_size_limit == "Exceeds limit") %>%
  select(file_name, size_mb)

# 3. Commuter rail station validation ------------------------

commuter_rail_raw <- read_csv(
  "data_raw/mta_commuter_rail_stations.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

# Review dataset dimensions and structure

dim(commuter_rail_raw)

names(commuter_rail_raw)

glimpse(commuter_rail_raw)

# Check parsing problems

problems(commuter_rail_raw)

# Check missing values

commuter_rail_raw %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  arrange(desc(missing_values)) %>%
  print(n = Inf)

# Check fully duplicated records

sum(duplicated(commuter_rail_raw))

# Check station counts by railroad

commuter_rail_raw %>%
  count(railroad)

# Check duplicate station identifiers

commuter_rail_raw %>%
  count(railroad, code) %>%
  filter(n > 1)

# Validate geographic coordinates

commuter_rail_raw %>%
  mutate(latitude = as.numeric(latitude),
    longitude = as.numeric(longitude)
  ) %>%
  summarise(
    missing_latitude = sum(is.na(latitude)),
    missing_longitude = sum(is.na(longitude)),
    min_latitude = min(latitude, na.rm = TRUE),
    max_latitude = max(latitude, na.rm = TRUE),
    min_longitude = min(longitude, na.rm = TRUE),
    max_longitude = max(longitude, na.rm = TRUE))

# Review railway branches

commuter_rail_raw %>%
  count(railroad, branch) %>%
  print(n = Inf)

# Review fare zones

commuter_rail_raw %>%
  count(railroad, zone) %>%
  print(n = Inf)

# Review accessibility classifications

commuter_rail_raw %>%
  count(railroad, accessibility) %>%
  print(n = Inf)

# Verify selected southeastern Queens stations

commuter_rail_raw %>%
  filter(
    str_detect(
      station_name,
      regex(
        "Rosedale|Laurelton|Locust Manor|St. Albans",
        ignore_case = TRUE))
  ) %>%
  select(
    railroad,
    code,
    station_name,
    branch,
    latitude,
    longitude,
    zone,
    accessibility
  ) %>%
  print(width = Inf)

# 4. Commuter rail branch validation -------------------------

# Import branch CSV

commuter_branches_raw <- read_csv(
  "data_raw/mta_commuter_rail_branches.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

# Review dataset dimensions and structure

dim(commuter_branches_raw)

names(commuter_branches_raw)

# Check parsing problems and duplicates

problems(commuter_branches_raw)

sum(duplicated(commuter_branches_raw))

# Review railway branches

commuter_branches_raw %>%
  select(object_id, route_name, route_code, branch_code) %>%
  print(n = Inf)

# Convert CSV geometry to spatial features

commuter_branches_csv_sf <- commuter_branches_raw %>%
  st_as_sf(
    wkt = "geometry",
    crs = 4326)

# Review available KML layers

st_layers("data_raw/mta_commuter_rail_branches.kml")

# Import branch KML

commuter_branches_kml <- st_read(
  "data_raw/mta_commuter_rail_branches.kml",
  quiet = TRUE
) %>%
  clean_names()

# Review KML dimensions and attributes

dim(commuter_branches_kml)

names(commuter_branches_kml)

glimpse(commuter_branches_kml)

# Compare coordinate reference systems

st_crs(commuter_branches_csv_sf)

st_crs(commuter_branches_kml)

# Compare geometry types

table(st_geometry_type(commuter_branches_csv_sf))

table(st_geometry_type(commuter_branches_kml))

# Check geometry validity

table(st_is_valid(commuter_branches_csv_sf))

table(st_is_valid(commuter_branches_kml))

# Check empty geometries

sum(st_is_empty(commuter_branches_csv_sf))

sum(st_is_empty(commuter_branches_kml))

# Compare geographic extents

st_bbox(commuter_branches_csv_sf)

st_bbox(commuter_branches_kml)

# Compare spatial datasets

tibble(
  dataset = c("CSV", "KML"),
  features = c(
    nrow(commuter_branches_csv_sf),
    nrow(commuter_branches_kml)),
  valid_geometries = c(
    sum(st_is_valid(commuter_branches_csv_sf), na.rm = TRUE),
    sum(st_is_valid(commuter_branches_kml), na.rm = TRUE)),
  empty_geometries = c(
    sum(st_is_empty(commuter_branches_csv_sf)),
    sum(st_is_empty(commuter_branches_kml))))

# 5. Outdoor heat index validation --------------------------

outdoor_heat_raw <- read_csv(
  "data_raw/nyc_outdoor_heat_index.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

# Review dataset dimensions

dim(outdoor_heat_raw)

# Review column names

names(outdoor_heat_raw)

# Review dataset structure

glimpse(outdoor_heat_raw)

# Review first ten records

outdoor_heat_raw %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# Check parsing problems

problems(outdoor_heat_raw)

# Check missing values

outdoor_heat_raw %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  arrange(desc(missing_values)) %>%
  print(n = Inf)

# Check fully duplicated records

sum(duplicated(outdoor_heat_raw))

# Check unique values by variable

outdoor_heat_raw %>%
  summarise(across(everything(), n_distinct)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "unique_values"
  ) %>%
  print(n = Inf)

# 6. NTA environmental indicators validation ----------------

nta_environmental_raw <- read_csv(
  "data_raw/nyc_nta_environmental_indicators.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

# Review dataset dimensions

dim(nta_environmental_raw)

# Review column names

names(nta_environmental_raw)

# Review dataset structure

glimpse(nta_environmental_raw)

# Check parsing problems

problems(nta_environmental_raw)

# Check fully duplicated records

sum(duplicated(nta_environmental_raw))

# Review geographic identifiers

nta_environmental_raw %>%
  select(matches("nta|boro")) %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# Check missing values

nta_environmental_raw %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    missing_pct = round(
      missing_values / nrow(nta_environmental_raw) * 100,
      2)
  ) %>%
  arrange(desc(missing_values)) %>%
  print(n = Inf)

# Identify temperature variables

names(nta_environmental_raw) %>%
  str_subset("^(st_|at_|ahi_)|temp|mrt")

# Identify environmental coverage variables

names(nta_environmental_raw) %>%
  str_subset("tree|canopy|impervious|permeable|roof|vegetation")

# Identify heat vulnerability variables

names(nta_environmental_raw) %>%
  str_subset("heat|vulnerability|exposure|hvi")

# Review environmental data dictionary sheets

excel_sheets("references/nyc_urban_heat_data_dictionary.xlsx")

# 6A. Environmental data dictionary validation --------------

# Import environmental data dictionary

environmental_dictionary <- read_excel(
  "references/nyc_urban_heat_data_dictionary.xlsx",
  sheet = "Sheet1"
) %>%
  clean_names()

# Review data dictionary

dim(environmental_dictionary)

names(environmental_dictionary)

print(environmental_dictionary,
  n = Inf,
  width = Inf)

# Check duplicate NTA identifiers

nta_environmental_raw %>%
  count(ntacode) %>%
  filter(n > 1)

# Identify unmatched outdoor heat neighborhoods

anti_join(outdoor_heat_raw,
  nta_environmental_raw,
  by = "ntacode"
) %>%
  print(width = Inf)

# Identify unmatched environmental neighborhoods

anti_join(nta_environmental_raw,
  outdoor_heat_raw,
  by = "ntacode"
) %>%
  select(ntacode, ntaname) %>%
  print(width = Inf)

# Compare outdoor heat index values

outdoor_heat_comparison <- outdoor_heat_raw %>%
  transmute(ntacode,
    ntaname,
    standalone_index = as.numeric(
      outdooor_heat_vulnerability_index)
  ) %>%
  inner_join(
    nta_environmental_raw %>%
      transmute(ntacode,
        comprehensive_index = as.numeric(
          outdooor_heat_exposure_index)
      ),
    by = "ntacode"
  ) %>%
  mutate(
    index_difference = round(
      comprehensive_index - standalone_index,
      4)
  )

# Summarize index differences

outdoor_heat_comparison %>%
  summarise(
    matched_neighborhoods = n(),
    identical_scores = sum(index_difference == 0),
    different_scores = sum(index_difference != 0),
    mean_difference = mean(index_difference),
    mean_absolute_difference = mean(
      abs(index_difference)
    ),
    min_difference = min(index_difference),
    max_difference = max(index_difference),
    correlation = cor(
      standalone_index,
      comprehensive_index)
  ) %>%
  print(width = Inf)

# Review largest index differences

outdoor_heat_comparison %>%
  arrange(desc(abs(index_difference))) %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# 7. NTA environmental spatial boundary validation ----------

# Review available GeoPackage layers

st_layers("data_raw/nyc_nta_environmental.gpkg")

# Import environmental spatial dataset

nta_environmental_sf <- st_read(
  "data_raw/nyc_nta_environmental.gpkg",
  quiet = TRUE
) %>%
  clean_names()

# Review spatial dataset dimensions

dim(nta_environmental_sf)

names(nta_environmental_sf)

glimpse(nta_environmental_sf)

# Review coordinate reference system

st_crs(nta_environmental_sf)

# Review geometry types

table(st_geometry_type(nta_environmental_sf))

# Check geometry validity

table(st_is_valid(nta_environmental_sf))

# Check empty geometries

sum(st_is_empty(nta_environmental_sf))

# Review geographic extent

st_bbox(nta_environmental_sf)

# Review geographic identifiers

nta_environmental_sf %>%
  st_drop_geometry() %>%
  select(matches("nta|boro")) %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# Check duplicate NTA identifiers

nta_environmental_sf %>%
  st_drop_geometry() %>%
  count(ntacode) %>%
  filter(n > 1)

# Check CSV records without spatial boundaries

anti_join(
  nta_environmental_raw,
  nta_environmental_sf %>%
    st_drop_geometry(),
  by = "ntacode"
) %>%
  select(ntacode, ntaname) %>%
  print(width = Inf)

# Check spatial boundaries without CSV records

anti_join(
  nta_environmental_sf %>%
    st_drop_geometry(),
  nta_environmental_raw,
  by = "ntacode"
) %>%
  select(ntacode, ntaname) %>%
  print(width = Inf)

# Summarize spatial validation

tibble(
  spatial_features = nrow(nta_environmental_sf),
  csv_records = nrow(nta_environmental_raw),
  unique_spatial_ntas = n_distinct(
    nta_environmental_sf$ntacode
  ),
  valid_geometries = sum(
    st_is_valid(nta_environmental_sf),
    na.rm = TRUE
  ),
  empty_geometries = sum(
    st_is_empty(nta_environmental_sf)
  ),
  matched_ntas = sum(
    nta_environmental_raw$ntacode %in%
      nta_environmental_sf$ntacode
  )
) %>%
  print(width = Inf)

# Preview neighborhood boundaries

plot(
  st_geometry(nta_environmental_sf),
  main = "NYC Environmental NTA Boundaries",
  col = "lightgrey",
  border = "white")

# 7. NTA environmental spatial boundary validation ----------

# Review available GeoPackage layers

st_layers("data_raw/nyc_nta_environmental.gpkg")

# Import environmental spatial dataset

nta_environmental_sf <- st_read(
  "data_raw/nyc_nta_environmental.gpkg",
  quiet = TRUE
) %>%
  clean_names()

# Review spatial dataset dimensions

dim(nta_environmental_sf)

names(nta_environmental_sf)

glimpse(nta_environmental_sf)

# Review coordinate reference system

st_crs(nta_environmental_sf)

# Review geometry types

table(st_geometry_type(nta_environmental_sf))

# Check geometry validity

table(st_is_valid(nta_environmental_sf))

# Check empty geometries

sum(st_is_empty(nta_environmental_sf))

# Review geographic extent

st_bbox(nta_environmental_sf)

# Extract geographic attributes

nta_environmental_attributes <- nta_environmental_sf %>%
  st_drop_geometry() %>%
  as_tibble()

# Review geographic identifiers

nta_environmental_attributes %>%
  select(
    borocode,
    boroname,
    countyfips,
    ntacode,
    ntaname,
    nta_unq_id
  ) %>%
  slice_head(n = 10) %>%
  print(width = Inf)

# Check duplicate NTA identifiers

nta_environmental_attributes %>%
  count(ntacode) %>%
  filter(n > 1)

# Check missing NTA identifiers

sum(is.na(nta_environmental_attributes$ntacode))

# Check CSV records without spatial boundaries

anti_join(
  nta_environmental_raw,
  nta_environmental_attributes,
  by = "ntacode"
) %>%
  select(ntacode, ntaname) %>%
  print(width = Inf)

# Check spatial boundaries without CSV records

anti_join(
  nta_environmental_attributes,
  nta_environmental_raw,
  by = "ntacode"
) %>%
  select(ntacode, ntaname) %>%
  print(width = Inf)

# Review spatial features by borough

nta_environmental_attributes %>%
  count(boroname)

# Summarize spatial validation

tibble(
  spatial_features = nrow(nta_environmental_sf),
  csv_records = nrow(nta_environmental_raw),
  unique_spatial_ntas = n_distinct(
    nta_environmental_sf$ntacode
  ),
  valid_geometries = sum(
    st_is_valid(nta_environmental_sf),
    na.rm = TRUE
  ),
  empty_geometries = sum(
    st_is_empty(nta_environmental_sf)
  ),
  matched_ntas = sum(
    nta_environmental_raw$ntacode %in%
      nta_environmental_sf$ntacode
  ),
  unmatched_spatial_ntas = sum(
    !nta_environmental_sf$ntacode %in%
      nta_environmental_raw$ntacode
  )
) %>%
  print(width = Inf)

# Preview neighborhood boundaries

plot(
  st_geometry(nta_environmental_sf),
  main = "NYC Environmental NTA Boundaries",
  col = "lightgrey",
  border = "white")

# 8. Surface temperature raster validation ------------------

# Import surface temperature raster

surface_temp_raw <- terra::rast("data_raw/nyc_surface_temperature_20230902.geotiff")

# Review raster properties

surface_temp_raw

# Review raster dimensions

dim(surface_temp_raw)

# Review number of raster cells

terra::ncell(surface_temp_raw)

# Review number of layers

terra::nlyr(surface_temp_raw)

# Review layer names

names(surface_temp_raw)

# Review coordinate reference system

terra::crs(surface_temp_raw)

# Review spatial resolution

terra::res(surface_temp_raw)

# Review geographic extent

terra::ext(surface_temp_raw)

# Review raster data type

terra::datatype(surface_temp_raw)

# Review measurement units

terra::units(surface_temp_raw)

# Review missing value flag

terra::NAflag(surface_temp_raw)

# Review raster metadata

terra::metags(surface_temp_raw)

# Calculate descriptive statistics

terra::global(surface_temp_raw,
  fun = c("min", "max", "mean", "sd"),
  na.rm = TRUE)

# Count valid raster cells

surface_valid_cells <- terra::global(
  !is.na(surface_temp_raw),
  fun = "sum",
  na.rm = TRUE)

# Summarize raster completeness

tibble(
  total_cells = terra::ncell(surface_temp_raw),
  valid_cells = surface_valid_cells[1, 1],
  missing_cells = total_cells - valid_cells,
  pct_valid = valid_cells / total_cells * 100,
  pct_missing = missing_cells / total_cells * 100
) %>%
  print(width = Inf)

# Review raster value distribution

surface_temp_sample <- terra::spatSample(
  surface_temp_raw,
  size = 100000,
  method = "regular",
  na.rm = TRUE,
  as.df = TRUE)

summary(surface_temp_sample)

# Preview surface temperature raster

plot(surface_temp_raw,
  main = "NYC Surface Temperature - September 2, 2023",
  col = hcl.colors(100, "Inferno"))

# 9. Air temperature raster validation ----------------------

# Import air temperature raster

air_temp_raw <- terra::rast("data_raw/nyc_air_temperature_20230902.tif")

# Review raster properties

air_temp_raw

dim(air_temp_raw)

terra::ncell(air_temp_raw)

terra::nlyr(air_temp_raw)

names(air_temp_raw)

# Review coordinate reference system

terra::crs(air_temp_raw)

# Review spatial resolution and extent

terra::res(air_temp_raw)

terra::ext(air_temp_raw)

# Review raster data type and units

terra::datatype(air_temp_raw)

terra::units(air_temp_raw)

terra::NAflag(air_temp_raw)

terra::metags(air_temp_raw)

# Calculate descriptive statistics

terra::global(air_temp_raw,
  fun = c("min", "max", "mean", "sd"),
  na.rm = TRUE)

# Count valid raster cells

air_valid_cells <- terra::global(
  !is.na(air_temp_raw),
  fun = "sum",
  na.rm = TRUE)

# Summarize raster completeness

tibble(
  total_cells = terra::ncell(air_temp_raw),
  valid_cells = air_valid_cells[1, 1],
  missing_cells = total_cells - valid_cells,
  pct_valid = valid_cells / total_cells * 100,
  pct_missing = missing_cells / total_cells * 100
) %>%
  print(width = Inf)

# Review raster value distribution

air_temp_sample <- terra::spatSample(
  air_temp_raw,
  size = 100000,
  method = "regular",
  na.rm = TRUE,
  as.df = TRUE)

summary(air_temp_sample)

# Compare surface and air temperature raster geometry

terra::compareGeom(
  surface_temp_raw,
  air_temp_raw,
  lyrs = TRUE,
  crs = TRUE,
  ext = TRUE,
  rowcol = TRUE,
  res = TRUE,
  stopOnError = FALSE,
  messages = TRUE)

# Compare raster properties

tibble(
  dataset = c("Surface temperature", "Air temperature"),
  rows = c(
    nrow(surface_temp_raw),
    nrow(air_temp_raw)
  ),
  columns = c(
    ncol(surface_temp_raw),
    ncol(air_temp_raw)
  ),
  resolution_x = c(
    terra::res(surface_temp_raw)[1],
    terra::res(air_temp_raw)[1]
  ),
  resolution_y = c(
    terra::res(surface_temp_raw)[2],
    terra::res(air_temp_raw)[2]
  ),
  total_cells = c(
    terra::ncell(surface_temp_raw),
    terra::ncell(air_temp_raw)
  )
) %>%
  print(width = Inf)

# Preview air temperature raster

plot(air_temp_raw,
  main = "NYC Air Temperature - September 2, 2023",
  col = hcl.colors(100, "Inferno"))

# 10. Air heat index raster validation ----------------------

# Import air heat index raster

air_heat_index_raw <- terra::rast("data_raw/nyc_air_heat_index_20230902.tif")

# Review raster properties

air_heat_index_raw

dim(air_heat_index_raw)

terra::ncell(air_heat_index_raw)

terra::nlyr(air_heat_index_raw)

names(air_heat_index_raw)

# Review coordinate reference system

terra::crs(air_heat_index_raw)

# Review spatial resolution and extent

terra::res(air_heat_index_raw)

terra::ext(air_heat_index_raw)

# Review raster data type and units

terra::datatype(air_heat_index_raw)

terra::units(air_heat_index_raw)

terra::NAflag(air_heat_index_raw)

terra::metags(air_heat_index_raw)

# Calculate descriptive statistics

terra::global(
  air_heat_index_raw,
  fun = c("min", "max", "mean", "sd"),
  na.rm = TRUE)

# Count valid raster cells

air_heat_index_valid_cells <- terra::global(
  !is.na(air_heat_index_raw),
  fun = "sum",
  na.rm = TRUE)

# Summarize raster completeness

tibble(
  total_cells = terra::ncell(air_heat_index_raw),
  valid_cells = air_heat_index_valid_cells[1, 1],
  missing_cells = total_cells - valid_cells,
  pct_valid = valid_cells / total_cells * 100,
  pct_missing = missing_cells / total_cells * 100
) %>%
  print(width = Inf)

# Review raster value distribution

air_heat_index_sample <- terra::spatSample(
  air_heat_index_raw,
  size = 100000,
  method = "regular",
  na.rm = TRUE,
  as.df = TRUE)

summary(air_heat_index_sample)

# Compare air temperature and air heat index geometry

terra::compareGeom(
  air_temp_raw,
  air_heat_index_raw,
  lyrs = TRUE,
  crs = TRUE,
  ext = TRUE,
  rowcol = TRUE,
  res = TRUE,
  stopOnError = FALSE,
  messages = TRUE)

# Compare surface temperature and air heat index geometry

terra::compareGeom(
  surface_temp_raw,
  air_heat_index_raw,
  lyrs = TRUE,
  crs = TRUE,
  ext = TRUE,
  rowcol = TRUE,
  res = TRUE,
  stopOnError = FALSE,
  messages = TRUE)

# Compare all temperature raster properties

tibble(
  dataset = c(
    "Surface temperature",
    "Air temperature",
    "Air heat index"
  ),
  rows = c(
    nrow(surface_temp_raw),
    nrow(air_temp_raw),
    nrow(air_heat_index_raw)
  ),
  columns = c(
    ncol(surface_temp_raw),
    ncol(air_temp_raw),
    ncol(air_heat_index_raw)
  ),
  resolution_x = c(
    terra::res(surface_temp_raw)[1],
    terra::res(air_temp_raw)[1],
    terra::res(air_heat_index_raw)[1]
  ),
  resolution_y = c(
    terra::res(surface_temp_raw)[2],
    terra::res(air_temp_raw)[2],
    terra::res(air_heat_index_raw)[2]
  ),
  total_cells = c(
    terra::ncell(surface_temp_raw),
    terra::ncell(air_temp_raw),
    terra::ncell(air_heat_index_raw)
  )
) %>%
  print(width = Inf)

# Preview air heat index raster

plot(air_heat_index_raw,
  main = "NYC Air Heat Index - September 2, 2023",
  col = hcl.colors(100, "Inferno"))

# 11. Cool roof raster validation ---------------------------

# Import cool roof raster

cool_roof_raw <- terra::rast("data_raw/nyc_cool_roof_2020.tif")

# Review raster properties

cool_roof_raw

dim(cool_roof_raw)

terra::ncell(cool_roof_raw)

terra::nlyr(cool_roof_raw)

names(cool_roof_raw)

# Review coordinate reference system

terra::crs(cool_roof_raw)

# Review spatial resolution and extent

terra::res(cool_roof_raw)

terra::ext(cool_roof_raw)

# Review raster data type and metadata

terra::datatype(cool_roof_raw)

terra::units(cool_roof_raw)

terra::NAflag(cool_roof_raw)

terra::metags(cool_roof_raw)

# Check categorical classification

terra::is.factor(cool_roof_raw)

levels(cool_roof_raw)

terra::cats(cool_roof_raw)

# Review raster color table

terra::has.colors(cool_roof_raw)

# Calculate descriptive statistics

terra::global(
  cool_roof_raw,
  fun = c("min", "max", "mean", "sd"),
  na.rm = TRUE)

# Count valid raster cells

cool_roof_valid_cells <- terra::global(
  !is.na(cool_roof_raw),
  fun = "sum",
  na.rm = TRUE)

# Summarize raster completeness

tibble(
  layer = names(cool_roof_raw),
  total_cells = terra::ncell(cool_roof_raw),
  valid_cells = cool_roof_valid_cells[, 1],
  missing_cells = total_cells - valid_cells,
  pct_valid = valid_cells / total_cells * 100,
  pct_missing = missing_cells / total_cells * 100
) %>%
  print(width = Inf)

# Sample raster values

cool_roof_sample <- terra::spatSample(
  cool_roof_raw,
  size = 100000,
  method = "regular",
  na.rm = TRUE,
  as.df = TRUE)

summary(cool_roof_sample)

# Review unique sampled values

cool_roof_sample %>%
  summarise(across(everything(), n_distinct))

# Review most frequent sampled values

cool_roof_sample %>%
  as_tibble() %>%
  count(across(everything()), sort = TRUE) %>%
  slice_head(n = 20) %>%
  print(width = Inf)

# Preview cool roof raster

plot(cool_roof_raw,
  main = "NYC Cool Roof Raster - 2020",
  maxcell = 500000)

# 11. Cool roof raster validation ---------------------------

# Import cool roof raster

cool_roof_raw <- terra::rast("data_raw/nyc_cool_roof_2020.tif")

# Review raster properties

cool_roof_raw

terra::res(cool_roof_raw)

terra::datatype(cool_roof_raw)

terra::minmax(cool_roof_raw)

# Optional full-raster calculations

run_full_cool_roof_validation <- FALSE

if (run_full_cool_roof_validation) {
  
  cool_roof_global_stats <- terra::global(
    cool_roof_raw,
    fun = c("min", "max", "mean", "sd"),
    na.rm = TRUE
  )
  
  cool_roof_valid_cells <- terra::global(
    !is.na(cool_roof_raw),
    fun = "sum",
    na.rm = TRUE
  )[[1]][1]
  
} else {
  
  # Previously calculated full-raster results
  
  cool_roof_global_stats <- tibble(
    min = 0,
    max = 1,
    mean = 0.3959308,
    sd = 0.4890497)
  
  cool_roof_valid_cells <- 158430035}

# Summarize raster validation

cool_roof_validation_summary <- tibble(
  total_cells = terra::ncell(cool_roof_raw),
  valid_cells = cool_roof_valid_cells,
  missing_cells = total_cells - valid_cells,
  pct_valid = valid_cells / total_cells * 100,
  pct_missing = missing_cells / total_cells * 100,
  minimum = cool_roof_global_stats$min,
  maximum = cool_roof_global_stats$max,
  mean = cool_roof_global_stats$mean,
  sd = cool_roof_global_stats$sd)

cool_roof_validation_summary %>%
  print(width = Inf)

# Record previously completed sampling results

cool_roof_sample_summary <- tibble(
  sampled_cells = 10100,
  valid_cells = 759,
  missing_cells = 9341,
  value_0 = 471,
  value_1 = 288,
  pct_valid = valid_cells / sampled_cells * 100,
  pct_value_1 = value_1 / valid_cells * 100)

cool_roof_sample_summary %>%
  print(width = Inf)

# 12. Tree canopy raster validation -------------------------

# Import tree canopy raster

tree_canopy_raw <- terra::rast("data_raw/nyc_tree_canopy.tif")

# Review raster properties

tree_canopy_raw

dim(tree_canopy_raw)

terra::ncell(tree_canopy_raw)

terra::nlyr(tree_canopy_raw)

names(tree_canopy_raw)

# Review spatial properties

terra::crs(tree_canopy_raw)

terra::res(tree_canopy_raw)

terra::ext(tree_canopy_raw)

# Review raster metadata

terra::datatype(tree_canopy_raw)

terra::units(tree_canopy_raw)

terra::NAflag(tree_canopy_raw)

terra::metags(tree_canopy_raw)

# Review raster classification

terra::is.factor(tree_canopy_raw)

levels(tree_canopy_raw)

terra::cats(tree_canopy_raw)

terra::has.colors(tree_canopy_raw)

# Review stored minimum and maximum

terra::hasMinMax(tree_canopy_raw)

terra::minmax(tree_canopy_raw)

# Review raster storage

terra::inMemory(tree_canopy_raw)

# Summarize raster properties

tree_canopy_validation_summary <- tibble(
  rows = nrow(tree_canopy_raw),
  columns = ncol(tree_canopy_raw),
  layers = terra::nlyr(tree_canopy_raw),
  total_cells = terra::ncell(tree_canopy_raw),
  total_values = total_cells * layers,
  resolution_x = terra::res(tree_canopy_raw)[1],
  resolution_y = terra::res(tree_canopy_raw)[2],
  file_size_gib = file.size(
    "data_raw/nyc_tree_canopy.tif"
  ) / 1024^3,
  estimated_double_memory_gib =
    total_values * 8 / 1024^3)

tree_canopy_validation_summary %>%
  print(width = Inf)

# 13. Supplementary data validation summary ----------------

# Update supplementary file inventory

supplementary_files <- tibble(
  file_path = c(
    "data_raw/mta_commuter_rail_stations.csv",
    "data_raw/mta_commuter_rail_branches.csv",
    "data_raw/mta_commuter_rail_branches.kml",
    "data_raw/nyc_outdoor_heat_index.csv",
    "data_raw/nyc_surface_temperature_20230902.geotiff",
    "data_raw/nyc_air_temperature_20230902.tif",
    "data_raw/nyc_air_heat_index_20230902.tif",
    "data_raw/nyc_cool_roof_2020.tif",
    "data_raw/nyc_tree_canopy.tif",
    "data_raw/nyc_nta_environmental_indicators.csv",
    "data_raw/nyc_nta_environmental.gpkg",
    "references/nyc_urban_heat_data_dictionary.xlsx"
  )
) %>%
  mutate(
    file_name = basename(file_path),
    exists = file.exists(file_path),
    size_mb = round(
      file.size(file_path) / 1024^2, 2
    ),
    github_size_limit = case_when(
      !exists ~ "File missing",
      file.size(file_path) > 100 * 1024^2 ~
        "Exceeds limit",
      file.size(file_path) > 50 * 1024^2 ~
        "Large file",
      TRUE ~ "Within limit"))

supplementary_files %>%
  print(n = Inf, width = Inf)

# Summarize tabular and vector datasets

supplementary_vector_summary <- tibble(
  dataset = c(
    "Commuter rail stations",
    "Commuter rail branches CSV",
    "Commuter rail branches KML",
    "Outdoor heat index",
    "NTA environmental indicators",
    "NTA environmental boundaries",
    "Environmental data dictionary"
  ),
  records = c(
    nrow(commuter_rail_raw),
    nrow(commuter_branches_raw),
    nrow(commuter_branches_kml),
    nrow(outdoor_heat_raw),
    nrow(nta_environmental_raw),
    nrow(nta_environmental_sf),
    nrow(environmental_dictionary)
  ),
  columns = c(
    ncol(commuter_rail_raw),
    ncol(commuter_branches_raw),
    ncol(commuter_branches_kml),
    ncol(outdoor_heat_raw),
    ncol(nta_environmental_raw),
    ncol(nta_environmental_sf),
    ncol(environmental_dictionary)
  ),
  validation_status = c(
    "Validated - service eligibility pending",
    "Validated",
    "Validated",
    "Validated - index discrepancy",
    "Validated",
    "Validated - one unmatched NTA",
    "Validated"))

supplementary_vector_summary %>%
  print(n = Inf, width = Inf)

# Summarize environmental raster properties

supplementary_raster_summary <- tibble(
  dataset = c(
    "Surface temperature",
    "Air temperature",
    "Air heat index",
    "Cool roof",
    "Tree canopy"
  ),
  raster = list(
    surface_temp_raw,
    air_temp_raw,
    air_heat_index_raw,
    cool_roof_raw,
    tree_canopy_raw
  )
) %>%
  mutate(
    rows = map_dbl(raster, nrow),
    columns = map_dbl(raster, ncol),
    layers = map_dbl(raster, terra::nlyr),
    total_cells = map_dbl(raster, terra::ncell),
    resolution_x = map_dbl(
      raster, ~ terra::res(.x)[1]
    ),
    resolution_y = map_dbl(
      raster, ~ terra::res(.x)[2]
    ),
    data_type = map_chr(
      raster, ~ terra::datatype(.x)[1]
    ),
    crs = c(
      "EPSG:32618",
      "EPSG:3857",
      "EPSG:3857",
      "EPSG:2263",
      "NAD83 New York Long Island US Foot"
    ),
    valid_cells = c(
      3515829,
      3242023,
      3577815,
      158430035,
      NA_real_
    ),
    missing_cells = total_cells - valid_cells,
    pct_valid = valid_cells / total_cells * 100,
    pct_missing = missing_cells / total_cells * 100,
    minimum = c(
      68.47659,
      70.67622,
      54.97295,
      0,
      NA_real_
    ),
    maximum = c(
      133.3786,
      89.44582,
      85.31763,
      1,
      NA_real_
    ),
    mean = c(
      86.56721,
      78.389,
      65.92619,
      0.3959308,
      NA_real_
    ),
    validation_status = c(
      "Validated - units pending",
      "Validated - units and coverage pending",
      "Validated - interpretation pending",
      "Validated - classification pending",
      "Metadata validated only")
  ) %>%
  select(-raster)

supplementary_raster_summary %>%
  print(n = Inf, width = Inf)

# Document validation issues

supplementary_validation_issues <- tribble(
  ~dataset, ~issue, ~planned_action,
  
  "Commuter rail stations",
  "Regular passenger service eligibility unconfirmed",
  "Verify eligible stations before accessibility analysis",
  
  "Commuter rail stations",
  "Station coordinates are not entrance coordinates",
  "Document geographic accessibility limitation",
  
  "Outdoor heat index",
  "Standalone and comprehensive index values differ",
  "Retain separately and avoid interchangeable use",
  
  "NTA environmental boundaries",
  "Older NTA identifiers differ from 2020 NTA identifiers",
  "Use spatial matching",
  
  "NTA environmental boundaries",
  "QN98 Airport has no matching environmental CSV record",
  "Retain geometry with missing environmental attributes",
  
  "Surface temperature",
  "Raster measurement units not embedded",
  "Cross-validate against published NTA temperatures",
  
  "Air temperature",
  "Different grid from surface temperature raster",
  "Extract using native raster projection",
  
  "Air temperature",
  "Missing cells across rectangular raster extent",
  "Assess coverage within census tracts",
  
  "Air heat index",
  "Different extent from air temperature raster",
  "Verify grid alignment before pixel comparison",
  
  "Air heat index",
  "Low values and estimation methodology require review",
  "Cross-validate against published NTA values",
  
  "Cool roof",
  "Binary class meanings and denominator unconfirmed",
  "Prioritize published NTA rooftop percentages",
  
  "Tree canopy",
  "Raster contains over six billion cells",
  "Avoid full-raster processing during validation",
  
  "Tree canopy",
  "Classification and observation year unconfirmed",
  "Verify source documentation before raster extraction",
  
  "Tree canopy",
  "Original file exceeds GitHub file size limit",
  "Exclude raw raster from Git and document source")

supplementary_validation_issues %>%
  print(n = Inf, width = Inf)

# Export supplementary validation results

dir.create("documentation",
  showWarnings = FALSE)

write_csv(
  supplementary_files,
  "documentation/supplementary_file_inventory.csv",
  na = "")

write_csv(
  supplementary_vector_summary,
  "documentation/supplementary_vector_validation.csv",
  na = "")

write_csv(
  supplementary_raster_summary,
  "documentation/supplementary_raster_validation.csv",
  na = "")

write_csv(
  supplementary_validation_issues,
  "documentation/supplementary_validation_issues.csv",
  na = "")

# Verify exported files

supplementary_validation_exports <- tibble(
  file_path = c("documentation/supplementary_file_inventory.csv",
    "documentation/supplementary_vector_validation.csv",
    "documentation/supplementary_raster_validation.csv",
    "documentation/supplementary_validation_issues.csv")
) %>%
  mutate(
    exists = file.exists(file_path),
    size_kb = round(
      file.size(file_path) / 1024, 2))

supplementary_validation_exports %>%
  print(n = Inf, width = Inf)

# Confirm export completion

stopifnot(
  all(supplementary_files$exists),
  all(supplementary_validation_exports$exists))

message("Supplementary data validation completed.")