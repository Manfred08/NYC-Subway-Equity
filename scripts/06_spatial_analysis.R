# NYC Subway Equity
# 06 - Spatial Analysis

# 1. Load packages

library(tidyverse)
library(sf)

# 2. Import spatial datasets

tracts_spatial <- st_read("data_processed/nyc_subway_equity.gpkg",
  layer = "census_tracts_equity")

stations_spatial <- st_read("data_processed/nyc_subway_equity.gpkg",
  layer = "stations_equity")

entrances_spatial <- st_read("data_processed/nyc_subway_equity.gpkg",
  layer = "entrances_equity")

# 3. Inspect spatial datasets

dim(tracts_spatial)
dim(stations_spatial)
dim(entrances_spatial)

st_crs(tracts_spatial)
st_crs(stations_spatial)
st_crs(entrances_spatial)

names(entrances_spatial)

table(st_is_valid(tracts_spatial))
table(st_is_valid(entrances_spatial))



# 4. Inspect entrance classifications

entrances_spatial %>%
  st_drop_geometry() %>%
  count(transit_mode, entry_allowed)

# 5. Filter eligible entrances

entrances_rail <- entrances_spatial %>%
  filter(entry_allowed == "YES",
         transit_mode %in% c("subway", "staten_island_railway"))

entrances_subway <- entrances_rail %>%
  filter(transit_mode == "subway")

entrances_sir <- entrances_rail %>%
  filter(transit_mode == "staten_island_railway")

# 6. Validate entrance datasets

dim(entrances_rail)
dim(entrances_subway)
dim(entrances_sir)

entrances_rail %>%
  st_drop_geometry() %>%
  count(borough, transit_mode)

entrances_rail %>%
  st_drop_geometry() %>%
  summarise(total_entrances = n(),
    station_complexes = n_distinct(complex_id),
    missing_complex_id = sum(is.na(complex_id)),
    missing_latitude = sum(is.na(latitude)),
    missing_longitude = sum(is.na(longitude)))

sum(st_is_empty(entrances_rail))

nrow(entrances_subway) + nrow(entrances_sir) ==
  nrow(entrances_rail)

# 7. Generate representative census tract points

tract_points <- tracts_spatial %>%
  select(geoid) %>%
  st_point_on_surface()

# 8. Validate representative points

dim(tract_points)

st_geometry_type(tract_points) %>%
  table()

st_crs(tract_points)$epsg

sum(st_is_empty(tract_points))

sum(duplicated(tract_points$geoid))

nrow(tract_points) == nrow(tracts_spatial)

all(tract_points$geoid == tracts_spatial$geoid)

points_within_tracts <- st_within(
  tract_points,
  tracts_spatial)

sum(map2_lgl(points_within_tracts,
  seq_len(nrow(tract_points)),
  ~ .y %in% .x))

# 9. Visualize representative census tract points

ggplot() +
  geom_sf(data = tracts_spatial,
    fill = "grey95",
    color = "grey70",
    linewidth = 0.1) +
  geom_sf(data = tract_points,
    color = "#527C91",
    size = 0.4) +
  labs(title = "Representative Census Tract Points",
    subtitle = "2020 census tract boundaries | New York City",
    caption = "Source: NYC census tract boundaries") +
  theme_void()

# 10. Identify nearest rail entrances

nearest_rail_index <- st_nearest_feature(
  tract_points,
  entrances_rail)

nearest_subway_index <- st_nearest_feature(
  tract_points,
  entrances_subway)

# 11. Extract nearest entrance information

nearest_rail <- entrances_rail[nearest_rail_index, ] %>%
  st_drop_geometry() %>%
  transmute(geoid = tract_points$geoid,
    nearest_rail_complex_id = complex_id,
    nearest_rail_station = station_name,
    nearest_rail_complex = complex_name,
    nearest_rail_borough = borough,
    nearest_rail_mode = transit_mode,
    nearest_rail_routes = daytime_routes,
    nearest_rail_latitude = latitude,
    nearest_rail_longitude = longitude)

nearest_subway <- entrances_subway[nearest_subway_index, ] %>%
  st_drop_geometry() %>%
  transmute(geoid = tract_points$geoid,
    nearest_subway_complex_id = complex_id,
    nearest_subway_station = station_name,
    nearest_subway_complex = complex_name,
    nearest_subway_borough = borough,
    nearest_subway_routes = daytime_routes,
    nearest_subway_latitude = latitude,
    nearest_subway_longitude = longitude)

# 12. Validate nearest entrance assignments

length(nearest_rail_index)
length(nearest_subway_index)

sum(is.na(nearest_rail_index))
sum(is.na(nearest_subway_index))

dim(nearest_rail)
dim(nearest_subway)

sum(duplicated(nearest_rail$geoid))
sum(duplicated(nearest_subway$geoid))

nearest_rail %>%
  count(nearest_rail_mode)

nearest_rail %>%
  count(nearest_rail_borough)

nearest_subway %>%
  count(nearest_subway_borough)

nearest_rail %>%
  select(geoid,
    nearest_rail_station,
    nearest_rail_borough,
    nearest_rail_routes
  ) %>%
  head(10)


# 13. Calculate nearest entrance distances

rail_distance <- st_distance(tract_points,
  entrances_rail[nearest_rail_index, ],
  by_element = TRUE)

subway_distance <- st_distance(tract_points,
  entrances_subway[nearest_subway_index, ],
  by_element = TRUE)

# 14. Convert distances and classify proximity

nearest_rail <- nearest_rail %>%
  mutate(nearest_rail_entrance_feet = as.numeric(rail_distance),
    nearest_rail_entrance_miles = as.numeric(
    units::set_units(rail_distance, mi)),
    rail_proximity_category = case_when(
      nearest_rail_entrance_miles <= 0.25 ~ "High proximity",
      nearest_rail_entrance_miles <= 0.50 ~ "Moderate proximity",
      nearest_rail_entrance_miles <= 1.00 ~ "Limited proximity",
      nearest_rail_entrance_miles > 1.00 ~ "Very limited proximity",
      TRUE ~ NA_character_),
    limited_rail_proximity = nearest_rail_entrance_miles > 0.50)

nearest_subway <- nearest_subway %>%
  mutate(
    nearest_subway_entrance_feet = as.numeric(subway_distance),
    nearest_subway_entrance_miles = as.numeric(
      units::set_units(subway_distance, mi)),
    subway_proximity_category = case_when(
      nearest_subway_entrance_miles <= 0.25 ~ "High proximity",
      nearest_subway_entrance_miles <= 0.50 ~ "Moderate proximity",
      nearest_subway_entrance_miles <= 1.00 ~ "Limited proximity",
      nearest_subway_entrance_miles > 1.00 ~ "Very limited proximity",
      TRUE ~ NA_character_),
    limited_subway_proximity = nearest_subway_entrance_miles > 0.50)

# 15. Validate entrance distances

dim(nearest_rail)
dim(nearest_subway)

summary(nearest_rail$nearest_rail_entrance_miles)
summary(nearest_subway$nearest_subway_entrance_miles)

sum(is.na(nearest_rail$nearest_rail_entrance_miles))
sum(is.na(nearest_subway$nearest_subway_entrance_miles))

sum(nearest_rail$nearest_rail_entrance_miles < 0)
sum(nearest_subway$nearest_subway_entrance_miles < 0)

all(nearest_rail$nearest_rail_entrance_miles <=
    nearest_subway$nearest_subway_entrance_miles + 1e-8)

nearest_rail %>%
  count(rail_proximity_category) %>%
  mutate(pct_tracts = 100 * n / sum(n))

nearest_subway %>%
  count(subway_proximity_category) %>%
  mutate(pct_tracts = 100 * n / sum(n))

nearest_rail %>%
  count(limited_rail_proximity) %>%
  mutate(pct_tracts = 100 * n / sum(n))

nearest_subway %>%
  count(limited_subway_proximity) %>%
  mutate(pct_tracts = 100 * n / sum(n))


# 16. Identify entrances within half a mile

half_mile <- units::set_units(0.5, mi)

rail_half_mile_index <- st_is_within_distance(
  tract_points,
  entrances_rail,
  dist = half_mile)

subway_half_mile_index <- st_is_within_distance(
  tract_points,
  entrances_subway,
  dist = half_mile)

# 17. Calculate entrance and station availability

tract_entrance_availability <- tibble(geoid = tract_points$geoid,
  rail_entrances_half_mile = lengths(rail_half_mile_index),
  rail_complexes_half_mile = map_int(rail_half_mile_index,
    ~ n_distinct(entrances_rail$complex_id[.x])),
  subway_entrances_half_mile = lengths(subway_half_mile_index),
  subway_complexes_half_mile = map_int(subway_half_mile_index,
    ~ n_distinct(entrances_subway$complex_id[.x])))

# 18. Validate entrance availability

dim(tract_entrance_availability)

summary(tract_entrance_availability)

sum(duplicated(tract_entrance_availability$geoid))

sum(is.na(tract_entrance_availability))

sum(tract_entrance_availability$rail_entrances_half_mile == 0)

sum(tract_entrance_availability$subway_entrances_half_mile == 0)

all(tract_entrance_availability$rail_entrances_half_mile >=
    tract_entrance_availability$subway_entrances_half_mile)

all(tract_entrance_availability$rail_complexes_half_mile <=
    tract_entrance_availability$rail_entrances_half_mile)

all(tract_entrance_availability$subway_complexes_half_mile <=
    tract_entrance_availability$subway_entrances_half_mile)

all((tract_entrance_availability$rail_entrances_half_mile == 0) ==
    nearest_rail$limited_rail_proximity)

all((tract_entrance_availability$subway_entrances_half_mile == 0) ==
    nearest_subway$limited_subway_proximity)

tract_entrance_availability %>%
  arrange(desc(rail_entrances_half_mile)) %>%
  head(10)


# 19. Generate half-mile entrance buffers

rail_buffers <- entrances_rail %>%
  st_geometry() %>%
  st_buffer(dist = half_mile)

subway_buffers <- entrances_subway %>%
  st_geometry() %>%
  st_buffer(dist = half_mile)

rail_coverage <- st_union(rail_buffers)

subway_coverage <- st_union(subway_buffers)


# 20. Calculate census tract areas

tract_areas <- tracts_spatial %>%
  select(geoid) %>%
  mutate(tract_area_sqft = as.numeric(st_area(.)))

# 21. Calculate geographic coverage

rail_covered_areas <- st_intersection(
  tract_areas,
  rail_coverage
) %>%
  mutate(rail_covered_area_sqft = as.numeric(st_area(.))
  ) %>%
  st_drop_geometry() %>%
  group_by(geoid) %>%
  summarise(rail_covered_area_sqft = sum(rail_covered_area_sqft),
    .groups = "drop"
  )

subway_covered_areas <- st_intersection(
  tract_areas,
  subway_coverage
) %>%
  mutate(subway_covered_area_sqft = as.numeric(st_area(.))
  ) %>%
  st_drop_geometry() %>%
  group_by(geoid) %>%
  summarise(
    subway_covered_area_sqft = sum(subway_covered_area_sqft),
    .groups = "drop")

tract_geographic_coverage <- tract_areas %>%
  st_drop_geometry() %>%
  left_join(rail_covered_areas, by = "geoid") %>%
  left_join(subway_covered_areas, by = "geoid") %>%
  mutate(rail_covered_area_sqft = replace_na(
      rail_covered_area_sqft, 0
    ),
    subway_covered_area_sqft = replace_na(
      subway_covered_area_sqft, 0
    ),
    rail_coverage_pct = if_else(
      tract_area_sqft > 0,
      100 * rail_covered_area_sqft / tract_area_sqft,
      NA_real_
    ),
    subway_coverage_pct = if_else(
      tract_area_sqft > 0,
      100 * subway_covered_area_sqft / tract_area_sqft,
      NA_real_))

# 22. Validate geographic coverage

dim(tract_geographic_coverage)

sum(duplicated(tract_geographic_coverage$geoid))

sum(tract_geographic_coverage$tract_area_sqft <= 0)

summary(tract_geographic_coverage$rail_coverage_pct)

summary(tract_geographic_coverage$subway_coverage_pct)

sum(is.na(tract_geographic_coverage$rail_coverage_pct))

sum(is.na(tract_geographic_coverage$subway_coverage_pct))

all(tract_geographic_coverage$rail_coverage_pct >= 0 &
    tract_geographic_coverage$rail_coverage_pct <= 100 + 1e-6)

all(tract_geographic_coverage$subway_coverage_pct >= 0 &
    tract_geographic_coverage$subway_coverage_pct <= 100 + 1e-6)

all(tract_geographic_coverage$rail_coverage_pct + 1e-6 >=
    tract_geographic_coverage$subway_coverage_pct)

geographic_coverage_summary <- tract_geographic_coverage %>%
  as_tibble() %>%
  summarise(
    mean_rail_coverage = mean(rail_coverage_pct),
    median_rail_coverage = median(rail_coverage_pct),
    mean_subway_coverage = mean(subway_coverage_pct),
    median_subway_coverage = median(subway_coverage_pct),
    citywide_rail_area_coverage =
      100 * sum(rail_covered_area_sqft) / sum(tract_area_sqft),
    citywide_subway_area_coverage =
      100 * sum(subway_covered_area_sqft) / sum(tract_area_sqft))

glimpse(geographic_coverage_summary)


# 23. Extract nearest rail service indicators

nearest_rail_service <- entrances_rail[nearest_rail_index, ] %>%
  st_drop_geometry() %>%
  transmute(
    geoid = tract_points$geoid,
    nearest_rail_departures_am = departures_per_hour_am,
    nearest_rail_departures_midday = departures_per_hour_midday,
    nearest_rail_departures_pm = departures_per_hour_pm,
    nearest_rail_avg_frequency = avg_selected_frequency,
    nearest_rail_peak_frequency = avg_peak_frequency,
    nearest_rail_midday_peak_ratio = midday_peak_ratio,
    nearest_rail_midday_reduction_pct = midday_service_reduction_pct,
    nearest_rail_avg_weekday_ridership = avg_weekday_ridership)

# 24. Extract nearest subway service indicators

nearest_subway_service <- entrances_subway[nearest_subway_index, ] %>%
  st_drop_geometry() %>%
  transmute(
    geoid = tract_points$geoid,
    nearest_subway_departures_am = departures_per_hour_am,
    nearest_subway_departures_midday = departures_per_hour_midday,
    nearest_subway_departures_pm = departures_per_hour_pm,
    nearest_subway_avg_frequency = avg_selected_frequency,
    nearest_subway_peak_frequency = avg_peak_frequency,
    nearest_subway_midday_peak_ratio = midday_peak_ratio,
    nearest_subway_midday_reduction_pct = midday_service_reduction_pct,
    nearest_subway_avg_weekday_ridership = avg_weekday_ridership)

# 25. Validate nearest station service indicators

dim(nearest_rail_service)

dim(nearest_subway_service)

sum(duplicated(nearest_rail_service$geoid))

sum(duplicated(nearest_subway_service$geoid))

all(nearest_rail_service$geoid == nearest_rail$geoid)

all(nearest_subway_service$geoid == nearest_subway$geoid)

nearest_rail_service %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  glimpse()

nearest_subway_service %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  glimpse()

summary(nearest_rail_service$nearest_rail_avg_frequency)

summary(nearest_subway_service$nearest_subway_avg_frequency)

summary(nearest_rail_service$nearest_rail_midday_reduction_pct)

summary(nearest_rail_service$nearest_rail_avg_weekday_ridership)

nearest_rail %>%
  select(geoid, nearest_rail_mode) %>%
  left_join(nearest_rail_service, by = "geoid") %>%
  group_by(nearest_rail_mode) %>%
  summarise(
    n_tracts = n(),
    missing_frequency = sum(is.na(nearest_rail_avg_frequency)),
    missing_ridership = sum(is.na(nearest_rail_avg_weekday_ridership)),
    mean_frequency = mean(nearest_rail_avg_frequency, na.rm = TRUE),
    median_frequency = median(nearest_rail_avg_frequency, na.rm = TRUE),
    mean_ridership = mean(nearest_rail_avg_weekday_ridership, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  glimpse()

nearest_rail %>%
  select(
    geoid,
    nearest_rail_station,
    nearest_rail_mode,
    nearest_rail_entrance_miles
  ) %>%
  left_join(nearest_rail_service, by = "geoid") %>%
  as_tibble() %>%
  head(10) %>%
  print(width = Inf)


# 26. Import cumulative disadvantage indicators

cumulative_indicators <- read_csv(
  "data_processed/nyc_tract_cumulative_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()
  ),
  guess_max = 2325)

dim(cumulative_indicators)

sum(duplicated(cumulative_indicators$geoid))

problems(cumulative_indicators)

# 27. Integrate spatial indicators

tract_spatial_indicators <- nearest_rail %>%
  as_tibble() %>%
  left_join(nearest_subway, by = "geoid") %>%
  left_join(tract_entrance_availability, by = "geoid") %>%
  left_join(tract_geographic_coverage, by = "geoid") %>%
  left_join(nearest_rail_service, by = "geoid") %>%
  left_join(nearest_subway_service, by = "geoid")

dim(tract_spatial_indicators)

sum(duplicated(tract_spatial_indicators$geoid))

anti_join(
  cumulative_indicators,
  tract_spatial_indicators,
  by = "geoid"
) %>%
  nrow()

anti_join(
  tract_spatial_indicators,
  cumulative_indicators,
  by = "geoid"
) %>%
  nrow()

# 28. Integrate cumulative disadvantage dimensions

tracts_final <- cumulative_indicators %>%
  left_join(tract_spatial_indicators, by = "geoid") %>%
  mutate(environmental_disadvantage =
      high_heat_vulnerability_analysis,
    geographic_disadvantage =
      limited_rail_proximity,
    geographic_disadvantage_subway =
      limited_subway_proximity,
    financial_disadvantage_solo =
      financial_deficit_solo,
    financial_disadvantage_shared =
      financial_deficit_shared)

# 29. Calculate cumulative disadvantage scores

tracts_final <- tracts_final %>%
  mutate(cumulative_disadvantage_score =
      as.integer(environmental_disadvantage) +
      as.integer(geographic_disadvantage) +
      as.integer(financial_disadvantage_solo),
    
    cumulative_disadvantage_shared =
      as.integer(environmental_disadvantage) +
      as.integer(geographic_disadvantage) +
      as.integer(financial_disadvantage_shared),
    
    cumulative_disadvantage_subway_solo =
      as.integer(environmental_disadvantage) +
      as.integer(geographic_disadvantage_subway) +
      as.integer(financial_disadvantage_solo),
    
    cumulative_disadvantage_subway_shared =
      as.integer(environmental_disadvantage) +
      as.integer(geographic_disadvantage_subway) +
      as.integer(financial_disadvantage_shared),
    
    cumulative_disadvantage_category = case_when(
      cumulative_disadvantage_score == 0 ~
        "No identified disadvantages",
      cumulative_disadvantage_score == 1 ~
        "One disadvantage",
      cumulative_disadvantage_score == 2 ~
        "Two overlapping disadvantages",
      cumulative_disadvantage_score == 3 ~
        "Three overlapping disadvantages",
      TRUE ~ "Insufficient data"))

# 30. Inspect cumulative disadvantage results

dim(tracts_final)

sum(duplicated(tracts_final$geoid))

tracts_final %>%
  count(environmental_disadvantage)

tracts_final %>%
  count(geographic_disadvantage)

tracts_final %>%
  count(financial_disadvantage_solo)

tracts_final %>%
  count(financial_disadvantage_shared)

tracts_final %>%
  count(cumulative_disadvantage_score,
    cumulative_disadvantage_category
  ) %>%
  mutate(pct_tracts = 100 * n / sum(n))

tracts_final %>%
  filter(!is.na(cumulative_disadvantage_score)) %>%
  count(cumulative_disadvantage_score) %>%
  mutate(pct_complete_tracts = 100 * n / sum(n))

tracts_final %>%
  filter(!is.na(cumulative_disadvantage_score)) %>%
  count(environmental_disadvantage,
    geographic_disadvantage,
    financial_disadvantage_solo
  ) %>%
  mutate(pct_complete_tracts = 100 * n / sum(n)) %>%
  print(n = Inf, width = Inf)

tracts_final %>%
  summarise(
    total_tracts = n(),
    complete_tracts =
      sum(!is.na(cumulative_disadvantage_score)),
    incomplete_tracts =
      sum(is.na(cumulative_disadvantage_score)),
    population_total =
      sum(population, na.rm = TRUE),
    population_complete =
      sum(population[!is.na(cumulative_disadvantage_score)],
        na.rm = TRUE
      ),
    population_incomplete =
      sum(population[is.na(cumulative_disadvantage_score)],
        na.rm = TRUE)
  ) %>%
  glimpse()


# 31. Validate final cumulative disadvantage scores

score_columns <- c(
  "cumulative_disadvantage_score",
  "cumulative_disadvantage_shared",
  "cumulative_disadvantage_subway_solo",
  "cumulative_disadvantage_subway_shared")

tracts_final %>%
  summarise(
    across(
      all_of(score_columns),
      ~ all(is.na(.x) | .x %in% 0:3))
  ) %>%
  glimpse()

tracts_final %>%
  summarise(
    across(
      all_of(score_columns),
      ~ sum(!is.na(.x)))
  ) %>%
  glimpse()

all(tracts_final$cumulative_disadvantage_shared <=
    tracts_final$cumulative_disadvantage_score,
  na.rm = TRUE)

all(tracts_final$cumulative_disadvantage_subway_solo >=
    tracts_final$cumulative_disadvantage_score,
  na.rm = TRUE)

all(tracts_final$cumulative_disadvantage_subway_shared <=
    tracts_final$cumulative_disadvantage_subway_solo,
  na.rm = TRUE)

# 32. Summarise disadvantage by borough

borough_lookup <- tracts_spatial %>%
  st_drop_geometry() %>%
  select(geoid, boroname)

borough_disadvantage_summary <- tracts_final %>%
  select(
    geoid,
    population,
    cumulative_disadvantage_score
  ) %>%
  left_join(borough_lookup, by = "geoid") %>%
  group_by(boroname) %>%
  summarise(
    total_tracts = n(),
    complete_tracts =
      sum(!is.na(cumulative_disadvantage_score)),
    incomplete_tracts =
      sum(is.na(cumulative_disadvantage_score)),
    score_0 =
      sum(cumulative_disadvantage_score == 0, na.rm = TRUE),
    score_1 =
      sum(cumulative_disadvantage_score == 1, na.rm = TRUE),
    score_2 =
      sum(cumulative_disadvantage_score == 2, na.rm = TRUE),
    score_3 =
      sum(cumulative_disadvantage_score == 3, na.rm = TRUE),
    pct_two_or_more =
      100 * (score_2 + score_3) / complete_tracts,
    pct_three =
      100 * score_3 / complete_tracts,
    mean_score =
      mean(cumulative_disadvantage_score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(pct_three))

borough_disadvantage_summary %>%
  print(width = Inf)

# 33. Summarise population by disadvantage score

population_disadvantage_summary <- tracts_final %>%
  group_by(
    cumulative_disadvantage_score,
    cumulative_disadvantage_category
  ) %>%
  summarise(
    n_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct_tracts = 100 * n_tracts / sum(n_tracts),
    pct_city_population = 100 * population / sum(population))

population_disadvantage_summary %>%
  print(width = Inf)

population_disadvantage_summary %>%
  filter(!is.na(cumulative_disadvantage_score)) %>%
  mutate(
    pct_complete_population =
      100 * population / sum(population)
  ) %>%
  print(width = Inf)

# 34. Compare sensitivity scenarios

disadvantage_sensitivity_long <- tracts_final %>%
  select(
    geoid,
    population,
    all_of(score_columns)
  ) %>%
  pivot_longer(
    cols = all_of(score_columns),
    names_to = "scenario",
    values_to = "score"
  ) %>%
  mutate(
    scenario = recode(
      scenario,
      cumulative_disadvantage_score =
        "Combined rail - solo housing",
      cumulative_disadvantage_shared =
        "Combined rail - shared housing",
      cumulative_disadvantage_subway_solo =
        "Subway only - solo housing",
      cumulative_disadvantage_subway_shared =
        "Subway only - shared housing"))

disadvantage_sensitivity_summary <-
  disadvantage_sensitivity_long %>%
  group_by(scenario) %>%
  summarise(
    total_tracts = n(),
    complete_tracts = sum(!is.na(score)),
    incomplete_tracts = sum(is.na(score)),
    score_0 = sum(score == 0, na.rm = TRUE),
    score_1 = sum(score == 1, na.rm = TRUE),
    score_2 = sum(score == 2, na.rm = TRUE),
    score_3 = sum(score == 3, na.rm = TRUE),
    pct_at_least_one =
      100 * (score_1 + score_2 + score_3) / complete_tracts,
    pct_two_or_more =
      100 * (score_2 + score_3) / complete_tracts,
    pct_three =
      100 * score_3 / complete_tracts,
    mean_score = mean(score, na.rm = TRUE),
    population_score_3 =
      sum(population[which(score == 3)], na.rm = TRUE),
    .groups = "drop")

disadvantage_sensitivity_summary %>%
  print(width = Inf)

# 35. Compare all and populated census tracts

tract_population_summary <- tracts_final %>%
  mutate(population_status = case_when(
      population > 0 ~ "Populated",
      population == 0 ~ "Unpopulated",
      TRUE ~ "Unknown"
    )
  ) %>%
  group_by(population_status) %>%
  summarise(
    total_tracts = n(),
    complete_tracts =
      sum(!is.na(cumulative_disadvantage_score)),
    incomplete_tracts =
      sum(is.na(cumulative_disadvantage_score)),
    limited_rail_tracts =
      sum(limited_rail_proximity, na.rm = TRUE),
    pct_limited_rail =
      100 * limited_rail_tracts / total_tracts,
    .groups = "drop")

tract_population_summary %>%
  print(width = Inf)

populated_disadvantage_summary <- tracts_final %>%
  filter(population > 0) %>%
  count(cumulative_disadvantage_score,
    cumulative_disadvantage_category
  ) %>%
  mutate(pct_populated_tracts = 100 * n / sum(n))

populated_disadvantage_summary %>%
  print(width = Inf)


# 36. Create final spatial dataset

tracts_final_spatial <- tracts_spatial %>%
  select(geoid) %>%
  left_join(tracts_final, by = "geoid")

dim(tracts_final_spatial)

st_crs(tracts_final_spatial)$epsg

sum(!st_is_valid(tracts_final_spatial))

sum(st_is_empty(tracts_final_spatial))

sum(duplicated(tracts_final_spatial$geoid))

# 37. Export final analytical datasets

write_csv(tract_spatial_indicators,
  "data_processed/nyc_tract_spatial_indicators.csv",
  na = "")

write_csv(tracts_final,
  "data_processed/nyc_tract_final_indicators.csv",
  na = "")

# 38. Export analytical summaries

write_csv(borough_disadvantage_summary,
  "data_processed/nyc_borough_disadvantage_summary.csv",
  na = "")

write_csv(population_disadvantage_summary,
  "data_processed/nyc_population_disadvantage_summary.csv",
  na = "")

write_csv(disadvantage_sensitivity_summary,
  "data_processed/nyc_disadvantage_sensitivity_summary.csv",
  na = "")

write_csv(geographic_coverage_summary,
  "data_processed/nyc_geographic_coverage_summary.csv",
  na = "")

write_csv(tract_population_summary,
  "data_processed/nyc_tract_population_summary.csv",
  na = "")

write_csv(populated_disadvantage_summary,
  "data_processed/nyc_populated_disadvantage_summary.csv",
  na = "")

# 39. Export final GeoPackage

final_gpkg <- "data_processed/nyc_subway_equity_final.gpkg"

st_write(
  tracts_final_spatial,
  final_gpkg,
  layer = "census_tracts_final",
  delete_layer = TRUE)

st_write(
  entrances_rail,
  final_gpkg,
  layer = "rail_entrances",
  delete_layer = TRUE)

st_write(
  stations_spatial,
  final_gpkg,
  layer = "rail_stations",
  delete_layer = TRUE)

st_write(
  tract_points,
  final_gpkg,
  layer = "tract_representative_points",
  delete_layer = TRUE)

st_write(
  st_sf(
    coverage_type = "Combined rail",
    geometry = rail_coverage
  ),
  final_gpkg,
  layer = "rail_half_mile_coverage",
  delete_layer = TRUE)

st_write(
  st_sf(
    coverage_type = "Subway only",
    geometry = subway_coverage
  ),
  final_gpkg,
  layer = "subway_half_mile_coverage",
  delete_layer = TRUE)

# 40. Validate exported datasets

final_csv_check <- read_csv(
  "data_processed/nyc_tract_final_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()
  ),
  guess_max = 2325)

final_spatial_check <- st_read(
  final_gpkg,
  layer = "census_tracts_final",
  quiet = TRUE)

dim(final_csv_check)

dim(final_spatial_check)

problems(final_csv_check)

sum(duplicated(final_csv_check$geoid))

sum(duplicated(final_spatial_check$geoid))

st_crs(final_spatial_check)$epsg

sum(!st_is_valid(final_spatial_check))

all.equal(final_csv_check$cumulative_disadvantage_score,
  tracts_final$cumulative_disadvantage_score)

all.equal(final_spatial_check$cumulative_disadvantage_score,
  tracts_final_spatial$cumulative_disadvantage_score)

sum(final_csv_check$population, na.rm = TRUE)

final_csv_check %>%
  count(cumulative_disadvantage_score)

st_layers(final_gpkg)

list.files("data_processed",
  pattern = "final|disadvantage|spatial_indicators|coverage_summary|tract_population_summary")
