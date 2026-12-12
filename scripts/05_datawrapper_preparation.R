# ============================================================
# Mind the Gap: Mapping Cumulative Urban Disadvantage
# in New York City
#
# Author: Manfred Yuen
# NYU Wagner | URPL 1620
# Fall 2026
#
# 05_datawrapper_preparation.R
# ============================================================


# 1. Load packages --------------------------------------------

library(tidyverse)
library(sf)


# 2. Import census tract boundaries ---------------------------

tracts_datawrapper <- st_read(
  "data_raw/nyc_census_tracts_2020.geojson",
  quiet = TRUE
) %>%
  st_drop_geometry()


# 3. Prepare Datawrapper identifiers --------------------------

datawrapper_lookup <- tracts_datawrapper %>%
  select(geoid, boroname, ctlabel, ntaname) %>%
  mutate(geoid = as.character(geoid),
    datawrapper_id = str_sub(geoid, 3, 11)
  ) %>%
  select(datawrapper_id, everything()) %>%
  arrange(datawrapper_id)


# 4. Verify geographic identifiers ----------------------------

dim(datawrapper_lookup)

head(datawrapper_lookup, 10)

n_distinct(datawrapper_lookup$datawrapper_id)

sum(duplicated(datawrapper_lookup$datawrapper_id))

table(str_length(datawrapper_lookup$datawrapper_id))

table(datawrapper_lookup$boroname)

# 5. Import cumulative analytical indicators ------------------

cumulative_indicators <- read_csv(
  "data_processed/nyc_tract_cumulative_indicators.csv",
  col_types = cols(geoid = col_character(),
    .default = col_guess()),
  guess_max = 2325)

# 6. Verify cumulative analytical indicators ------------------

dim(cumulative_indicators)

names(cumulative_indicators)

n_distinct(cumulative_indicators$geoid)

sum(duplicated(cumulative_indicators$geoid))

sum(is.na(cumulative_indicators$geoid))

problems(cumulative_indicators)


# 7. Verify geographic compatibility --------------------------

unmatched_datawrapper <- datawrapper_lookup %>%
  anti_join(cumulative_indicators, by = "geoid")

unmatched_cumulative <- cumulative_indicators %>%
  anti_join(datawrapper_lookup, by = "geoid")

nrow(unmatched_datawrapper)

nrow(unmatched_cumulative)

# 8. Construct interactive Datawrapper dataset ----------------

datawrapper_indicators <- cumulative_indicators %>%
  transmute(
    
    # Geographic identifiers
    
    datawrapper_id = str_sub(geoid, 3, 11),
    geoid,
    borough = boroname,
    census_tract = ctlabel,
    neighborhood = ntaname,
    
    # Population and socioeconomic profile
    
    population,
    households,
    population_density_sqmi,
    median_household_income = median_income,
    median_household_income_moe = median_incomeM,
    median_personal_earnings = median_earnings,
    median_personal_earnings_moe = median_earningsM,
    income_group,
    earnings_group,
    pct_no_vehicle,
    
    # Racial and ethnic demographics
    
    pct_white_nh,
    pct_black_nh,
    pct_native_american_nh,
    pct_asian_nh,
    pct_pacific_islander_nh,
    pct_other_race_nh,
    pct_multiracial_nh,
    pct_hispanic,
    
    # Monthly earnings and taxation
    
    monthly_gross_earnings = monthly_personal_earnings,
    monthly_federal_tax = federal_income_tax / 12,
    monthly_state_tax = nys_income_tax / 12,
    monthly_city_tax = nyc_income_tax / 12,
    monthly_payroll_tax = payroll_tax / 12,
    monthly_total_tax = monthly_tax,
    monthly_after_tax_earnings = monthly_net_earnings,
    effective_tax_rate_pct,
    
    # Monthly essential expenditures
    
    median_gross_rent,
    monthly_housing_solo,
    monthly_housing_shared,
    monthly_food,
    monthly_healthcare,
    monthly_technology,
    monthly_miscellaneous_solo,
    monthly_miscellaneous_shared,
    monthly_subway_fare,
    monthly_essential_total_solo,
    monthly_essential_total_shared,
    
    # Financial affordability
    
    monthly_balance_solo =
      monthly_residual_after_transit_solo,
    
    monthly_balance_shared =
      monthly_residual_after_transit_shared,
    
    monthly_balance_before_transit_solo =
      monthly_residual_before_transit_solo,
    
    monthly_balance_before_transit_shared =
      monthly_residual_before_transit_shared,
    
    budget_status_solo,
    budget_status_shared,
    financial_deficit_solo,
    financial_deficit_shared,
    
    # Subway fare burden
    
    household_fare_burden_pct = fare_burden_pct,
    
    gross_personal_fare_burden_pct =
      individual_fare_burden_pct,
    
    after_tax_fare_burden_pct,
    residual_fare_burden_solo_pct,
    residual_fare_burden_shared_pct,
    
    # Transportation and commuting
    
    pct_public_transit,
    pct_subway,
    pct_bus,
    pct_commuter_rail,
    pct_work_from_home,
    pct_long_transit,
    pct_long_urban_rail,
    
    # Environmental vulnerability
    
    zcta5 = str_pad(as.character(zcta5),
      width = 5,
      pad = "0"),
    
    hvi_score,
    hvi_overlap_pct = overlap_pct,
    hvi_assignment_reliable,
    high_heat_vulnerability_analysis,
    
    # Data eligibility and limitations
    
    affordability_eligible,
    rent_upper_censored,
    nys_recapture_flag
    
  ) %>%
  mutate(hvi_category = case_when(
      !hvi_assignment_reliable ~ NA_character_,
      hvi_score == 1 ~ "Lowest",
      hvi_score == 2 ~ "Low",
      hvi_score == 3 ~ "Moderate",
      hvi_score == 4 ~ "High",
      hvi_score == 5 ~ "Highest",
      TRUE ~ NA_character_)
    
  ) %>%
  arrange(datawrapper_id)

# 9. Verify interactive Datawrapper dataset -------------------

dim(datawrapper_indicators)

names(datawrapper_indicators)

head(datawrapper_indicators, 5)

n_distinct(datawrapper_indicators$datawrapper_id)

sum(duplicated(datawrapper_indicators$datawrapper_id))

sum(datawrapper_indicators$population, na.rm = TRUE)

sum(datawrapper_indicators$households, na.rm = TRUE)

table(datawrapper_indicators$hvi_category,
      useNA = "ifany")

table(datawrapper_indicators$financial_deficit_solo,
      useNA = "ifany")

table(datawrapper_indicators$financial_deficit_shared,
      useNA = "ifany")

table(datawrapper_indicators$affordability_eligible,
      useNA = "ifany")

# 10. Prepare preliminary disadvantage classification --------

datawrapper_indicators <- datawrapper_indicators %>%
  mutate(
    
    # Count environmental and financial disadvantages
    
    preliminary_disadvantage_score = if_else(
      !is.na(high_heat_vulnerability_analysis) &
        !is.na(financial_deficit_solo),
      
      as.integer(high_heat_vulnerability_analysis) +
        as.integer(financial_deficit_solo),
      
      NA_integer_),
    
    # Define preliminary map categories
    
    preliminary_disadvantage_category = case_when(
      preliminary_disadvantage_score == 0 ~
        "Neither disadvantage",
      
      preliminary_disadvantage_score == 1 ~
        "One disadvantage",
      
      preliminary_disadvantage_score == 2 ~
        "Both disadvantages",
      
      TRUE ~ "Insufficient data"),
    
    # Prepare fields for subsequent spatial analysis
    
    nearest_subway_entrance_miles = NA_real_,
    
    limited_subway_proximity = NA,
    
    cumulative_disadvantage_score = NA_integer_,
    
    cumulative_disadvantage_category = NA_character_)


# 11. Verify preliminary disadvantage classification --------

dim(datawrapper_indicators)

table(datawrapper_indicators$preliminary_disadvantage_score,
  useNA = "ifany")

table(datawrapper_indicators$preliminary_disadvantage_category)

datawrapper_indicators %>%
  count(preliminary_disadvantage_category) %>%
  mutate(percentage = n / sum(n) * 100)


# 12. Export preliminary Datawrapper dataset -----------------

write_csv(datawrapper_indicators,
  "data_processed/nyc_datawrapper_indicators.csv",
  na = "")

# Reimport exported dataset

datawrapper_export_check <- read_csv(
  "data_processed/nyc_datawrapper_indicators.csv",
  col_types = cols(
    datawrapper_id = col_character(),
    geoid = col_character(),
    zcta5 = col_character(),
    .default = col_guess()),
  guess_max = 2325)

# Verify exported dataset

file.exists("data_processed/nyc_datawrapper_indicators.csv")

dim(datawrapper_export_check)

identical(datawrapper_indicators$datawrapper_id,
  datawrapper_export_check$datawrapper_id)

sum(duplicated(datawrapper_export_check$datawrapper_id))

table(str_length(datawrapper_export_check$datawrapper_id))

problems(datawrapper_export_check)


# 13. Import final analytical indicators

final_indicators <- read_csv(
  "data_processed/nyc_tract_final_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()
  ),
  guess_max = 2325)

dim(final_indicators)

sum(duplicated(final_indicators$geoid))

problems(final_indicators)

# 14. Select final spatial and disadvantage indicators

datawrapper_spatial <- final_indicators %>%
  select(
    geoid,
    starts_with("nearest_rail_"),
    starts_with("nearest_subway_"),
    rail_proximity_category,
    subway_proximity_category,
    limited_rail_proximity,
    limited_subway_proximity,
    rail_entrances_half_mile,
    rail_complexes_half_mile,
    subway_entrances_half_mile,
    subway_complexes_half_mile,
    rail_coverage_pct,
    subway_coverage_pct,
    environmental_disadvantage,
    geographic_disadvantage,
    geographic_disadvantage_subway,
    financial_disadvantage_solo,
    financial_disadvantage_shared,
    cumulative_disadvantage_score,
    cumulative_disadvantage_category,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_subway_solo,
    cumulative_disadvantage_subway_shared)

# 15. Integrate final Datawrapper indicators

datawrapper_final <- datawrapper_indicators %>%
  select(
    -any_of(
      setdiff(
        names(datawrapper_spatial),
        "geoid"))
  ) %>%
  left_join(datawrapper_spatial, by = "geoid") %>%
  arrange(datawrapper_id)

# 16. Validate final Datawrapper dataset

dim(datawrapper_final)

sum(duplicated(datawrapper_final$datawrapper_id))

sum(duplicated(datawrapper_final$geoid))

all(nchar(datawrapper_final$datawrapper_id) == 9)

anti_join(
  datawrapper_indicators,
  datawrapper_spatial,
  by = "geoid"
) %>%
  nrow()

anti_join(
  datawrapper_spatial,
  datawrapper_indicators,
  by = "geoid"
) %>%
  nrow()

sum(is.na(
  datawrapper_final$nearest_rail_entrance_miles
))

sum(is.na(
  datawrapper_final$nearest_subway_entrance_miles
))

sum(datawrapper_final$population, na.rm = TRUE)

datawrapper_final %>%
  count(cumulative_disadvantage_score,
    cumulative_disadvantage_category)

datawrapper_final %>%
  select(
    datawrapper_id,
    borough,
    census_tract,
    nearest_rail_station,
    nearest_rail_entrance_miles,
    rail_entrances_half_mile,
    rail_coverage_pct,
    nearest_rail_avg_frequency,
    cumulative_disadvantage_score
  ) %>%
  as_tibble() %>%
  head(10) %>%
  print(width = Inf)

# 17. Prepare final display labels

tract_display_labels <- st_read(
  "data_raw/nyc_census_tracts_2020.geojson",
  quiet = TRUE
) %>%
  st_drop_geometry() %>%
  transmute(
    geoid = as.character(geoid),
    census_tract = as.character(ctlabel))

datawrapper_final <- datawrapper_final %>%
  select(-census_tract) %>%
  left_join(tract_display_labels, by = "geoid") %>%
  relocate(census_tract, .after = borough) %>%
  mutate(
    nearest_rail_mode_label = case_when(
      nearest_rail_mode == "subway" ~ "NYC Subway",
      nearest_rail_mode == "staten_island_railway" ~
        "Staten Island Railway",
      TRUE ~ "Not available"
    ),
    nearest_rail_ridership_label = if_else(
      is.na(nearest_rail_avg_weekday_ridership),
      "Not available",
      format(
        round(nearest_rail_avg_weekday_ridership),
        big.mark = ",",
        scientific = FALSE,
        trim = TRUE))
  ) %>%
  arrange(datawrapper_id)

# 18. Export final Datawrapper dataset

write_csv(datawrapper_final,
  "data_processed/nyc_datawrapper_final.csv",
  na = "")

# 19. Validate exported Datawrapper dataset

datawrapper_final_check <- read_csv(
  "data_processed/nyc_datawrapper_final.csv",
  col_types = cols(
    datawrapper_id = col_character(),
    geoid = col_character(),
    census_tract = col_character(),
    zcta5 = col_character(),
    .default = col_guess()
  ),
  guess_max = 2325)

dim(datawrapper_final_check)

problems(datawrapper_final_check)

sum(duplicated(datawrapper_final_check$datawrapper_id))

sum(duplicated(datawrapper_final_check$geoid))

sum(is.na(datawrapper_final_check$census_tract))

all(nchar(datawrapper_final_check$datawrapper_id) == 9)

all.equal(datawrapper_final_check$datawrapper_id,
  datawrapper_final$datawrapper_id)

all.equal(datawrapper_final_check$cumulative_disadvantage_score,
  datawrapper_final$cumulative_disadvantage_score)

sum(datawrapper_final_check$population, na.rm = TRUE)

datawrapper_final_check %>%
  count(cumulative_disadvantage_score)

datawrapper_final_check %>%
  count(nearest_rail_mode_label)

datawrapper_final_check %>%
  filter(nearest_rail_mode == "staten_island_railway") %>%
  count(ridership_available =
      !is.na(nearest_rail_avg_weekday_ridership))

datawrapper_final_check %>%
  select(
    datawrapper_id,
    borough,
    census_tract,
    nearest_rail_station,
    nearest_rail_mode_label,
    nearest_rail_entrance_miles,
    nearest_rail_ridership_label,
    cumulative_disadvantage_score
  ) %>%
  head(10) %>%
  print(width = Inf)

file.exists("data_processed/nyc_datawrapper_final.csv")

file.info("data_processed/nyc_datawrapper_final.csv"
)$size / 1024^2


# 20. Prepare compact Datawrapper dataset

datawrapper_compact <- datawrapper_final %>%
  select(
    datawrapper_id,
    geoid,
    borough,
    census_tract,
    neighborhood,
    population,
    households,
    median_household_income,
    median_personal_earnings,
    pct_no_vehicle,
    pct_white_nh,
    pct_black_nh,
    pct_native_american_nh,
    pct_asian_nh,
    pct_pacific_islander_nh,
    pct_other_race_nh,
    pct_multiracial_nh,
    pct_hispanic,
    hvi_score,
    hvi_category,
    monthly_gross_earnings,
    monthly_federal_tax,
    monthly_state_tax,
    monthly_city_tax,
    monthly_payroll_tax,
    monthly_total_tax,
    monthly_after_tax_earnings,
    effective_tax_rate_pct,
    median_gross_rent,
    monthly_housing_solo,
    monthly_housing_shared,
    monthly_food,
    monthly_healthcare,
    monthly_technology,
    monthly_miscellaneous_solo,
    monthly_miscellaneous_shared,
    monthly_subway_fare,
    monthly_essential_total_solo,
    monthly_essential_total_shared,
    monthly_balance_solo,
    monthly_balance_shared,
    monthly_balance_before_transit_solo,
    monthly_balance_before_transit_shared,
    budget_status_solo,
    budget_status_shared,
    gross_personal_fare_burden_pct,
    after_tax_fare_burden_pct,
    residual_fare_burden_solo_pct,
    residual_fare_burden_shared_pct,
    pct_public_transit,
    pct_subway,
    pct_bus,
    pct_commuter_rail,
    pct_long_transit,
    nearest_rail_station,
    nearest_rail_complex,
    nearest_rail_mode_label,
    nearest_rail_routes,
    nearest_rail_entrance_miles,
    nearest_subway_entrance_miles,
    rail_proximity_category,
    rail_entrances_half_mile,
    rail_complexes_half_mile,
    rail_coverage_pct,
    nearest_rail_departures_am,
    nearest_rail_departures_midday,
    nearest_rail_departures_pm,
    nearest_rail_avg_frequency,
    nearest_rail_midday_reduction_pct,
    nearest_rail_ridership_label,
    environmental_disadvantage,
    geographic_disadvantage,
    financial_disadvantage_solo,
    financial_disadvantage_shared,
    cumulative_disadvantage_score,
    cumulative_disadvantage_category,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_subway_solo,
    cumulative_disadvantage_subway_shared
  ) %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    ),
    nearest_rail_entrance_miles = round(
      datawrapper_final$nearest_rail_entrance_miles, 3
    ),
    nearest_subway_entrance_miles = round(
      datawrapper_final$nearest_subway_entrance_miles, 3))

# 21. Export compact Datawrapper dataset

write_csv(datawrapper_compact,
  "data_processed/nyc_datawrapper_compact.csv",
  na = "")

# 22. Validate compact Datawrapper dataset

dim(datawrapper_compact)

sum(duplicated(datawrapper_compact$datawrapper_id))

all(nchar(datawrapper_compact$datawrapper_id) == 9)

sum(datawrapper_compact$population, na.rm = TRUE)

all.equal(datawrapper_compact$cumulative_disadvantage_score,
  datawrapper_final$cumulative_disadvantage_score)

datawrapper_compact %>%
  count(cumulative_disadvantage_score)

original_size <- file.info(
  "data_processed/nyc_datawrapper_final.csv"
)$size

compact_size <- file.info(
  "data_processed/nyc_datawrapper_compact.csv"
)$size

tibble(original_size_MB = original_size / 1000000,
  compact_size_MB = compact_size / 1000000,
  reduction_pct = 100 * (1 - compact_size / original_size),
  under_upload_limit = compact_size < 2000000
) %>%
  glimpse()
