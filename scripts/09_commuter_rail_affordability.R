# 1. Setup and analytical parameters -------------------------

source("scripts/00_setup.R")

library(tidyverse)
library(janitor)
library(sf)

# Import supplementary analytical dataset

tracts_supplementary <- read_csv(
  "data_processed/nyc_tract_supplementary_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

dim(tracts_supplementary)

# Define commuting assumptions

commuting_days <- 22

daily_trips <- 2

monthly_trips <- commuting_days * daily_trips

subway_fare_2024 <- 2.90

cityticket_offpeak_2024 <- 5.00

cityticket_peak_2024 <- 7.00

# Define miscellaneous expenditure assumption

miscellaneous_rate <- 0.10

# Prepare historical fare scenarios

commuter_fare_parameters <- tribble(
  ~scenario, ~commuter_rail_fare, ~subway_fare,
  
  "Subway only",
  0, subway_fare_2024,
  
  "CityTicket off-peak",
  cityticket_offpeak_2024, 0,
  
  "CityTicket peak",
  cityticket_peak_2024, 0,
  
  "CityTicket off-peak and subway",
  cityticket_offpeak_2024, subway_fare_2024,
  
  "CityTicket peak and subway",
  cityticket_peak_2024, subway_fare_2024
) %>%
  mutate(
    fare_year = 2024,
    
    commuting_days = commuting_days,
    
    monthly_trips = monthly_trips,
    
    one_way_fare =
      commuter_rail_fare + subway_fare,
    
    monthly_fare =
      one_way_fare * monthly_trips,
    
    annual_fare =
      monthly_fare * 12,
    
    additional_monthly_fare =
      monthly_fare -
      subway_fare_2024 * monthly_trips,
    
    additional_miscellaneous =
      additional_monthly_fare *
      miscellaneous_rate,
    
    additional_monthly_expenditure =
      additional_monthly_fare +
      additional_miscellaneous,
    
    fare_ratio =
      monthly_fare /
      (subway_fare_2024 * monthly_trips),
    
    fare_increase_pct =
      (fare_ratio - 1) * 100
  )

commuter_fare_parameters %>%
  print(n = Inf, width = Inf)

# Prepare financial resilience thresholds

financial_resilience_thresholds <- tribble(
  ~threshold, ~savings_rate,
  
  "Minimum financial cushion", 0.05,
  
  "Intermediate financial cushion", 0.10,
  
  "Higher financial cushion", 0.20
) %>%
  mutate(
    savings_rate_pct = savings_rate * 100,
    
    threshold_type =
      "Researcher-defined sensitivity threshold"
  )

financial_resilience_thresholds %>%
  print(n = Inf, width = Inf)

# Define financial resilience categories

financial_resilience_categories <- tribble(
  ~category, ~lower_bound, ~upper_bound,
  
  "Financial deficit",
  -Inf, 0,
  
  "Severe financial vulnerability",
  0, 0.05,
  
  "Limited financial resilience",
  0.05, 0.10,
  
  "Moderate financial resilience",
  0.10, 0.20,
  
  "Greater financial resilience",
  0.20, Inf
) %>%
  mutate(
    lower_bound_inclusive = TRUE,
    
    upper_bound_inclusive = FALSE
  )

financial_resilience_categories %>%
  print(n = Inf, width = Inf)

# Document historical fare sources

commuter_fare_sources <- tribble(
  ~source, ~indicator, ~url,
  
  "MTA historical fare documentation",
  "2024 subway fare",
  "https://www.mta.info/document/188436",
  
  "MTA fare change documentation",
  "CityTicket peak and off-peak fares",
  "https://www.mta.info/document/135446",
  
  "MTA fare promotion documentation",
  "CityTicket and Far Rockaway Ticket",
  "https://www.mta.info/document/115391"
)

# Identify newly covered census tracts

commuter_only_tracts <-
  tracts_supplementary %>%
  filter(newly_covered_by_commuter_rail)

dim(commuter_only_tracts)

commuter_only_tracts %>%
  count(
    boroname,
    nearest_commuter_mode
  ) %>%
  print(n = Inf)

# Review citywide financial data availability

citywide_financial_availability <-
  tracts_supplementary %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    available_solo_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    available_shared_budgets =
      sum(!is.na(
        monthly_residual_after_transit_shared
      )),
    
    available_disadvantage_scores =
      sum(!is.na(
        cumulative_disadvantage_score
      ))
  )

citywide_financial_availability %>%
  print(width = Inf)

# Review commuter-only financial data availability

commuter_affordability_availability <-
  commuter_only_tracts %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    available_solo_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    available_shared_budgets =
      sum(!is.na(
        monthly_residual_after_transit_shared
      )),
    
    available_disadvantage_scores =
      sum(!is.na(
        cumulative_disadvantage_score
      ))
  )

commuter_affordability_availability %>%
  print(width = Inf)

# Review financial field names

financial_field_inventory <- tibble(
  field = names(tracts_supplementary)
) %>%
  filter(
    str_detect(
      field,
      "earnings|income|residual|miscellaneous|fare|essential"
    )
  )

financial_field_inventory %>%
  print(n = Inf, width = Inf)

# Document analytical assumptions

commuter_affordability_parameters <- tribble(
  ~parameter, ~value,
  
  "Financial reference year",
  "2024",
  
  "Commuting days per month",
  "22",
  
  "One-way journeys per commuting day",
  "2",
  
  "Monthly one-way journeys",
  "44",
  
  "Housing scenarios",
  "Solo and shared housing",
  
  "Miscellaneous expenditure rate",
  "10% of applicable essential expenditure",
  
  "Citywide financial resilience",
  "Original subway fare scenario",
  
  "Commuter rail substitution",
  "Newly covered commuter-only census tracts",
  
  "CityTicket eligibility",
  "Pending station and journey eligibility verification",
  
  "Monthly commuter rail passes",
  "Pending historical fare verification",
  
  "Potential savings definition",
  "Non-negative residual income after modeled expenses",
  
  "Financial resilience denominator",
  "Monthly after-tax personal earnings",
  
  "Savings thresholds",
  "5%, 10%, and 20%",
  
  "Threshold interpretation",
  "Researcher-defined sensitivity assumptions",
  
  "Original cumulative disadvantage score",
  "Preserved without modification",
  
  "Savings interpretation",
  "Potential savings capacity rather than observed savings",
  
  "Financial model interpretation",
  "Illustrative single-adult budget rather than individual financial records"
)

commuter_affordability_parameters %>%
  print(n = Inf, width = Inf)

# Validate analytical parameters

stopifnot(
  nrow(tracts_supplementary) == 2325,
  
  ncol(tracts_supplementary) == 284,
  
  !anyDuplicated(tracts_supplementary$geoid),
  
  nrow(commuter_only_tracts) == 77,
  
  sum(commuter_only_tracts$population) == 232367,
  
  nrow(commuter_fare_parameters) == 5,
  
  nrow(financial_resilience_thresholds) == 3,
  
  nrow(financial_resilience_categories) == 5,
  
  monthly_trips == 44,
  
  isTRUE(all.equal(
    commuter_fare_parameters$monthly_fare,
    c(127.60, 220, 308, 347.60, 435.60)
  )),
  
  isTRUE(all.equal(
    commuter_fare_parameters$additional_monthly_expenditure,
    c(0, 101.64, 198.44, 242, 338.80)
  ))
)

# Export fare parameters

write_csv(
  commuter_fare_parameters,
  "data_raw/commuter_rail_fare_parameters_2024.csv"
)

# Export financial resilience thresholds

write_csv(
  financial_resilience_thresholds,
  "data_processed/financial_resilience_thresholds.csv"
)

write_csv(
  financial_resilience_categories,
  "data_processed/financial_resilience_categories.csv"
)

# Export source documentation

write_csv(
  commuter_fare_sources,
  "references/commuter_rail_fare_sources.csv"
)

# Export analytical documentation

write_csv(
  citywide_financial_availability,
  "documentation/citywide_financial_availability.csv"
)

write_csv(
  commuter_affordability_availability,
  "documentation/commuter_affordability_availability.csv"
)

write_csv(
  financial_field_inventory,
  "documentation/financial_field_inventory.csv"
)

write_csv(
  commuter_affordability_parameters,
  "documentation/commuter_affordability_parameters.csv"
)

message(
  "Commuter rail affordability and financial resilience setup completed."
)

# 2. CityTicket station eligibility --------------------------

# Import cleaned commuter rail station inventory

commuter_stations <- read_csv(
  "data_processed/nyc_commuter_rail_stations_clean.csv",
  col_types = cols(
    .default = col_character()
  ),
  show_col_types = FALSE
)

dim(commuter_stations)

names(commuter_stations)

# Standardize station names

normalize_station_name <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]", "")
}

# Define eligible LIRR stations

lirr_cityticket_stations <- c(
  "Atlantic Terminal",
  "Auburndale",
  "Bayside",
  "Douglaston",
  "East New York",
  "Flushing Main Street",
  "Forest Hills",
  "Grand Central",
  "Grand Central Madison",
  "Hollis",
  "Hunterspoint Avenue",
  "Jamaica",
  "Kew Gardens",
  "Laurelton",
  "Little Neck",
  "Locust Manor",
  "Long Island City",
  "Mets Willets Point",
  "Murray Hill",
  "Nostrand Avenue",
  "Penn Station",
  "Queens Village",
  "Rosedale",
  "St Albans",
  "Woodside"
)

# Define eligible Metro-North stations

mnr_cityticket_stations <- c(
  "Botanical Garden",
  "Fordham",
  "Grand Central",
  "Grand Central Terminal",
  "Harlem 125th Street",
  "Marble Hill",
  "Melrose",
  "Morris Heights",
  "Riverdale",
  "Spuyten Duyvil",
  "Tremont",
  "University Heights",
  "Wakefield",
  "Williams Bridge",
  "Williamsbridge",
  "Woodlawn",
  "Yankees E 153rd Street"
)

# Classify commuter rail station eligibility

commuter_station_eligibility <-
  commuter_stations %>%
  mutate(
    station_name_normalized =
      normalize_station_name(station_name),
    
    cityticket_status = case_when(
      
      railroad == "LIRR" &
        station_name_normalized ==
        normalize_station_name("Far Rockaway") ~
        "Special Far Rockaway Ticket",
      
      railroad == "LIRR" &
        station_name_normalized %in%
        normalize_station_name(
          lirr_cityticket_stations
        ) ~
        "Standard CityTicket",
      
      railroad == "MNR" &
        station_name_normalized %in%
        normalize_station_name(
          mnr_cityticket_stations
        ) ~
        "Standard CityTicket",
      
      TRUE ~ "Not confirmed"
    ),
    
    cityticket_eligible =
      cityticket_status %in% c(
        "Standard CityTicket",
        "Special Far Rockaway Ticket"
      ),
    
    cityticket_offpeak_fare = if_else(
      cityticket_eligible,
      cityticket_offpeak_2024,
      NA_real_
    ),
    
    cityticket_peak_fare = if_else(
      cityticket_eligible,
      cityticket_peak_2024,
      NA_real_
    )
  )

# Review station eligibility

commuter_station_eligibility %>%
  count(
    railroad,
    cityticket_status
  ) %>%
  print(n = Inf)

commuter_station_eligibility %>%
  filter(cityticket_eligible) %>%
  select(
    commuter_station_id,
    railroad,
    station_name,
    zone,
    cityticket_status
  ) %>%
  arrange(railroad, station_name) %>%
  print(n = Inf, width = Inf)

# Prepare station eligibility lookup

cityticket_lookup <-
  commuter_station_eligibility %>%
  select(
    commuter_station_id,
    cityticket_status,
    cityticket_eligible,
    cityticket_offpeak_fare,
    cityticket_peak_fare
  )

stopifnot(
  !anyDuplicated(
    cityticket_lookup$commuter_station_id
  )
)

# Integrate eligibility with commuter-only tracts

commuter_tract_eligibility <-
  commuter_only_tracts %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    
    nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_zone,
    nearest_commuter_station_miles,
    
    monthly_net_earnings,
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared,
    
    cumulative_disadvantage_score,
    cumulative_disadvantage_expanded_solo
  ) %>%
  left_join(
    cityticket_lookup,
    by = c(
      "nearest_commuter_station_id" =
        "commuter_station_id"
    )
  )

dim(commuter_tract_eligibility)

# Review nearest commuter rail stations

commuter_nearest_station_summary <-
  commuter_tract_eligibility %>%
  group_by(
    boroname,
    nearest_commuter_mode,
    nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_zone,
    cityticket_status
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    mean_station_distance =
      mean(nearest_commuter_station_miles),
    
    available_financial_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    .groups = "drop"
  ) %>%
  arrange(
    boroname,
    desc(census_tracts)
  )

commuter_nearest_station_summary %>%
  print(n = Inf, width = Inf)

# Summarize eligibility by borough

commuter_eligibility_summary <-
  commuter_tract_eligibility %>%
  group_by(
    boroname,
    cityticket_status
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    available_financial_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    .groups = "drop"
  )

commuter_eligibility_summary %>%
  print(n = Inf, width = Inf)

# Identify stations requiring manual verification

commuter_eligibility_review <-
  commuter_tract_eligibility %>%
  filter(
    is.na(cityticket_eligible) |
      !cityticket_eligible
  ) %>%
  group_by(
    nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_zone
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    .groups = "drop"
  )

commuter_eligibility_review %>%
  print(n = Inf, width = Inf)

# Review southeastern Queens stations

commuter_tract_eligibility %>%
  filter(
    nearest_commuter_station %in% c(
      "Rosedale",
      "Laurelton",
      "Locust Manor"
    )
  ) %>%
  select(
    geoid,
    ctlabel,
    ntaname,
    nearest_commuter_station,
    nearest_commuter_station_miles,
    cityticket_status,
    cityticket_offpeak_fare,
    cityticket_peak_fare
  ) %>%
  print(n = Inf, width = Inf)

# Validate station eligibility integration

commuter_eligibility_validation <- tibble(
  station_inventory =
    nrow(commuter_station_eligibility),
  
  commuter_only_tracts =
    nrow(commuter_tract_eligibility),
  
  unique_geoids =
    n_distinct(commuter_tract_eligibility$geoid),
  
  duplicate_geoids =
    sum(duplicated(commuter_tract_eligibility$geoid)),
  
  unmatched_station_records =
    sum(is.na(
      commuter_tract_eligibility$cityticket_status
    )),
  
  standard_cityticket_tracts =
    sum(
      commuter_tract_eligibility$cityticket_status ==
        "Standard CityTicket",
      na.rm = TRUE
    ),
  
  special_ticket_tracts =
    sum(
      commuter_tract_eligibility$cityticket_status ==
        "Special Far Rockaway Ticket",
      na.rm = TRUE
    ),
  
  unconfirmed_tracts =
    sum(
      commuter_tract_eligibility$cityticket_status ==
        "Not confirmed",
      na.rm = TRUE
    ),
  
  eligible_tracts_with_financial_data =
    sum(
      commuter_tract_eligibility$cityticket_eligible &
        !is.na(
          commuter_tract_eligibility$
            monthly_residual_after_transit_solo
        ),
      na.rm = TRUE
    ),
  
  total_population =
    sum(commuter_tract_eligibility$population)
)

commuter_eligibility_validation %>%
  print(width = Inf)

stopifnot(
  nrow(commuter_station_eligibility) == 238,
  
  nrow(commuter_tract_eligibility) == 77,
  
  !anyDuplicated(
    commuter_tract_eligibility$geoid
  ),
  
  commuter_eligibility_validation$
    unmatched_station_records == 0,
  
  commuter_eligibility_validation$
    total_population == 232367
)

# Document eligibility sources

cityticket_eligibility_sources <- tribble(
  ~source, ~description, ~url,
  
  "MTA fare initiatives announcement",
  "Published station eligibility list",
  "https://www.masstransitmag.com/technology/fare-collection/press-release/21258472/mta-headquarters-mta-launches-best-fare-initiatives-to-provide-seamless-affordable-travel-throughout-transit-system",
  
  "MTA board meeting documentation",
  "Peak CityTicket and Far Rockaway Ticket",
  "https://www.mta.info/document/124171",
  
  "New York State Assembly",
  "Far Rockaway Ticket introduction in 2023",
  "https://www.assembly.ny.gov/mem/Stacey-Pheffer-Amato/story/107419"
)

# Document eligibility assumptions

cityticket_eligibility_parameters <- tribble(
  ~parameter, ~value,
  
  "Reference year",
  "2024",
  
  "Eligibility method",
  "Station name matching against published eligibility lists",
  
  "Destination assumption",
  "Qualifying NYC destination on the same railroad",
  
  "Far Rockaway",
  "Special ticket with equivalent discounted fares",
  
  "Unconfirmed stations",
  "Require manual verification before fare assignment",
  
  "Journey eligibility",
  "Conditional on actual origin destination and ticket restrictions",
  
  "Station inventory",
  "Supplementary commuter rail station dataset"
)

# Export station and tract eligibility

write_csv(
  commuter_station_eligibility,
  "data_processed/nyc_commuter_station_eligibility.csv",
  na = ""
)

write_csv(
  commuter_tract_eligibility,
  "data_processed/nyc_commuter_tract_eligibility.csv",
  na = ""
)

write_csv(
  commuter_nearest_station_summary,
  "data_processed/nyc_commuter_nearest_station_summary.csv"
)

write_csv(
  commuter_eligibility_summary,
  "data_processed/nyc_commuter_eligibility_summary.csv"
)

# Export verification documentation

write_csv(
  commuter_eligibility_review,
  "documentation/commuter_eligibility_review.csv"
)

write_csv(
  commuter_eligibility_validation,
  "documentation/commuter_eligibility_validation.csv"
)

write_csv(
  cityticket_eligibility_parameters,
  "documentation/cityticket_eligibility_parameters.csv"
)

write_csv(
  cityticket_eligibility_sources,
  "references/cityticket_eligibility_sources.csv"
)

message(
  "CityTicket station eligibility assessment completed."
)

# 2A. CityTicket eligibility corrections ---------------------

# Document verified station corrections

cityticket_station_corrections <- tribble(
  ~commuter_station_id, ~revised_status, ~reason,
  
  "LIRR_BDY",
  "Standard CityTicket",
  "Broadway is an eligible NYC Zone 3 station",
  
  "LIRR_BRS",
  "Outside CityTicket coverage",
  "Bellerose is a Zone 4 station outside NYC"
)

cityticket_station_corrections %>%
  print(n = Inf, width = Inf)

# Preserve initial eligibility assessment

commuter_station_eligibility_initial <-
  commuter_station_eligibility

commuter_tract_eligibility_initial <-
  commuter_tract_eligibility

# Apply verified station corrections

commuter_station_eligibility <-
  commuter_station_eligibility_initial %>%
  left_join(
    cityticket_station_corrections,
    by = "commuter_station_id"
  ) %>%
  mutate(
    cityticket_status = coalesce(
      revised_status,
      cityticket_status
    ),
    
    cityticket_eligible =
      cityticket_status %in% c(
        "Standard CityTicket",
        "Special Far Rockaway Ticket"
      ),
    
    cityticket_offpeak_fare = if_else(
      cityticket_eligible,
      cityticket_offpeak_2024,
      NA_real_
    ),
    
    cityticket_peak_fare = if_else(
      cityticket_eligible,
      cityticket_peak_2024,
      NA_real_
    )
  ) %>%
  select(-revised_status, -reason)

# Review corrected stations

commuter_station_eligibility %>%
  filter(
    commuter_station_id %in%
      cityticket_station_corrections$commuter_station_id
  ) %>%
  select(
    commuter_station_id,
    station_name,
    zone,
    cityticket_status,
    cityticket_eligible,
    cityticket_offpeak_fare,
    cityticket_peak_fare
  ) %>%
  print(n = Inf, width = Inf)

# Update station eligibility lookup

cityticket_lookup <-
  commuter_station_eligibility %>%
  select(
    commuter_station_id,
    cityticket_status,
    cityticket_eligible,
    cityticket_offpeak_fare,
    cityticket_peak_fare
  )

# Update tract eligibility

commuter_tract_eligibility <-
  commuter_tract_eligibility_initial %>%
  select(
    -cityticket_status,
    -cityticket_eligible,
    -cityticket_offpeak_fare,
    -cityticket_peak_fare
  ) %>%
  left_join(
    cityticket_lookup,
    by = c(
      "nearest_commuter_station_id" =
        "commuter_station_id"
    )
  )

# Review revised station eligibility

commuter_nearest_station_summary <-
  commuter_tract_eligibility %>%
  group_by(
    boroname,
    nearest_commuter_mode,
    nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_zone,
    cityticket_status
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    mean_station_distance =
      mean(nearest_commuter_station_miles),
    
    available_financial_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    .groups = "drop"
  ) %>%
  arrange(
    boroname,
    desc(census_tracts)
  )

commuter_nearest_station_summary %>%
  print(n = Inf, width = Inf)

# Summarize revised eligibility by borough

commuter_eligibility_summary <-
  commuter_tract_eligibility %>%
  group_by(
    boroname,
    cityticket_status
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    available_financial_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    .groups = "drop"
  )

commuter_eligibility_summary %>%
  print(n = Inf, width = Inf)

# Identify tracts outside CityTicket coverage

commuter_eligibility_review <-
  commuter_tract_eligibility %>%
  filter(!cityticket_eligible) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    nearest_commuter_station,
    nearest_commuter_station_id,
    nearest_commuter_zone,
    nearest_commuter_station_miles,
    cityticket_status,
    monthly_net_earnings,
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared,
    cumulative_disadvantage_score,
    cumulative_disadvantage_expanded_solo
  )

commuter_eligibility_review %>%
  print(n = Inf, width = Inf)

# Compare initial and revised eligibility

commuter_eligibility_changes <-
  commuter_tract_eligibility_initial %>%
  select(
    geoid,
    initial_status = cityticket_status,
    initial_eligibility = cityticket_eligible
  ) %>%
  left_join(
    commuter_tract_eligibility %>%
      select(
        geoid,
        boroname,
        ntaname,
        population,
        nearest_commuter_station,
        revised_status = cityticket_status,
        revised_eligibility = cityticket_eligible
      ),
    by = "geoid"
  ) %>%
  filter(
    initial_status != revised_status
  )

commuter_eligibility_changes %>%
  print(n = Inf, width = Inf)

# Validate revised eligibility

commuter_eligibility_validation <- tibble(
  station_inventory =
    nrow(commuter_station_eligibility),
  
  commuter_only_tracts =
    nrow(commuter_tract_eligibility),
  
  unique_geoids =
    n_distinct(commuter_tract_eligibility$geoid),
  
  duplicate_geoids =
    sum(duplicated(commuter_tract_eligibility$geoid)),
  
  unmatched_station_records =
    sum(is.na(
      commuter_tract_eligibility$cityticket_status
    )),
  
  standard_cityticket_tracts =
    sum(
      commuter_tract_eligibility$cityticket_status ==
        "Standard CityTicket"
    ),
  
  outside_cityticket_tracts =
    sum(
      commuter_tract_eligibility$cityticket_status ==
        "Outside CityTicket coverage"
    ),
  
  unconfirmed_tracts =
    sum(
      commuter_tract_eligibility$cityticket_status ==
        "Not confirmed"
    ),
  
  eligible_tracts_with_financial_data =
    sum(
      commuter_tract_eligibility$cityticket_eligible &
        !is.na(
          commuter_tract_eligibility$
            monthly_residual_after_transit_solo
        )
    ),
  
  population_in_eligible_tracts =
    sum(
      commuter_tract_eligibility$population[
        commuter_tract_eligibility$cityticket_eligible
      ]
    ),
  
  total_population =
    sum(commuter_tract_eligibility$population)
)

commuter_eligibility_validation %>%
  print(width = Inf)

stopifnot(
  nrow(commuter_station_eligibility) == 238,
  
  nrow(commuter_tract_eligibility) == 77,
  
  !anyDuplicated(
    commuter_station_eligibility$commuter_station_id
  ),
  
  !anyDuplicated(
    commuter_tract_eligibility$geoid
  ),
  
  commuter_eligibility_validation$
    unmatched_station_records == 0,
  
  commuter_eligibility_validation$
    standard_cityticket_tracts == 76,
  
  commuter_eligibility_validation$
    outside_cityticket_tracts == 1,
  
  commuter_eligibility_validation$
    unconfirmed_tracts == 0,
  
  commuter_eligibility_validation$
    eligible_tracts_with_financial_data == 75,
  
  commuter_eligibility_validation$
    total_population == 232367,
  
  nrow(commuter_eligibility_changes) == 8
)

# Document additional verification sources

cityticket_correction_sources <- tribble(
  ~source, ~description, ~url,
  
  "MTA LIRR fare table",
  "Historical fare zones and fares effective June 25 2024",
  "https://www.mta.info/document/118371",
  
  "New York Metropolitan Transportation Council",
  "Queens CityTicket station eligibility",
  "https://www.nymtc.org/movingforward2055/pdfs/NYMTCMvngFwd_AppH_Final%20Comments.pdf"
)

cityticket_eligibility_sources <- bind_rows(
  cityticket_eligibility_sources,
  cityticket_correction_sources
) %>%
  distinct()

# Update eligibility methodology

cityticket_eligibility_parameters <-
  cityticket_eligibility_parameters %>%
  mutate(
    value = case_when(
      parameter == "Eligibility method" ~
        "Station name matching and targeted station ID verification",
      
      parameter == "Unconfirmed stations" ~
        "No unresolved station classifications among newly covered tracts",
      
      TRUE ~ value
    )
  ) %>%
  bind_rows(
    tibble(
      parameter = c(
        "Broadway correction",
        "Bellerose correction",
        "Eligibility interpretation"
      ),
      
      value = c(
        "Eligible NYC Zone 3 station",
        "Zone 4 station outside standard CityTicket coverage",
        "Conditional on a qualifying journey, not station proximity alone"
      )
    )
  ) %>%
  distinct(parameter, .keep_all = TRUE)

# Export initial eligibility assessments

write_csv(
  commuter_station_eligibility_initial,
  "documentation/commuter_station_eligibility_initial.csv",
  na = ""
)

write_csv(
  commuter_tract_eligibility_initial,
  "documentation/commuter_tract_eligibility_initial.csv",
  na = ""
)

# Export revised eligibility datasets

write_csv(
  commuter_station_eligibility,
  "data_processed/nyc_commuter_station_eligibility.csv",
  na = ""
)

write_csv(
  commuter_tract_eligibility,
  "data_processed/nyc_commuter_tract_eligibility.csv",
  na = ""
)

write_csv(
  commuter_nearest_station_summary,
  "data_processed/nyc_commuter_nearest_station_summary.csv"
)

write_csv(
  commuter_eligibility_summary,
  "data_processed/nyc_commuter_eligibility_summary.csv"
)

# Export correction documentation

write_csv(
  cityticket_station_corrections,
  "documentation/cityticket_station_corrections.csv"
)

write_csv(
  commuter_eligibility_changes,
  "documentation/commuter_eligibility_changes.csv"
)

write_csv(
  commuter_eligibility_review,
  "documentation/commuter_eligibility_review.csv"
)

write_csv(
  commuter_eligibility_validation,
  "documentation/commuter_eligibility_validation.csv"
)

write_csv(
  cityticket_eligibility_parameters,
  "documentation/cityticket_eligibility_parameters.csv"
)

write_csv(
  cityticket_eligibility_sources,
  "references/cityticket_eligibility_sources.csv"
)

message(
  "CityTicket eligibility corrections completed."
)

message(
  "CityTicket station eligibility assessment completed."
  )

# 3. Historical monthly pass alternatives --------------------

# Prepare historical monthly pass parameters

commuter_monthly_pass_parameters <- tribble(
  ~railroad, ~origin_zone, ~destination_zone,
  ~monthly_pass_fare, ~discount_status,
  
  "Metro-North Railroad", 2, 1,
  180, "NYC discounted monthly pass",
  
  "Long Island Rail Road", 3, 1,
  198, "NYC discounted monthly pass",
  
  "Long Island Rail Road", 4, 1,
  253, "Standard monthly pass"
) %>%
  mutate(
    fare_year = 2024,
    
    fare_reference_period = "July-December 2024",
    
    monthly_subway_baseline =
      subway_fare_2024 * monthly_trips,
    
    monthly_pass_with_subway =
      monthly_pass_fare +
      monthly_subway_baseline,
    
    annual_pass_expenditure =
      monthly_pass_fare * 12,
    
    additional_monthly_pass_fare =
      monthly_pass_fare -
      monthly_subway_baseline,
    
    additional_pass_with_subway =
      monthly_pass_with_subway -
      monthly_subway_baseline,
    
    monthly_pass_fare_ratio =
      monthly_pass_fare /
      monthly_subway_baseline,
    
    monthly_pass_fare_increase_pct =
      (monthly_pass_fare_ratio - 1) * 100
  )

commuter_monthly_pass_parameters %>%
  print(n = Inf, width = Inf)

# Prepare conventional LIRR Zone 4 fares

conventional_lirr_fare_parameters <- tibble(
  railroad = "Long Island Rail Road",
  
  origin_zone = 4,
  
  destination_zone = 1,
  
  peak_one_way_fare = 13.00,
  
  offpeak_one_way_fare = 9.75,
  
  monthly_pass_fare = 253,
  
  fare_year = 2024
) %>%
  mutate(
    monthly_peak_expenditure =
      peak_one_way_fare * monthly_trips,
    
    monthly_offpeak_expenditure =
      offpeak_one_way_fare * monthly_trips,
    
    monthly_peak_with_subway =
      monthly_peak_expenditure +
      subway_fare_2024 * monthly_trips,
    
    monthly_offpeak_with_subway =
      monthly_offpeak_expenditure +
      subway_fare_2024 * monthly_trips
  )

conventional_lirr_fare_parameters %>%
  print(width = Inf)

# Prepare monthly pass lookup

commuter_monthly_pass_lookup <-
  commuter_monthly_pass_parameters %>%
  select(
    railroad,
    origin_zone,
    destination_zone,
    monthly_pass_fare,
    monthly_pass_with_subway,
    discount_status
  )

# Assign monthly passes to commuter-only tracts

commuter_tract_monthly_pass <-
  commuter_tract_eligibility %>%
  left_join(
    commuter_monthly_pass_lookup,
    by = c(
      "nearest_commuter_mode" = "railroad",
      "nearest_commuter_zone" = "origin_zone"
    )
  )

dim(commuter_tract_monthly_pass)

# Review monthly pass assignments

commuter_monthly_pass_summary <-
  commuter_tract_monthly_pass %>%
  group_by(
    boroname,
    nearest_commuter_mode,
    nearest_commuter_zone,
    destination_zone,
    monthly_pass_fare,
    monthly_pass_with_subway,
    discount_status
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    available_financial_budgets =
      sum(!is.na(
        monthly_residual_after_transit_solo
      )),
    
    .groups = "drop"
  )

commuter_monthly_pass_summary %>%
  print(n = Inf, width = Inf)

# Compare individual tickets and monthly passes

commuter_pass_comparison <-
  commuter_tract_monthly_pass %>%
  mutate(
    offpeak_single_fare = case_when(
      cityticket_eligible ~
        cityticket_offpeak_2024,
      
      nearest_commuter_mode ==
        "Long Island Rail Road" &
        nearest_commuter_zone == 4 ~
        conventional_lirr_fare_parameters$
        offpeak_one_way_fare,
      
      TRUE ~ NA_real_
    ),
    
    peak_single_fare = case_when(
      cityticket_eligible ~
        cityticket_peak_2024,
      
      nearest_commuter_mode ==
        "Long Island Rail Road" &
        nearest_commuter_zone == 4 ~
        conventional_lirr_fare_parameters$
        peak_one_way_fare,
      
      TRUE ~ NA_real_
    ),
    
    monthly_offpeak_tickets =
      offpeak_single_fare * monthly_trips,
    
    monthly_peak_tickets =
      peak_single_fare * monthly_trips,
    
    pass_savings_vs_offpeak =
      monthly_offpeak_tickets -
      monthly_pass_fare,
    
    pass_savings_vs_peak =
      monthly_peak_tickets -
      monthly_pass_fare,
    
    pass_savings_vs_offpeak_pct =
      pass_savings_vs_offpeak /
      monthly_offpeak_tickets * 100,
    
    pass_savings_vs_peak_pct =
      pass_savings_vs_peak /
      monthly_peak_tickets * 100,
    
    offpeak_break_even_trips =
      ceiling(
        monthly_pass_fare /
          offpeak_single_fare
      ),
    
    peak_break_even_trips =
      ceiling(
        monthly_pass_fare /
          peak_single_fare
      )
  )

# Summarize monthly pass savings

commuter_pass_savings_summary <-
  commuter_pass_comparison %>%
  group_by(
    nearest_commuter_mode,
    nearest_commuter_zone,
    monthly_pass_fare,
    monthly_offpeak_tickets,
    monthly_peak_tickets
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population, na.rm = TRUE),
    
    savings_vs_offpeak =
      first(pass_savings_vs_offpeak),
    
    savings_vs_peak =
      first(pass_savings_vs_peak),
    
    savings_vs_offpeak_pct =
      first(pass_savings_vs_offpeak_pct),
    
    savings_vs_peak_pct =
      first(pass_savings_vs_peak_pct),
    
    offpeak_break_even_trips =
      first(offpeak_break_even_trips),
    
    peak_break_even_trips =
      first(peak_break_even_trips),
    
    .groups = "drop"
  )

commuter_pass_savings_summary %>%
  print(n = Inf, width = Inf)

# Review monthly pass case studies

commuter_pass_comparison %>%
  filter(
    nearest_commuter_station %in% c(
      "Rosedale",
      "Laurelton",
      "Bellerose",
      "Fordham"
    )
  ) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    nearest_commuter_station,
    nearest_commuter_zone,
    monthly_net_earnings,
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared,
    monthly_offpeak_tickets,
    monthly_peak_tickets,
    monthly_pass_fare,
    monthly_pass_with_subway
  ) %>%
  print(n = Inf, width = Inf)

# Document monthly pass sources

commuter_monthly_pass_sources <- tribble(
  ~source, ~description, ~url,
  
  "MTA LIRR fare table",
  "Historical fares effective June 25 2024",
  "https://www.mta.info/document/118371",
  
  "MTA Board staff summary",
  "In-city railroad monthly pass fare pilot",
  "https://www.mta.info/document/138446",
  
  "New York State Senate",
  "2024 in-city commuter rail discount announcement",
  "https://www.nysenate.gov/newsroom/press-releases/2024/john-c-liu/state-legislators-celebrate-new-lirr-discount-program-state"
)

# Document monthly pass assumptions

commuter_monthly_pass_methodology <- tribble(
  ~parameter, ~value,
  
  "Fare reference period",
  "July-December 2024",
  
  "Destination",
  "Assumed Zone 1 destination on the same railroad",
  
  "Metro-North monthly pass",
  "Zone 2 to Zone 1 discounted fare of $180",
  
  "LIRR NYC monthly pass",
  "Zone 3 to Zone 1 discounted fare of $198",
  
  "LIRR suburban monthly pass",
  "Zone 4 to Zone 1 standard fare of $253",
  
  "Monthly pass discount",
  "Already incorporated into published fares",
  
  "Additional discount adjustment",
  "None",
  
  "Subway connection",
  "44 additional subway journeys per month",
  
  "Conventional ticket fares",
  "Applied to Bellerose instead of CityTicket",
  
  "Break-even calculation",
  "Monthly pass divided by individual fare rounded upward",
  
  "Travel behavior",
  "Illustrative commuting scenarios, not observed journeys",
  
  "Financial resilience",
  "To be calculated in subsequent sections"
)

# Validate monthly pass assignments

commuter_monthly_pass_validation <- tibble(
  census_tracts =
    nrow(commuter_pass_comparison),
  
  unique_geoids =
    n_distinct(commuter_pass_comparison$geoid),
  
  duplicate_geoids =
    sum(duplicated(commuter_pass_comparison$geoid)),
  
  missing_monthly_passes =
    sum(is.na(
      commuter_pass_comparison$monthly_pass_fare
    )),
  
  missing_offpeak_fares =
    sum(is.na(
      commuter_pass_comparison$offpeak_single_fare
    )),
  
  missing_peak_fares =
    sum(is.na(
      commuter_pass_comparison$peak_single_fare
    )),
  
  discounted_monthly_pass_tracts =
    sum(
      commuter_pass_comparison$discount_status ==
        "NYC discounted monthly pass"
    ),
  
  standard_monthly_pass_tracts =
    sum(
      commuter_pass_comparison$discount_status ==
        "Standard monthly pass"
    ),
  
  monthly_pass_cheaper_than_peak =
    sum(
      commuter_pass_comparison$monthly_pass_fare <
        commuter_pass_comparison$monthly_peak_tickets
    ),
  
  monthly_pass_cheaper_than_offpeak =
    sum(
      commuter_pass_comparison$monthly_pass_fare <
        commuter_pass_comparison$monthly_offpeak_tickets
    ),
  
  population =
    sum(commuter_pass_comparison$population)
)

commuter_monthly_pass_validation %>%
  print(width = Inf)

stopifnot(
  nrow(commuter_pass_comparison) == 77,
  
  !anyDuplicated(commuter_pass_comparison$geoid),
  
  nrow(commuter_monthly_pass_parameters) == 3,
  
  commuter_monthly_pass_validation$
    missing_monthly_passes == 0,
  
  commuter_monthly_pass_validation$
    missing_offpeak_fares == 0,
  
  commuter_monthly_pass_validation$
    missing_peak_fares == 0,
  
  commuter_monthly_pass_validation$
    discounted_monthly_pass_tracts == 76,
  
  commuter_monthly_pass_validation$
    standard_monthly_pass_tracts == 1,
  
  commuter_monthly_pass_validation$
    monthly_pass_cheaper_than_peak == 77,
  
  commuter_monthly_pass_validation$
    monthly_pass_cheaper_than_offpeak == 77,
  
  commuter_monthly_pass_validation$
    population == 232367
)

# Export historical fare parameters

write_csv(
  commuter_monthly_pass_parameters,
  "data_raw/commuter_monthly_pass_parameters_2024.csv"
)

write_csv(
  conventional_lirr_fare_parameters,
  "data_raw/conventional_lirr_fare_parameters_2024.csv"
)

# Export monthly pass indicators

write_csv(
  commuter_pass_comparison,
  "data_processed/nyc_commuter_pass_comparison.csv",
  na = ""
)

write_csv(
  commuter_monthly_pass_summary,
  "data_processed/nyc_commuter_monthly_pass_summary.csv"
)

write_csv(
  commuter_pass_savings_summary,
  "data_processed/nyc_commuter_pass_savings_summary.csv"
)

# Export documentation

write_csv(
  commuter_monthly_pass_sources,
  "references/commuter_monthly_pass_sources.csv"
)

write_csv(
  commuter_monthly_pass_methodology,
  "documentation/commuter_monthly_pass_methodology.csv"
)

write_csv(
  commuter_monthly_pass_validation,
  "documentation/commuter_monthly_pass_validation.csv"
)

message(
  "Historical monthly pass analysis completed."
)

# 4. Transportation expenditure scenarios -------------------

# Verify original miscellaneous expenditure formula

miscellaneous_formula_check <-
  tracts_supplementary %>%
  filter(affordability_eligible) %>%
  transmute(
    geoid,
    
    observed_misc_solo =
      monthly_miscellaneous_solo,
    
    observed_misc_shared =
      monthly_miscellaneous_shared,
    
    expected_misc_solo =
      (
        monthly_essential_before_transit_solo -
          monthly_miscellaneous_solo
      ) * miscellaneous_rate,
    
    expected_misc_shared =
      (
        monthly_essential_before_transit_shared -
          monthly_miscellaneous_shared
      ) * miscellaneous_rate,
    
    solo_difference =
      observed_misc_solo -
      expected_misc_solo,
    
    shared_difference =
      observed_misc_shared -
      expected_misc_shared
  )

miscellaneous_formula_validation <-
  miscellaneous_formula_check %>%
  summarise(
    census_tracts = n(),
    
    missing_solo =
      sum(is.na(solo_difference)),
    
    missing_shared =
      sum(is.na(shared_difference)),
    
    max_solo_difference =
      max(abs(solo_difference), na.rm = TRUE),
    
    max_shared_difference =
      max(abs(shared_difference), na.rm = TRUE),
    
    solo_formula_matches =
      sum(abs(solo_difference) < 0.01,
          na.rm = TRUE),
    
    shared_formula_matches =
      sum(abs(shared_difference) < 0.01,
          na.rm = TRUE)
  )

miscellaneous_formula_validation %>%
  print(width = Inf)

# Confirm original expenditure treatment

stopifnot(
  nrow(miscellaneous_formula_check) == 2175,
  
  miscellaneous_formula_validation$
    missing_solo == 0,
  
  miscellaneous_formula_validation$
    missing_shared == 0,
  
  miscellaneous_formula_validation$
    max_solo_difference < 0.01,
  
  miscellaneous_formula_validation$
    max_shared_difference < 0.01
)

# Preserve the original miscellaneous allowance

fare_miscellaneous_adjustment_rate <- 0

# Correct preliminary fare expenditure assumptions

commuter_fare_parameters <-
  commuter_fare_parameters %>%
  mutate(
    additional_miscellaneous =
      additional_monthly_fare *
      fare_miscellaneous_adjustment_rate,
    
    additional_monthly_expenditure =
      additional_monthly_fare +
      additional_miscellaneous
  )

commuter_fare_parameters %>%
  select(
    scenario,
    monthly_fare,
    additional_monthly_fare,
    additional_miscellaneous,
    additional_monthly_expenditure
  ) %>%
  print(n = Inf, width = Inf)

# Define transportation scenarios

transportation_scenario_lookup <- tribble(
  ~scenario_id, ~scenario, ~fare_product,
  ~subway_connection,
  
  "S0", "Subway baseline",
  "Subway", FALSE,
  
  "S1", "Off-peak tickets",
  "Off-peak tickets", FALSE,
  
  "S2", "Peak tickets",
  "Peak tickets", FALSE,
  
  "S3", "Monthly pass",
  "Monthly pass", FALSE,
  
  "S4", "Off-peak tickets and subway",
  "Off-peak tickets", TRUE,
  
  "S5", "Peak tickets and subway",
  "Peak tickets", TRUE,
  
  "S6", "Monthly pass and subway",
  "Monthly pass", TRUE
)

transportation_scenario_lookup %>%
  print(n = Inf, width = Inf)

# Prepare tract-specific fare inputs

commuter_scenario_inputs <-
  commuter_pass_comparison %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    
    nearest_commuter_station_id,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_zone,
    nearest_commuter_station_miles,
    
    cityticket_status,
    cityticket_eligible,
    discount_status,
    
    monthly_offpeak_tickets,
    monthly_peak_tickets,
    monthly_pass_fare
  )

# Create all seven scenarios for each tract

commuter_transportation_scenarios <-
  crossing(
    commuter_scenario_inputs,
    transportation_scenario_lookup
  ) %>%
  mutate(
    monthly_commuter_rail_cost = case_when(
      fare_product == "Subway" ~
        0,
      
      fare_product == "Off-peak tickets" ~
        monthly_offpeak_tickets,
      
      fare_product == "Peak tickets" ~
        monthly_peak_tickets,
      
      fare_product == "Monthly pass" ~
        monthly_pass_fare,
      
      TRUE ~ NA_real_
    ),
    
    monthly_subway_cost = if_else(
      scenario_id == "S0" |
        subway_connection,
      
      subway_fare_2024 * monthly_trips,
      
      0
    ),
    
    monthly_transportation_cost =
      monthly_commuter_rail_cost +
      monthly_subway_cost,
    
    annualized_transportation_cost =
      monthly_transportation_cost * 12,
    
    baseline_transportation_cost =
      subway_fare_2024 * monthly_trips,
    
    additional_transportation_cost =
      monthly_transportation_cost -
      baseline_transportation_cost,
    
    additional_miscellaneous_cost =
      additional_transportation_cost *
      fare_miscellaneous_adjustment_rate,
    
    additional_total_expenditure =
      additional_transportation_cost +
      additional_miscellaneous_cost,
    
    transportation_cost_ratio =
      monthly_transportation_cost /
      baseline_transportation_cost,
    
    transportation_cost_increase_pct =
      (transportation_cost_ratio - 1) * 100
  ) %>%
  arrange(geoid, scenario_id)

dim(commuter_transportation_scenarios)

# Summarize transportation costs by fare zone

commuter_transportation_cost_summary <-
  commuter_transportation_scenarios %>%
  group_by(
    nearest_commuter_mode,
    nearest_commuter_zone,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population),
    
    monthly_transportation_cost =
      mean(monthly_transportation_cost),
    
    annualized_transportation_cost =
      mean(annualized_transportation_cost),
    
    additional_monthly_cost =
      mean(additional_total_expenditure),
    
    transportation_cost_increase_pct =
      mean(transportation_cost_increase_pct),
    
    .groups = "drop"
  ) %>%
  arrange(
    nearest_commuter_mode,
    nearest_commuter_zone,
    scenario_id
  )

commuter_transportation_cost_summary %>%
  print(n = Inf, width = Inf)

# Prepare citywide scenario comparison for newly covered tracts

commuter_scenario_summary <-
  commuter_transportation_scenarios %>%
  group_by(
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population),
    
    minimum_monthly_cost =
      min(monthly_transportation_cost),
    
    mean_monthly_cost =
      mean(monthly_transportation_cost),
    
    median_monthly_cost =
      median(monthly_transportation_cost),
    
    maximum_monthly_cost =
      max(monthly_transportation_cost),
    
    mean_additional_monthly_cost =
      mean(additional_total_expenditure),
    
    mean_annualized_additional_cost =
      mean(additional_total_expenditure) * 12,
    
    .groups = "drop"
  )

commuter_scenario_summary %>%
  print(n = Inf, width = Inf)

# Prepare wide-format fare comparison

commuter_transportation_cost_wide <-
  commuter_transportation_scenarios %>%
  select(
    geoid,
    scenario_id,
    monthly_transportation_cost
  ) %>%
  pivot_wider(
    names_from = scenario_id,
    values_from = monthly_transportation_cost,
    names_prefix = "monthly_cost_"
  )

commuter_transportation_cost_wide %>%
  head(10) %>%
  print(width = Inf)

# Review selected neighborhood case studies

commuter_transportation_scenarios %>%
  filter(
    geoid %in% c(
      "36081065401",
      "36081068200",
      "36081161700",
      "36005038700",
      "36005038900"
    )
  ) %>%
  select(
    geoid,
    ntaname,
    nearest_commuter_station,
    scenario_id,
    scenario,
    monthly_transportation_cost,
    additional_total_expenditure
  ) %>%
  print(n = Inf, width = Inf)

# Validate transportation scenarios

commuter_scenario_counts <-
  commuter_transportation_scenarios %>%
  count(geoid, name = "scenarios")

commuter_scenario_validation <- tibble(
  total_records =
    nrow(commuter_transportation_scenarios),
  
  unique_geoids =
    n_distinct(
      commuter_transportation_scenarios$geoid
    ),
  
  unique_scenarios =
    n_distinct(
      commuter_transportation_scenarios$scenario_id
    ),
  
  duplicate_tract_scenarios =
    sum(duplicated(
      commuter_transportation_scenarios %>%
        select(geoid, scenario_id)
    )),
  
  tracts_with_seven_scenarios =
    sum(commuter_scenario_counts$scenarios == 7),
  
  missing_transportation_costs =
    sum(is.na(
      commuter_transportation_scenarios$
        monthly_transportation_cost
    )),
  
  negative_transportation_costs =
    sum(
      commuter_transportation_scenarios$
        monthly_transportation_cost < 0
    ),
  
  baseline_cost_matches =
    sum(
      commuter_transportation_scenarios$
        scenario_id == "S0" &
        abs(
          commuter_transportation_scenarios$
            monthly_transportation_cost -
            127.60
        ) < 0.01
    ),
  
  miscellaneous_adjustment_records =
    sum(
      commuter_transportation_scenarios$
        additional_miscellaneous_cost != 0
    )
)

commuter_scenario_validation %>%
  print(width = Inf)

stopifnot(
  nrow(commuter_transportation_scenarios) == 539,
  
  nrow(commuter_transportation_cost_wide) == 77,
  
  commuter_scenario_validation$
    unique_geoids == 77,
  
  commuter_scenario_validation$
    unique_scenarios == 7,
  
  commuter_scenario_validation$
    duplicate_tract_scenarios == 0,
  
  commuter_scenario_validation$
    tracts_with_seven_scenarios == 77,
  
  commuter_scenario_validation$
    missing_transportation_costs == 0,
  
  commuter_scenario_validation$
    negative_transportation_costs == 0,
  
  commuter_scenario_validation$
    baseline_cost_matches == 77,
  
  commuter_scenario_validation$
    miscellaneous_adjustment_records == 0
)

# Update analytical assumptions

commuter_affordability_parameters <-
  commuter_affordability_parameters %>%
  mutate(
    value = case_when(
      parameter == "Miscellaneous expenditure rate" ~
        "10% of modeled non-transportation essential expenses",
      
      parameter == "CityTicket eligibility" ~
        "Verified for stations serving newly covered tracts",
      
      parameter == "Monthly commuter rail passes" ~
        "July-December 2024 fare parameters",
      
      TRUE ~ value
    )
  ) %>%
  bind_rows(
    tibble(
      parameter = c(
        "Fare miscellaneous adjustment",
        "Transportation scenarios",
        "Monthly pass destination",
        "Annualized transportation costs"
      ),
      
      value = c(
        "None; original miscellaneous allowance preserved",
        "Seven tract-specific fare scenarios",
        "Assumed Zone 1 destination",
        "Monthly scenario cost multiplied by 12"
      )
    )
  ) %>%
  distinct(parameter, .keep_all = TRUE)

# Export corrected preliminary fare parameters

write_csv(
  commuter_fare_parameters,
  "data_raw/commuter_rail_fare_parameters_2024.csv"
)

# Export transportation scenarios

write_csv(
  transportation_scenario_lookup,
  "data_processed/transportation_scenario_lookup.csv"
)

write_csv(
  commuter_transportation_scenarios,
  "data_processed/nyc_commuter_transportation_scenarios.csv"
)

write_csv(
  commuter_transportation_cost_summary,
  "data_processed/nyc_commuter_transportation_cost_summary.csv"
)

write_csv(
  commuter_scenario_summary,
  "data_processed/nyc_commuter_scenario_summary.csv"
)

write_csv(
  commuter_transportation_cost_wide,
  "data_processed/nyc_commuter_transportation_cost_wide.csv"
)

# Export validation documentation

write_csv(
  miscellaneous_formula_validation,
  "documentation/miscellaneous_formula_validation.csv"
)

write_csv(
  commuter_scenario_validation,
  "documentation/commuter_scenario_validation.csv"
)

write_csv(
  commuter_affordability_parameters,
  "documentation/commuter_affordability_parameters.csv"
)

message("Transportation expenditure scenarios completed.")

# 5. Recalculate solo and shared housing budgets -------------

# Prepare original financial indicators

commuter_budget_inputs <-
  tracts_supplementary %>%
  filter(newly_covered_by_commuter_rail) %>%
  select(
    geoid,
    affordability_eligible,
    monthly_net_earnings,
    monthly_subway_fare,
    
    monthly_essential_before_transit_solo,
    monthly_essential_before_transit_shared,
    
    monthly_miscellaneous_solo,
    monthly_miscellaneous_shared,
    
    monthly_residual_before_transit_solo,
    monthly_residual_before_transit_shared,
    
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared
  )

dim(commuter_budget_inputs)

# Convert housing budgets to long format

commuter_housing_budgets <-
  commuter_budget_inputs %>%
  pivot_longer(
    cols = matches("_(solo|shared)$"),
    names_to = c(".value", "housing"),
    names_pattern = "(.*)_(solo|shared)$"
  ) %>%
  mutate(
    housing = recode(
      housing,
      solo = "Solo housing",
      shared = "Shared housing"
    )
  )

dim(commuter_housing_budgets)

# Integrate transportation and housing scenarios

commuter_financial_scenarios <-
  commuter_transportation_scenarios %>%
  left_join(
    commuter_housing_budgets,
    by = "geoid",
    relationship = "many-to-many"
  ) %>%
  mutate(
    scenario_essential_expenditure =
      monthly_essential_before_transit +
      monthly_transportation_cost,
    
    scenario_monthly_residual =
      monthly_net_earnings -
      scenario_essential_expenditure,
    
    scenario_residual_alternative =
      monthly_residual_after_transit -
      additional_total_expenditure,
    
    residual_calculation_difference =
      scenario_monthly_residual -
      scenario_residual_alternative,
    
    scenario_residual_change =
      scenario_monthly_residual -
      monthly_residual_after_transit,
    
    scenario_annualized_residual =
      scenario_monthly_residual * 12,
    
    scenario_after_tax_fare_burden_pct =
      if_else(
        monthly_net_earnings > 0,
        monthly_transportation_cost /
          monthly_net_earnings * 100,
        NA_real_
      ),
    
    scenario_residual_fare_burden_pct =
      if_else(
        monthly_residual_before_transit > 0,
        monthly_transportation_cost /
          monthly_residual_before_transit * 100,
        NA_real_
      ),
    
    baseline_financial_deficit =
      monthly_residual_after_transit < 0,
    
    scenario_financial_deficit =
      scenario_monthly_residual < 0,
    
    newly_created_financial_deficit =
      !baseline_financial_deficit &
      scenario_financial_deficit,
    
    scenario_budget_status = case_when(
      is.na(scenario_monthly_residual) ~
        NA_character_,
      
      monthly_residual_before_transit < 0 ~
        "Existing deficit",
      
      scenario_monthly_residual < 0 ~
        "Transportation-induced deficit",
      
      TRUE ~ "Balanced budget"
    )
  ) %>%
  arrange(
    geoid,
    housing,
    scenario_id
  )

dim(commuter_financial_scenarios)

# Review financial data availability

commuter_financial_availability <-
  commuter_financial_scenarios %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    available_budgets =
      sum(!is.na(scenario_monthly_residual)),
    
    missing_budgets =
      sum(is.na(scenario_monthly_residual)),
    
    population =
      sum(population),
    
    population_with_budget_data =
      sum(
        population[
          !is.na(scenario_monthly_residual)
        ]
      ),
    
    .groups = "drop"
  )

commuter_financial_availability %>%
  print(n = Inf, width = Inf)

# Summarize financial outcomes

commuter_financial_summary <-
  commuter_financial_scenarios %>%
  filter(!is.na(scenario_monthly_residual)) %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population),
    
    mean_monthly_net_earnings =
      mean(monthly_net_earnings),
    
    mean_transportation_cost =
      mean(monthly_transportation_cost),
    
    mean_essential_expenditure =
      mean(scenario_essential_expenditure),
    
    mean_monthly_residual =
      mean(scenario_monthly_residual),
    
    median_monthly_residual =
      median(scenario_monthly_residual),
    
    minimum_monthly_residual =
      min(scenario_monthly_residual),
    
    maximum_monthly_residual =
      max(scenario_monthly_residual),
    
    mean_residual_change =
      mean(scenario_residual_change),
    
    median_after_tax_fare_burden_pct =
      median(
        scenario_after_tax_fare_burden_pct,
        na.rm = TRUE
      ),
    
    financial_deficit_tracts =
      sum(scenario_financial_deficit),
    
    financial_deficit_pct =
      mean(scenario_financial_deficit) * 100,
    
    newly_created_deficits =
      sum(newly_created_financial_deficit),
    
    .groups = "drop"
  )

commuter_financial_summary %>%
  print(n = Inf, width = Inf)

# Summarize financial outcomes by borough

commuter_borough_financial_summary <-
  commuter_financial_scenarios %>%
  filter(!is.na(scenario_monthly_residual)) %>%
  group_by(
    boroname,
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    population =
      sum(population),
    
    mean_transportation_cost =
      mean(monthly_transportation_cost),
    
    mean_monthly_residual =
      mean(scenario_monthly_residual),
    
    median_monthly_residual =
      median(scenario_monthly_residual),
    
    financial_deficit_tracts =
      sum(scenario_financial_deficit),
    
    financial_deficit_pct =
      mean(scenario_financial_deficit) * 100,
    
    newly_created_deficits =
      sum(newly_created_financial_deficit),
    
    .groups = "drop"
  )

commuter_borough_financial_summary %>%
  print(n = Inf, width = Inf)

# Summarize budget status

commuter_budget_status_summary <-
  commuter_financial_scenarios %>%
  filter(!is.na(scenario_budget_status)) %>%
  count(
    housing,
    scenario_id,
    scenario,
    scenario_budget_status,
    name = "census_tracts"
  ) %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  mutate(
    percentage =
      census_tracts /
      sum(census_tracts) * 100
  ) %>%
  ungroup()

commuter_budget_status_summary %>%
  print(n = Inf, width = Inf)

# Prepare wide-format residual income indicators

commuter_residual_income_wide <-
  commuter_financial_scenarios %>%
  mutate(
    housing_id = if_else(
      housing == "Solo housing",
      "solo",
      "shared"
    )
  ) %>%
  select(
    geoid,
    housing_id,
    scenario_id,
    scenario_monthly_residual
  ) %>%
  pivot_wider(
    names_from = c(
      housing_id,
      scenario_id
    ),
    
    values_from =
      scenario_monthly_residual,
    
    names_glue =
      "monthly_residual_{housing_id}_{scenario_id}"
  )

dim(commuter_residual_income_wide)

# Review selected neighborhood case studies

commuter_financial_case_studies <-
  commuter_financial_scenarios %>%
  filter(
    geoid %in% c(
      "36081065401",
      "36081068200",
      "36081161700",
      "36005038700",
      "36005038900"
    )
  ) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    nearest_commuter_station,
    housing,
    scenario_id,
    scenario,
    monthly_net_earnings,
    monthly_transportation_cost,
    monthly_residual_after_transit,
    scenario_monthly_residual,
    scenario_residual_change,
    scenario_after_tax_fare_burden_pct,
    scenario_budget_status
  )

commuter_financial_case_studies %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Validate original baseline budgets

commuter_baseline_validation <-
  commuter_financial_scenarios %>%
  filter(scenario_id == "S0") %>%
  group_by(housing) %>%
  summarise(
    census_tracts = n(),
    
    available_budgets =
      sum(!is.na(scenario_monthly_residual)),
    
    matching_baseline_budgets =
      sum(
        abs(
          scenario_monthly_residual -
            monthly_residual_after_transit
        ) < 0.01,
        na.rm = TRUE
      ),
    
    maximum_baseline_difference =
      max(
        abs(
          scenario_monthly_residual -
            monthly_residual_after_transit
        ),
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

commuter_baseline_validation %>%
  print(width = Inf)

# Validate scenario calculations

commuter_financial_validation <- tibble(
  total_records =
    nrow(commuter_financial_scenarios),
  
  unique_geoids =
    n_distinct(commuter_financial_scenarios$geoid),
  
  housing_arrangements =
    n_distinct(commuter_financial_scenarios$housing),
  
  transportation_scenarios =
    n_distinct(commuter_financial_scenarios$scenario_id),
  
  duplicate_records =
    sum(duplicated(
      commuter_financial_scenarios %>%
        select(
          geoid,
          housing,
          scenario_id
        )
    )),
  
  available_budgets =
    sum(!is.na(
      commuter_financial_scenarios$
        scenario_monthly_residual
    )),
  
  missing_budgets =
    sum(is.na(
      commuter_financial_scenarios$
        scenario_monthly_residual
    )),
  
  maximum_calculation_difference =
    max(
      abs(
        commuter_financial_scenarios$
          residual_calculation_difference
      ),
      na.rm = TRUE
    ),
  
  unexpected_residual_increases =
    sum(
      commuter_financial_scenarios$
        scenario_residual_change > 0.01,
      na.rm = TRUE
    ),
  
  baseline_missingness_mismatches =
    sum(
      is.na(
        commuter_financial_scenarios$
          scenario_monthly_residual
      ) !=
        is.na(
          commuter_financial_scenarios$
            monthly_residual_after_transit
        )
    )
)

commuter_financial_validation %>%
  print(width = Inf)

stopifnot(
  nrow(commuter_financial_scenarios) == 1078,
  
  nrow(commuter_housing_budgets) == 154,
  
  nrow(commuter_residual_income_wide) == 77,
  
  commuter_financial_validation$
    unique_geoids == 77,
  
  commuter_financial_validation$
    housing_arrangements == 2,
  
  commuter_financial_validation$
    transportation_scenarios == 7,
  
  commuter_financial_validation$
    duplicate_records == 0,
  
  commuter_financial_validation$
    available_budgets == 1064,
  
  commuter_financial_validation$
    missing_budgets == 14,
  
  commuter_financial_validation$
    maximum_calculation_difference < 0.01,
  
  commuter_financial_validation$
    unexpected_residual_increases == 0,
  
  commuter_financial_validation$
    baseline_missingness_mismatches == 0,
  
  all(
    commuter_baseline_validation$
      matching_baseline_budgets == 76
  ),
  
  all(
    commuter_baseline_validation$
      maximum_baseline_difference < 0.01
  )
)

# Export financial scenario datasets

write_csv(
  commuter_financial_scenarios,
  "data_processed/nyc_commuter_financial_scenarios.csv",
  na = ""
)

write_csv(
  commuter_financial_summary,
  "data_processed/nyc_commuter_financial_summary.csv",
  na = ""
)

write_csv(
  commuter_borough_financial_summary,
  "data_processed/nyc_commuter_borough_financial_summary.csv",
  na = ""
)

write_csv(
  commuter_budget_status_summary,
  "data_processed/nyc_commuter_budget_status_summary.csv"
)

write_csv(
  commuter_residual_income_wide,
  "data_processed/nyc_commuter_residual_income_wide.csv",
  na = ""
)

write_csv(
  commuter_financial_case_studies,
  "data_processed/nyc_commuter_financial_case_studies.csv",
  na = ""
)

# Export validation documentation

write_csv(
  commuter_financial_availability,
  "documentation/commuter_financial_availability.csv"
)

write_csv(
  commuter_baseline_validation,
  "documentation/commuter_baseline_validation.csv"
)

write_csv(
  commuter_financial_validation,
  "documentation/commuter_financial_validation.csv"
)

message("Solo and shared housing budget analysis completed.")

# 6. Potential savings and financial resilience -------------

# Correct population availability summary

commuter_financial_availability <-
  commuter_financial_scenarios %>%
  mutate(
    valid_budget =
      !is.na(scenario_monthly_residual) &
      !is.na(monthly_net_earnings) &
      monthly_net_earnings > 0
  ) %>%
  group_by(housing, scenario_id, scenario) %>%
  summarise(
    census_tracts = n(),
    available_budgets = sum(valid_budget),
    missing_budgets = sum(!valid_budget),
    
    population_with_budget_data =
      sum(population[valid_budget]),
    
    population_without_budget_data =
      sum(population[!valid_budget]),
    
    total_population = sum(population),
    
    .groups = "drop"
  ) %>%
  rename(population = total_population) %>%
  relocate(
    population,
    .before = population_with_budget_data
  )

commuter_financial_availability %>%
  print(n = Inf, width = Inf)

# Inspect excluded census tracts

commuter_financial_scenarios %>%
  filter(
    is.na(scenario_monthly_residual) |
      is.na(monthly_net_earnings) |
      monthly_net_earnings <= 0
  ) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    monthly_net_earnings,
    scenario_monthly_residual
  ) %>%
  distinct() %>%
  print(n = Inf, width = Inf)

# Validate population availability

stopifnot(
  nrow(commuter_financial_availability) == 14,
  
  all(
    commuter_financial_availability$
      census_tracts == 77
  ),
  
  all(
    commuter_financial_availability$
      available_budgets == 76
  ),
  
  all(
    commuter_financial_availability$
      missing_budgets == 1
  ),
  
  all(
    commuter_financial_availability$
      population == 232367
  ),
  
  all(
    commuter_financial_availability$
      population_with_budget_data == 231922
  ),
  
  all(
    commuter_financial_availability$
      population_without_budget_data == 445
  ),
  
  all(
    commuter_financial_availability$
      population_with_budget_data +
      commuter_financial_availability$
      population_without_budget_data ==
      commuter_financial_availability$
      population
  )
)

message("Population availability validation passed.")

# Prepare citywide baseline housing budgets

citywide_resilience_inputs <-
  tracts_supplementary %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    affordability_eligible,
    monthly_net_earnings,
    monthly_subway_fare,
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared
  ) %>%
  pivot_longer(
    cols = matches("_(solo|shared)$"),
    names_to = c(".value", "housing"),
    names_pattern = "(.*)_(solo|shared)$"
  ) %>%
  mutate(
    housing = recode(
      housing,
      solo = "Solo housing",
      shared = "Shared housing"
    ),
    
    scenario_id = "S0",
    
    scenario = "Subway baseline",
    
    monthly_transportation_cost =
      monthly_subway_fare,
    
    scenario_monthly_residual =
      monthly_residual_after_transit
  )

dim(citywide_resilience_inputs)

# Define financial resilience calculations

calculate_financial_resilience <- function(data) {
  
  data %>%
    mutate(
      potential_monthly_savings =
        pmax(scenario_monthly_residual, 0),
      
      potential_annual_savings =
        potential_monthly_savings * 12,
      
      monthly_budget_shortfall =
        pmax(-scenario_monthly_residual, 0),
      
      annualized_budget_shortfall =
        monthly_budget_shortfall * 12,
      
      signed_residual_rate_pct =
        if_else(
          monthly_net_earnings > 0,
          scenario_monthly_residual /
            monthly_net_earnings * 100,
          NA_real_
        ),
      
      potential_savings_rate_pct =
        if_else(
          monthly_net_earnings > 0,
          potential_monthly_savings /
            monthly_net_earnings * 100,
          NA_real_
        ),
      
      financial_resilience_category = case_when(
        is.na(signed_residual_rate_pct) ~
          NA_character_,
        
        signed_residual_rate_pct < 0 ~
          "Financial deficit",
        
        signed_residual_rate_pct < 5 ~
          "Severe financial vulnerability",
        
        signed_residual_rate_pct < 10 ~
          "Limited financial resilience",
        
        signed_residual_rate_pct < 20 ~
          "Moderate financial resilience",
        
        TRUE ~
          "Greater financial resilience"
      ),
      
      financial_resilience_category = factor(
        financial_resilience_category,
        levels = c(
          "Financial deficit",
          "Severe financial vulnerability",
          "Limited financial resilience",
          "Moderate financial resilience",
          "Greater financial resilience"
        ),
        ordered = TRUE
      ),
      
      meets_5pct_savings =
        signed_residual_rate_pct >= 5,
      
      meets_10pct_savings =
        signed_residual_rate_pct >= 10,
      
      meets_20pct_savings =
        signed_residual_rate_pct >= 20
    )
}

# Calculate citywide baseline resilience

citywide_financial_resilience <-
  citywide_resilience_inputs %>%
  calculate_financial_resilience()

dim(citywide_financial_resilience)

# Calculate commuter rail scenario resilience

commuter_financial_resilience <-
  commuter_financial_scenarios %>%
  calculate_financial_resilience()

dim(commuter_financial_resilience)

# Summarize citywide baseline resilience

citywide_resilience_summary <-
  citywide_financial_resilience %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(housing) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(population),
    
    median_monthly_residual =
      median(scenario_monthly_residual),
    
    median_potential_monthly_savings =
      median(potential_monthly_savings),
    
    median_potential_annual_savings =
      median(potential_annual_savings),
    
    median_savings_rate_pct =
      median(potential_savings_rate_pct),
    
    financial_deficit_tracts =
      sum(signed_residual_rate_pct < 0),
    
    below_5pct_tracts =
      sum(!meets_5pct_savings),
    
    below_10pct_tracts =
      sum(!meets_10pct_savings),
    
    below_20pct_tracts =
      sum(!meets_20pct_savings),
    
    meets_5pct_pct =
      mean(meets_5pct_savings) * 100,
    
    meets_10pct_pct =
      mean(meets_10pct_savings) * 100,
    
    meets_20pct_pct =
      mean(meets_20pct_savings) * 100,
    
    .groups = "drop"
  )

citywide_resilience_summary %>%
  print(n = Inf, width = Inf)

# Summarize citywide resilience categories

citywide_resilience_distribution <-
  citywide_financial_resilience %>%
  filter(!is.na(financial_resilience_category)) %>%
  count(
    housing,
    financial_resilience_category,
    name = "census_tracts",
    .drop = FALSE
  ) %>%
  group_by(housing) %>%
  mutate(
    percentage =
      census_tracts / sum(census_tracts) * 100
  ) %>%
  ungroup()

citywide_resilience_distribution %>%
  print(n = Inf, width = Inf)

# Summarize commuter rail savings outcomes

commuter_resilience_summary <-
  commuter_financial_resilience %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(housing, scenario_id, scenario) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(population),
    
    mean_monthly_residual =
      mean(scenario_monthly_residual),
    
    median_monthly_residual =
      median(scenario_monthly_residual),
    
    mean_potential_monthly_savings =
      mean(potential_monthly_savings),
    
    median_potential_monthly_savings =
      median(potential_monthly_savings),
    
    median_potential_annual_savings =
      median(potential_annual_savings),
    
    median_signed_residual_rate_pct =
      median(signed_residual_rate_pct),
    
    median_savings_rate_pct =
      median(potential_savings_rate_pct),
    
    financial_deficit_tracts =
      sum(signed_residual_rate_pct < 0),
    
    below_5pct_tracts =
      sum(!meets_5pct_savings),
    
    below_10pct_tracts =
      sum(!meets_10pct_savings),
    
    below_20pct_tracts =
      sum(!meets_20pct_savings),
    
    meets_5pct_pct =
      mean(meets_5pct_savings) * 100,
    
    meets_10pct_pct =
      mean(meets_10pct_savings) * 100,
    
    meets_20pct_pct =
      mean(meets_20pct_savings) * 100,
    
    .groups = "drop"
  )

commuter_resilience_summary %>%
  print(n = Inf, width = Inf)

# Summarize resilience category distributions

commuter_resilience_distribution <-
  commuter_financial_resilience %>%
  filter(!is.na(financial_resilience_category)) %>%
  count(
    housing,
    scenario_id,
    scenario,
    financial_resilience_category,
    name = "census_tracts",
    .drop = FALSE
  ) %>%
  group_by(housing, scenario_id, scenario) %>%
  mutate(
    percentage =
      census_tracts / sum(census_tracts) * 100
  ) %>%
  ungroup()

commuter_resilience_distribution %>%
  print(n = Inf, width = Inf)

# Summarize resilience by borough

commuter_borough_resilience_summary <-
  commuter_financial_resilience %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(
    boroname,
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(population),
    
    median_potential_monthly_savings =
      median(potential_monthly_savings),
    
    median_potential_annual_savings =
      median(potential_annual_savings),
    
    median_savings_rate_pct =
      median(potential_savings_rate_pct),
    
    financial_deficit_pct =
      mean(signed_residual_rate_pct < 0) * 100,
    
    below_5pct_pct =
      mean(!meets_5pct_savings) * 100,
    
    below_10pct_pct =
      mean(!meets_10pct_savings) * 100,
    
    below_20pct_pct =
      mean(!meets_20pct_savings) * 100,
    
    .groups = "drop"
  )

commuter_borough_resilience_summary %>%
  print(n = Inf, width = Inf)

# Identify balanced but financially vulnerable budgets

commuter_balanced_vulnerability_summary <-
  commuter_financial_resilience %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(housing, scenario_id, scenario) %>%
  summarise(
    census_tracts = n(),
    
    balanced_budgets =
      sum(scenario_monthly_residual >= 0),
    
    balanced_below_5pct =
      sum(
        scenario_monthly_residual >= 0 &
          signed_residual_rate_pct < 5
      ),
    
    balanced_below_10pct =
      sum(
        scenario_monthly_residual >= 0 &
          signed_residual_rate_pct < 10
      ),
    
    balanced_below_20pct =
      sum(
        scenario_monthly_residual >= 0 &
          signed_residual_rate_pct < 20
      ),
    
    balanced_below_5pct_pct =
      if_else(
        balanced_budgets > 0,
        balanced_below_5pct /
          balanced_budgets * 100,
        NA_real_
      ),
    
    balanced_below_10pct_pct =
      if_else(
        balanced_budgets > 0,
        balanced_below_10pct /
          balanced_budgets * 100,
        NA_real_
      ),
    
    balanced_below_20pct_pct =
      if_else(
        balanced_budgets > 0,
        balanced_below_20pct /
          balanced_budgets * 100,
        NA_real_
      ),
    
    .groups = "drop"
  )

commuter_balanced_vulnerability_summary %>%
  print(n = Inf, width = Inf)

# Review neighborhood case studies

commuter_resilience_case_studies <-
  commuter_financial_resilience %>%
  filter(
    geoid %in% c(
      "36081065401",
      "36081068200",
      "36081161700",
      "36005038700",
      "36005038900"
    )
  ) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    nearest_commuter_station,
    housing,
    scenario_id,
    scenario,
    monthly_net_earnings,
    monthly_transportation_cost,
    scenario_monthly_residual,
    potential_monthly_savings,
    potential_annual_savings,
    potential_savings_rate_pct,
    monthly_budget_shortfall,
    financial_resilience_category,
    meets_5pct_savings,
    meets_10pct_savings,
    meets_20pct_savings
  )

commuter_resilience_case_studies %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Validate citywide baseline agreement

citywide_commuter_baseline_check <-
  commuter_financial_resilience %>%
  filter(scenario_id == "S0") %>%
  select(
    geoid,
    housing,
    
    commuter_savings =
      potential_monthly_savings,
    
    commuter_category =
      financial_resilience_category
  ) %>%
  left_join(
    citywide_financial_resilience %>%
      select(
        geoid,
        housing,
        
        citywide_savings =
          potential_monthly_savings,
        
        citywide_category =
          financial_resilience_category
      ),
    by = c("geoid", "housing"),
    relationship = "one-to-one"
  )

# Validate financial resilience calculations

financial_resilience_validation <- tibble(
  citywide_records =
    nrow(citywide_financial_resilience),
  
  citywide_valid_budgets =
    sum(!is.na(
      citywide_financial_resilience$
        financial_resilience_category
    )),
  
  commuter_records =
    nrow(commuter_financial_resilience),
  
  commuter_valid_budgets =
    sum(!is.na(
      commuter_financial_resilience$
        financial_resilience_category
    )),
  
  commuter_missing_budgets =
    sum(is.na(
      commuter_financial_resilience$
        financial_resilience_category
    )),
  
  negative_potential_savings =
    sum(
      commuter_financial_resilience$
        potential_monthly_savings < 0,
      na.rm = TRUE
    ),
  
  deficit_with_positive_savings =
    sum(
      commuter_financial_resilience$
        scenario_monthly_residual < 0 &
        commuter_financial_resilience$
        potential_monthly_savings > 0,
      na.rm = TRUE
    ),
  
  baseline_savings_difference =
    max(
      abs(
        citywide_commuter_baseline_check$
          commuter_savings -
          citywide_commuter_baseline_check$
          citywide_savings
      ),
      na.rm = TRUE
    ),
  
  baseline_category_mismatches =
    sum(
      citywide_commuter_baseline_check$
        commuter_category !=
        citywide_commuter_baseline_check$
        citywide_category,
      na.rm = TRUE
    ),
  
  baseline_missingness_mismatches =
    sum(
      is.na(
        citywide_commuter_baseline_check$
          commuter_category
      ) !=
        is.na(
          citywide_commuter_baseline_check$
            citywide_category
        )
    )
)

financial_resilience_validation %>%
  print(width = Inf)

# Validate category distributions

resilience_distribution_check <-
  commuter_resilience_distribution %>%
  group_by(housing, scenario_id) %>%
  summarise(
    census_tracts = sum(census_tracts),
    total_percentage = sum(percentage),
    .groups = "drop"
  )

resilience_distribution_check %>%
  print(n = Inf, width = Inf)

# Validate citywide category distributions

citywide_resilience_distribution_check <-
  citywide_resilience_distribution %>%
  group_by(housing) %>%
  summarise(
    census_tracts = sum(census_tracts),
    total_percentage = sum(percentage),
    .groups = "drop"
  )

citywide_resilience_distribution_check %>%
  print(n = Inf, width = Inf)

# Validate scenario population agreement

commuter_resilience_population_check <-
  commuter_resilience_summary %>%
  select(
    housing,
    scenario_id,
    scenario,
    census_tracts,
    population
  ) %>%
  left_join(
    commuter_financial_availability %>%
      select(
        housing,
        scenario_id,
        available_budgets,
        population_with_budget_data
      ),
    by = c("housing", "scenario_id"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    tract_count_match =
      census_tracts == available_budgets,
    
    population_match =
      population == population_with_budget_data
  )

commuter_resilience_population_check %>%
  print(n = Inf, width = Inf)

# Complete final validation

stopifnot(
  nrow(citywide_financial_resilience) == 4650,
  
  nrow(commuter_financial_resilience) == 1078,
  
  nrow(citywide_resilience_summary) == 2,
  
  nrow(citywide_resilience_distribution) == 10,
  
  nrow(commuter_resilience_summary) == 14,
  
  nrow(commuter_resilience_distribution) == 70,
  
  nrow(commuter_borough_resilience_summary) == 28,
  
  nrow(commuter_balanced_vulnerability_summary) == 14,
  
  nrow(commuter_resilience_population_check) == 14,
  
  nrow(citywide_commuter_baseline_check) == 154,
  
  financial_resilience_validation$
    citywide_valid_budgets == 4350,
  
  financial_resilience_validation$
    commuter_valid_budgets == 1064,
  
  financial_resilience_validation$
    commuter_missing_budgets == 14,
  
  financial_resilience_validation$
    negative_potential_savings == 0,
  
  financial_resilience_validation$
    deficit_with_positive_savings == 0,
  
  financial_resilience_validation$
    baseline_savings_difference < 0.01,
  
  financial_resilience_validation$
    baseline_category_mismatches == 0,
  
  financial_resilience_validation$
    baseline_missingness_mismatches == 0,
  
  all(
    resilience_distribution_check$
      census_tracts == 76
  ),
  
  all(
    abs(
      resilience_distribution_check$
        total_percentage - 100
    ) < 0.01
  ),
  
  all(
    citywide_resilience_distribution_check$
      census_tracts == 2175
  ),
  
  all(
    abs(
      citywide_resilience_distribution_check$
        total_percentage - 100
    ) < 0.01
  ),
  
  all(
    commuter_financial_availability$
      population_with_budget_data == 231922
  ),
  
  all(
    commuter_financial_availability$
      population_without_budget_data == 445
  ),
  
  all(
    commuter_resilience_population_check$
      tract_count_match
  ),
  
  all(
    commuter_resilience_population_check$
      population_match
  )
)

message("All financial resilience validation checks passed.")

# Export citywide financial resilience datasets

write_csv(
  citywide_financial_resilience,
  "data_processed/nyc_citywide_financial_resilience.csv",
  na = ""
)

write_csv(
  citywide_resilience_summary,
  "data_processed/nyc_citywide_resilience_summary.csv"
)

write_csv(
  citywide_resilience_distribution,
  "data_processed/nyc_citywide_resilience_distribution.csv"
)

# Export commuter rail financial resilience datasets

write_csv(
  commuter_financial_resilience,
  "data_processed/nyc_commuter_financial_resilience.csv",
  na = ""
)

write_csv(
  commuter_resilience_summary,
  "data_processed/nyc_commuter_resilience_summary.csv"
)

write_csv(
  commuter_resilience_distribution,
  "data_processed/nyc_commuter_resilience_distribution.csv"
)

write_csv(
  commuter_borough_resilience_summary,
  "data_processed/nyc_commuter_borough_resilience_summary.csv"
)

write_csv(
  commuter_balanced_vulnerability_summary,
  "data_processed/nyc_commuter_balanced_vulnerability_summary.csv"
)

write_csv(
  commuter_resilience_case_studies,
  "data_processed/nyc_commuter_resilience_case_studies.csv",
  na = ""
)

# Export validation documentation

write_csv(
  commuter_financial_availability,
  "documentation/commuter_financial_availability.csv"
)

write_csv(
  financial_resilience_validation,
  "documentation/financial_resilience_validation.csv"
)

write_csv(
  resilience_distribution_check,
  "documentation/resilience_distribution_check.csv"
)

write_csv(
  citywide_resilience_distribution_check,
  "documentation/citywide_resilience_distribution_check.csv"
)

write_csv(
  commuter_resilience_population_check,
  "documentation/commuter_resilience_population_check.csv"
)

message("Potential savings and financial resilience analysis completed.")

# 7. Additional deficits and savings shortfalls ------------

# Define additional income requirements

calculate_income_requirements <- function(data) {
  
  data %>%
    mutate(
      additional_income_balance =
        pmax(-scenario_monthly_residual, 0),
      
      additional_income_5pct =
        if_else(
          monthly_net_earnings > 0,
          pmax(
            (0.05 * monthly_net_earnings -
               scenario_monthly_residual) / 0.95,
            0
          ),
          NA_real_
        ),
      
      additional_income_10pct =
        if_else(
          monthly_net_earnings > 0,
          pmax(
            (0.10 * monthly_net_earnings -
               scenario_monthly_residual) / 0.90,
            0
          ),
          NA_real_
        ),
      
      additional_income_20pct =
        if_else(
          monthly_net_earnings > 0,
          pmax(
            (0.20 * monthly_net_earnings -
               scenario_monthly_residual) / 0.80,
            0
          ),
          NA_real_
        ),
      
      annual_income_balance =
        additional_income_balance * 12,
      
      annual_income_5pct =
        additional_income_5pct * 12,
      
      annual_income_10pct =
        additional_income_10pct * 12,
      
      annual_income_20pct =
        additional_income_20pct * 12
    )
}

# Calculate citywide income requirements

citywide_income_requirements <-
  citywide_financial_resilience %>%
  calculate_income_requirements()

dim(citywide_income_requirements)

# Calculate commuter income requirements

commuter_income_requirements <-
  commuter_financial_resilience %>%
  calculate_income_requirements()

dim(commuter_income_requirements)

# Prepare subway baseline comparison

commuter_resilience_baseline <-
  commuter_income_requirements %>%
  filter(scenario_id == "S0") %>%
  select(
    geoid,
    housing,
    baseline_transportation_cost =
      monthly_transportation_cost,
    baseline_monthly_residual =
      scenario_monthly_residual,
    baseline_potential_savings =
      potential_monthly_savings,
    baseline_savings_rate_pct =
      potential_savings_rate_pct,
    baseline_budget_shortfall =
      monthly_budget_shortfall,
    baseline_resilience_category =
      financial_resilience_category,
    baseline_meets_5pct =
      meets_5pct_savings,
    baseline_meets_10pct =
      meets_10pct_savings,
    baseline_meets_20pct =
      meets_20pct_savings,
    baseline_income_5pct =
      additional_income_5pct,
    baseline_income_10pct =
      additional_income_10pct,
    baseline_income_20pct =
      additional_income_20pct
  )

dim(commuter_resilience_baseline)

# Identify overlapping baseline columns

baseline_join_keys <- c("geoid", "housing")

baseline_overlap <- intersect(
  names(commuter_income_requirements),
  names(commuter_resilience_baseline)
)

baseline_overlap <- setdiff(
  baseline_overlap,
  baseline_join_keys
)

print(baseline_overlap)

# Remove overlapping baseline columns

commuter_income_clean <-
  commuter_income_requirements %>%
  select(-any_of(baseline_overlap))

# Validate join keys

stopifnot(
  nrow(commuter_resilience_baseline) == 154,
  
  !anyDuplicated(
    commuter_resilience_baseline %>%
      select(geoid, housing)
  ),
  
  length(
    setdiff(
      intersect(
        names(commuter_income_clean),
        names(commuter_resilience_baseline)
      ),
      baseline_join_keys
    )
  ) == 0
)

# Join baseline comparison

commuter_impact_inputs <-
  commuter_income_clean %>%
  left_join(
    commuter_resilience_baseline,
    by = c("geoid", "housing"),
    relationship = "many-to-one"
  )

# Validate baseline columns

stopifnot(
  nrow(commuter_impact_inputs) == 1078,
  
  all(
    names(commuter_resilience_baseline) %in%
      names(commuter_impact_inputs)
  ),
  
  !anyNA(
    commuter_impact_inputs$
      baseline_transportation_cost
  )
)

message("Baseline join validation passed.")

# Calculate additional financial impacts

commuter_financial_impacts <-
  commuter_impact_inputs %>%
  mutate(
    additional_transportation_cost =
      monthly_transportation_cost -
      baseline_transportation_cost,
    
    monthly_residual_loss =
      baseline_monthly_residual -
      scenario_monthly_residual,
    
    monthly_potential_savings_loss =
      baseline_potential_savings -
      potential_monthly_savings,
    
    annual_potential_savings_loss =
      monthly_potential_savings_loss * 12,
    
    potential_savings_loss_pct =
      if_else(
        baseline_potential_savings > 0,
        monthly_potential_savings_loss /
          baseline_potential_savings * 100,
        NA_real_
      ),
    
    savings_rate_reduction_pp =
      baseline_savings_rate_pct -
      potential_savings_rate_pct,
    
    additional_budget_shortfall =
      monthly_budget_shortfall -
      baseline_budget_shortfall,
    
    newly_in_financial_deficit =
      baseline_monthly_residual >= 0 &
      scenario_monthly_residual < 0,
    
    existing_financial_deficit =
      baseline_monthly_residual < 0,
    
    worsened_existing_deficit =
      baseline_monthly_residual < 0 &
      scenario_monthly_residual <
      baseline_monthly_residual,
    
    newly_below_5pct =
      baseline_meets_5pct &
      !meets_5pct_savings,
    
    newly_below_10pct =
      baseline_meets_10pct &
      !meets_10pct_savings,
    
    newly_below_20pct =
      baseline_meets_20pct &
      !meets_20pct_savings,
    
    resilience_category_decline =
      as.integer(baseline_resilience_category) -
      as.integer(financial_resilience_category),
    
    additional_income_requirement_5pct =
      additional_income_5pct -
      baseline_income_5pct,
    
    additional_income_requirement_10pct =
      additional_income_10pct -
      baseline_income_10pct,
    
    additional_income_requirement_20pct =
      additional_income_20pct -
      baseline_income_20pct
  )

dim(commuter_financial_impacts)

# Summarize citywide income requirements

citywide_income_requirement_summary <-
  citywide_income_requirements %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(housing) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    
    requires_income_balance =
      sum(additional_income_balance > 0),
    
    requires_income_5pct =
      sum(additional_income_5pct > 0),
    
    requires_income_10pct =
      sum(additional_income_10pct > 0),
    
    requires_income_20pct =
      sum(additional_income_20pct > 0),
    
    median_income_balance =
      median(additional_income_balance),
    
    median_income_5pct =
      median(additional_income_5pct),
    
    median_income_10pct =
      median(additional_income_10pct),
    
    median_income_20pct =
      median(additional_income_20pct),
    
    .groups = "drop"
  )

citywide_income_requirement_summary %>%
  print(n = Inf, width = Inf)

# Summarize additional financial impacts

commuter_financial_impact_summary <-
  commuter_financial_impacts %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(housing, scenario_id, scenario) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    
    baseline_deficit_tracts =
      sum(existing_financial_deficit),
    
    scenario_deficit_tracts =
      sum(scenario_monthly_residual < 0),
    
    newly_deficit_tracts =
      sum(newly_in_financial_deficit),
    
    newly_deficit_pct =
      mean(newly_in_financial_deficit) * 100,
    
    worsened_deficit_tracts =
      sum(worsened_existing_deficit),
    
    newly_below_5pct_tracts =
      sum(newly_below_5pct),
    
    newly_below_10pct_tracts =
      sum(newly_below_10pct),
    
    newly_below_20pct_tracts =
      sum(newly_below_20pct),
    
    resilience_decline_tracts =
      sum(resilience_category_decline > 0),
    
    resilience_decline_pct =
      mean(resilience_category_decline > 0) * 100,
    
    mean_monthly_savings_loss =
      mean(monthly_potential_savings_loss),
    
    median_monthly_savings_loss =
      median(monthly_potential_savings_loss),
    
    median_annual_savings_loss =
      median(annual_potential_savings_loss),
    
    median_additional_budget_shortfall =
      median(additional_budget_shortfall),
    
    .groups = "drop"
  )

commuter_financial_impact_summary %>%
  print(n = Inf, width = Inf)

# Summarize income requirements

commuter_income_requirement_summary <-
  commuter_financial_impacts %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(housing, scenario_id, scenario) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    
    requires_income_balance =
      sum(additional_income_balance > 0),
    
    requires_income_5pct =
      sum(additional_income_5pct > 0),
    
    requires_income_10pct =
      sum(additional_income_10pct > 0),
    
    requires_income_20pct =
      sum(additional_income_20pct > 0),
    
    median_income_balance =
      median(additional_income_balance),
    
    median_income_5pct =
      median(additional_income_5pct),
    
    median_income_10pct =
      median(additional_income_10pct),
    
    median_income_20pct =
      median(additional_income_20pct),
    
    median_annual_income_balance =
      median(annual_income_balance),
    
    median_annual_income_5pct =
      median(annual_income_5pct),
    
    median_annual_income_10pct =
      median(annual_income_10pct),
    
    median_annual_income_20pct =
      median(annual_income_20pct),
    
    .groups = "drop"
  )

commuter_income_requirement_summary %>%
  print(n = Inf, width = Inf)

# Prepare long-format income requirements

commuter_income_requirement_long <-
  commuter_financial_impacts %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    housing,
    scenario_id,
    scenario,
    monthly_net_earnings,
    scenario_monthly_residual,
    additional_income_balance,
    additional_income_5pct,
    additional_income_10pct,
    additional_income_20pct
  ) %>%
  pivot_longer(
    cols = starts_with("additional_income_"),
    names_to = "income_target",
    values_to = "additional_monthly_income"
  ) %>%
  mutate(
    income_target = recode(
      income_target,
      additional_income_balance =
        "Balance budget",
      additional_income_5pct =
        "5% savings",
      additional_income_10pct =
        "10% savings",
      additional_income_20pct =
        "20% savings"
    ),
    
    income_target = factor(
      income_target,
      levels = c(
        "Balance budget",
        "5% savings",
        "10% savings",
        "20% savings"
      ),
      ordered = TRUE
    ),
    
    additional_annual_income =
      additional_monthly_income * 12
  )

dim(commuter_income_requirement_long)

# Summarize budgets requiring additional income

commuter_conditional_income_summary <-
  commuter_income_requirement_long %>%
  filter(
    !is.na(additional_monthly_income),
    additional_monthly_income > 0
  ) %>%
  group_by(
    housing,
    scenario_id,
    scenario,
    income_target
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    
    mean_additional_monthly_income =
      mean(additional_monthly_income),
    
    median_additional_monthly_income =
      median(additional_monthly_income),
    
    median_additional_annual_income =
      median(additional_annual_income),
    
    .groups = "drop"
  )

commuter_conditional_income_summary %>%
  print(n = Inf, width = Inf)

# Summarize impacts by borough

commuter_borough_impact_summary <-
  commuter_financial_impacts %>%
  filter(!is.na(financial_resilience_category)) %>%
  group_by(
    boroname,
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    
    baseline_deficit_tracts =
      sum(existing_financial_deficit),
    
    newly_deficit_tracts =
      sum(newly_in_financial_deficit),
    
    scenario_deficit_tracts =
      sum(scenario_monthly_residual < 0),
    
    newly_below_5pct_tracts =
      sum(newly_below_5pct),
    
    newly_below_10pct_tracts =
      sum(newly_below_10pct),
    
    newly_below_20pct_tracts =
      sum(newly_below_20pct),
    
    median_monthly_savings_loss =
      median(monthly_potential_savings_loss),
    
    median_income_balance =
      median(additional_income_balance),
    
    median_income_5pct =
      median(additional_income_5pct),
    
    median_income_10pct =
      median(additional_income_10pct),
    
    median_income_20pct =
      median(additional_income_20pct),
    
    .groups = "drop"
  )

commuter_borough_impact_summary %>%
  print(n = Inf, width = Inf)

# Identify newly financially disadvantaged tracts

commuter_new_deficit_tracts <-
  commuter_financial_impacts %>%
  filter(newly_in_financial_deficit) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    nearest_commuter_station,
    housing,
    scenario_id,
    scenario,
    monthly_net_earnings,
    baseline_transportation_cost,
    monthly_transportation_cost,
    baseline_monthly_residual,
    scenario_monthly_residual,
    monthly_budget_shortfall,
    additional_income_5pct,
    additional_income_10pct,
    additional_income_20pct
  ) %>%
  arrange(
    housing,
    scenario_id,
    desc(monthly_budget_shortfall)
  )

commuter_new_deficit_tracts %>%
  filter(scenario_id %in% c("S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Review neighborhood case studies

commuter_income_case_studies <-
  commuter_financial_impacts %>%
  filter(
    geoid %in% c(
      "36081065401",
      "36081068200",
      "36081161700",
      "36005038700",
      "36005038900"
    )
  ) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    nearest_commuter_station,
    housing,
    scenario_id,
    scenario,
    monthly_net_earnings,
    monthly_transportation_cost,
    baseline_monthly_residual,
    scenario_monthly_residual,
    potential_monthly_savings,
    monthly_potential_savings_loss,
    annual_potential_savings_loss,
    potential_savings_rate_pct,
    additional_income_balance,
    additional_income_5pct,
    additional_income_10pct,
    additional_income_20pct,
    financial_resilience_category
  )

commuter_income_case_studies %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Validate income requirement formulas

income_target_validation <-
  commuter_financial_impacts %>%
  filter(!is.na(financial_resilience_category)) %>%
  mutate(
    adjusted_balance =
      scenario_monthly_residual +
      additional_income_balance,
    
    adjusted_savings_rate_5pct =
      (scenario_monthly_residual +
         additional_income_5pct) /
      (monthly_net_earnings +
         additional_income_5pct),
    
    adjusted_savings_rate_10pct =
      (scenario_monthly_residual +
         additional_income_10pct) /
      (monthly_net_earnings +
         additional_income_10pct),
    
    adjusted_savings_rate_20pct =
      (scenario_monthly_residual +
         additional_income_20pct) /
      (monthly_net_earnings +
         additional_income_20pct)
  ) %>%
  summarise(
    negative_adjusted_balances =
      sum(adjusted_balance < -0.000001),
    
    failed_5pct_targets =
      sum(adjusted_savings_rate_5pct < 0.05 - 0.000001),
    
    failed_10pct_targets =
      sum(adjusted_savings_rate_10pct < 0.10 - 0.000001),
    
    failed_20pct_targets =
      sum(adjusted_savings_rate_20pct < 0.20 - 0.000001),
    
    inconsistent_income_requirements =
      sum(
        additional_income_balance >
          additional_income_5pct + 0.000001 |
          additional_income_5pct >
          additional_income_10pct + 0.000001 |
          additional_income_10pct >
          additional_income_20pct + 0.000001
      )
  )

income_target_validation %>%
  print(width = Inf)

# Validate deficit transitions

commuter_deficit_transition_check <-
  commuter_financial_impact_summary %>%
  mutate(
    expected_deficit_tracts =
      baseline_deficit_tracts +
      newly_deficit_tracts,
    
    deficit_count_match =
      scenario_deficit_tracts ==
      expected_deficit_tracts
  )

commuter_deficit_transition_check %>%
  select(
    housing,
    scenario_id,
    baseline_deficit_tracts,
    newly_deficit_tracts,
    scenario_deficit_tracts,
    deficit_count_match
  ) %>%
  print(n = Inf, width = Inf)

# Validate baseline and scenario consistency

commuter_impact_validation <- tibble(
  citywide_records =
    nrow(citywide_income_requirements),
  
  commuter_records =
    nrow(commuter_financial_impacts),
  
  baseline_records =
    nrow(commuter_resilience_baseline),
  
  long_format_records =
    nrow(commuter_income_requirement_long),
  
  valid_commuter_budgets =
    sum(!is.na(
      commuter_financial_impacts$
        financial_resilience_category
    )),
  
  missing_commuter_budgets =
    sum(is.na(
      commuter_financial_impacts$
        financial_resilience_category
    )),
  
  duplicate_scenario_records =
    sum(duplicated(
      commuter_financial_impacts %>%
        select(geoid, housing, scenario_id)
    )),
  
  negative_savings_losses =
    sum(
      commuter_financial_impacts$
        monthly_potential_savings_loss < -0.000001,
      na.rm = TRUE
    ),
  
  negative_additional_income =
    sum(
      commuter_income_requirement_long$
        additional_monthly_income < 0,
      na.rm = TRUE
    ),
  
  maximum_residual_cost_difference =
    max(
      abs(
        commuter_financial_impacts$
          monthly_residual_loss -
          commuter_financial_impacts$
          additional_transportation_cost
      ),
      na.rm = TRUE
    ),
  
  baseline_new_deficits =
    sum(
      commuter_financial_impacts$scenario_id == "S0" &
        commuter_financial_impacts$newly_in_financial_deficit,
      na.rm = TRUE
    ),
  
  baseline_savings_loss =
    sum(
      abs(
        commuter_financial_impacts$
          monthly_potential_savings_loss[
            commuter_financial_impacts$
              scenario_id == "S0"
          ]
      ),
      na.rm = TRUE
    )
)

commuter_impact_validation %>%
  print(width = Inf)

# Validate expected deficit counts

expected_deficit_counts <- tribble(
  ~housing, ~scenario_id, ~expected_new_deficits,
  "Solo housing",   "S0",  0,
  "Solo housing",   "S1",  9,
  "Solo housing",   "S2", 11,
  "Solo housing",   "S3",  7,
  "Solo housing",   "S4", 14,
  "Solo housing",   "S5", 18,
  "Solo housing",   "S6", 12,
  "Shared housing", "S0",  0,
  "Shared housing", "S1",  0,
  "Shared housing", "S2",  5,
  "Shared housing", "S3",  0,
  "Shared housing", "S4",  5,
  "Shared housing", "S5",  7,
  "Shared housing", "S6",  5
)

commuter_expected_deficit_check <-
  commuter_financial_impact_summary %>%
  select(
    housing,
    scenario_id,
    newly_deficit_tracts
  ) %>%
  left_join(
    expected_deficit_counts,
    by = c("housing", "scenario_id"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    count_match =
      newly_deficit_tracts ==
      expected_new_deficits
  )

commuter_expected_deficit_check %>%
  print(n = Inf, width = Inf)

# Complete final validation

stopifnot(
  nrow(citywide_income_requirements) == 4650,
  
  nrow(commuter_financial_impacts) == 1078,
  
  nrow(commuter_resilience_baseline) == 154,
  
  nrow(commuter_income_requirement_long) == 4312,
  
  nrow(citywide_income_requirement_summary) == 2,
  
  nrow(commuter_financial_impact_summary) == 14,
  
  nrow(commuter_income_requirement_summary) == 14,
  
  nrow(commuter_borough_impact_summary) == 28,
  
  commuter_impact_validation$
    valid_commuter_budgets == 1064,
  
  commuter_impact_validation$
    missing_commuter_budgets == 14,
  
  commuter_impact_validation$
    duplicate_scenario_records == 0,
  
  commuter_impact_validation$
    negative_savings_losses == 0,
  
  commuter_impact_validation$
    negative_additional_income == 0,
  
  commuter_impact_validation$
    maximum_residual_cost_difference < 0.01,
  
  commuter_impact_validation$
    baseline_new_deficits == 0,
  
  commuter_impact_validation$
    baseline_savings_loss < 0.01,
  
  all(income_target_validation == 0),
  
  all(
    commuter_deficit_transition_check$
      deficit_count_match
  ),
  
  all(
    commuter_expected_deficit_check$
      count_match
  )
)

message("All additional financial impact checks passed.")

# Document income requirement methodology

income_requirement_methodology <- tribble(
  ~parameter, ~definition,
  
  "Income basis",
  "Monthly modeled after-tax personal earnings",
  
  "Budget balance requirement",
  "Maximum of zero and negative monthly residual",
  
  "Savings rate targets",
  "5%, 10% and 20% of adjusted after-tax income",
  
  "Additional income formula",
  "Maximum of zero and (target rate times current net income minus current residual) divided by (1 minus target rate)",
  
  "Essential expenditures",
  "Held constant when estimating additional income",
  
  "Potential savings",
  "Nonnegative residual after modeled essential expenditures",
  
  "Savings loss",
  "Baseline potential savings minus scenario potential savings",
  
  "New financial deficit",
  "Nonnegative baseline residual and negative scenario residual",
  
  "Existing financial deficit",
  "Negative residual under the subway baseline",
  
  "Conditional income requirements",
  "Summaries restricted to budgets requiring positive additional income",
  
  "Annualized requirements",
  "Monthly requirements multiplied by twelve",
  
  "Population interpretation",
  "Population residing in classified census tracts, not individuals experiencing the modeled outcome",
  
  "Savings threshold interpretation",
  "Researcher-defined analytical thresholds, not official financial adequacy standards",
  
  "Income interpretation",
  "Additional net income, not additional gross salary",
  
  "Missing financial data",
  "Excluded from valid-budget summaries and retained in tract-level datasets",
  
  "Baseline integration",
  "Overlapping baseline fields removed before joining standardized subway baseline values"
)

income_requirement_methodology %>%
  print(n = Inf, width = Inf)

# Export citywide income requirements

write_csv(
  citywide_income_requirements,
  "data_processed/nyc_citywide_income_requirements.csv",
  na = ""
)

write_csv(
  citywide_income_requirement_summary,
  "data_processed/nyc_citywide_income_requirement_summary.csv"
)

# Export commuter financial impacts

write_csv(
  commuter_financial_impacts,
  "data_processed/nyc_commuter_financial_impacts.csv",
  na = ""
)

write_csv(
  commuter_financial_impact_summary,
  "data_processed/nyc_commuter_financial_impact_summary.csv"
)

write_csv(
  commuter_income_requirement_summary,
  "data_processed/nyc_commuter_income_requirement_summary.csv"
)

write_csv(
  commuter_income_requirement_long,
  "data_processed/nyc_commuter_income_requirement_long.csv",
  na = ""
)

write_csv(
  commuter_conditional_income_summary,
  "data_processed/nyc_commuter_conditional_income_summary.csv"
)

write_csv(
  commuter_borough_impact_summary,
  "data_processed/nyc_commuter_borough_impact_summary.csv"
)

write_csv(
  commuter_new_deficit_tracts,
  "data_processed/nyc_commuter_new_deficit_tracts.csv"
)

write_csv(
  commuter_income_case_studies,
  "data_processed/nyc_commuter_income_case_studies.csv",
  na = ""
)

# Export validation documentation

write_csv(
  income_target_validation,
  "documentation/income_target_validation.csv"
)

write_csv(
  commuter_deficit_transition_check,
  "documentation/commuter_deficit_transition_check.csv"
)

write_csv(
  commuter_impact_validation,
  "documentation/commuter_impact_validation.csv"
)

write_csv(
  commuter_expected_deficit_check,
  "documentation/commuter_expected_deficit_check.csv"
)

write_csv(
  income_requirement_methodology,
  "documentation/income_requirement_methodology.csv"
)

message("Additional deficits and savings shortfalls analysis completed.")

# 8. Fare-adjusted cumulative disadvantage ------------------

# Prepare original tract indicators

fare_adjusted_base <-
  tracts_supplementary %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    environmental_disadvantage,
    geographic_disadvantage,
    expanded_geographic_disadvantage,
    financial_disadvantage_solo,
    financial_disadvantage_shared,
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_expanded_shared,
    newly_covered_by_commuter_rail,
    combined_accessibility_category,
    nearest_rail_entrance_miles,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_station_miles,
    nearest_expanded_rail_miles,
    monthly_net_earnings,
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared
  )

dim(fare_adjusted_base)

# Validate original tract indicators

stopifnot(
  nrow(fare_adjusted_base) == 2325,
  !anyDuplicated(fare_adjusted_base$geoid),
  sum(fare_adjusted_base$population) == 8483844,
  sum(fare_adjusted_base$newly_covered_by_commuter_rail) == 77
)

# Prepare housing scenarios

fare_adjusted_housing <-
  fare_adjusted_base %>%
  rename(
    original_score_solo =
      cumulative_disadvantage_score,
    
    original_score_shared =
      cumulative_disadvantage_shared,
    
    expanded_score_solo =
      cumulative_disadvantage_expanded_solo,
    
    expanded_score_shared =
      cumulative_disadvantage_expanded_shared
  ) %>%
  pivot_longer(
    cols = matches(
      "^(financial_disadvantage|original_score|expanded_score|monthly_residual_after_transit)_(solo|shared)$"
    ),
    names_to = c(".value", "housing"),
    names_pattern = "(.*)_(solo|shared)$"
  ) %>%
  mutate(
    housing = recode(
      housing,
      solo = "Solo housing",
      shared = "Shared housing"
    ),
    
    original_financial_disadvantage =
      financial_disadvantage,
    
    original_monthly_residual =
      monthly_residual_after_transit
  )

dim(fare_adjusted_housing)

# Validate housing records

stopifnot(
  nrow(fare_adjusted_housing) == 4650,
  
  !anyDuplicated(
    fare_adjusted_housing %>%
      select(geoid, housing)
  )
)

# Prepare transportation scenario lookup

fare_adjusted_scenarios <-
  transportation_scenario_lookup %>%
  select(
    scenario_id,
    scenario,
    fare_product,
    subway_connection
  )

fare_adjusted_scenarios %>%
  print(n = Inf, width = Inf)

# Prepare commuter financial indicators

fare_adjusted_commuter <-
  commuter_financial_impacts %>%
  select(
    geoid,
    housing,
    scenario_id,
    monthly_transportation_cost,
    additional_transportation_cost,
    scenario_monthly_residual,
    potential_monthly_savings,
    potential_savings_rate_pct,
    monthly_budget_shortfall,
    financial_resilience_category,
    newly_in_financial_deficit,
    newly_below_5pct,
    newly_below_10pct,
    newly_below_20pct,
    additional_income_balance,
    additional_income_5pct,
    additional_income_10pct,
    additional_income_20pct
  ) %>%
  rename(
    commuter_monthly_transportation_cost =
      monthly_transportation_cost,
    
    commuter_additional_transportation_cost =
      additional_transportation_cost,
    
    commuter_monthly_residual =
      scenario_monthly_residual,
    
    commuter_potential_monthly_savings =
      potential_monthly_savings,
    
    commuter_potential_savings_rate_pct =
      potential_savings_rate_pct,
    
    commuter_monthly_budget_shortfall =
      monthly_budget_shortfall,
    
    commuter_resilience_category =
      financial_resilience_category
  )

dim(fare_adjusted_commuter)

# Validate commuter scenario records

stopifnot(
  nrow(fare_adjusted_commuter) == 1078,
  
  !anyDuplicated(
    fare_adjusted_commuter %>%
      select(geoid, housing, scenario_id)
  ),
  
  setequal(
    fare_adjusted_commuter$geoid,
    fare_adjusted_base %>%
      filter(newly_covered_by_commuter_rail) %>%
      pull(geoid)
  )
)

# Create citywide transportation scenarios

fare_adjusted_citywide <-
  fare_adjusted_housing %>%
  crossing(fare_adjusted_scenarios) %>%
  left_join(
    fare_adjusted_commuter,
    by = c(
      "geoid",
      "housing",
      "scenario_id"
    ),
    relationship = "one-to-one"
  )

dim(fare_adjusted_citywide)

# Calculate fare-adjusted financial indicators

fare_adjusted_citywide <-
  fare_adjusted_citywide %>%
  mutate(
    fare_adjustment_applied =
      newly_covered_by_commuter_rail &
      scenario_id != "S0",
    
    fare_adjusted_monthly_transportation_cost =
      if_else(
        newly_covered_by_commuter_rail,
        commuter_monthly_transportation_cost,
        subway_fare_2024 * monthly_trips
      ),
    
    fare_adjusted_additional_transportation_cost =
      fare_adjusted_monthly_transportation_cost -
      subway_fare_2024 * monthly_trips,
    
    fare_adjusted_monthly_residual =
      if_else(
        newly_covered_by_commuter_rail,
        commuter_monthly_residual,
        original_monthly_residual
      ),
    
    fare_adjusted_financial_disadvantage =
      if_else(
        newly_covered_by_commuter_rail,
        commuter_monthly_residual < 0,
        original_financial_disadvantage
      ),
    
    fare_adjusted_potential_monthly_savings =
      pmax(
        fare_adjusted_monthly_residual,
        0
      ),
    
    fare_adjusted_potential_annual_savings =
      fare_adjusted_potential_monthly_savings * 12,
    
    fare_adjusted_savings_rate_pct =
      if_else(
        monthly_net_earnings > 0,
        fare_adjusted_potential_monthly_savings /
          monthly_net_earnings * 100,
        NA_real_
      ),
    
    fare_adjusted_monthly_budget_shortfall =
      pmax(
        -fare_adjusted_monthly_residual,
        0
      ),
    
    fare_adjusted_residual_loss =
      original_monthly_residual -
      fare_adjusted_monthly_residual,
    
    fare_adjusted_monthly_savings_loss =
      pmax(original_monthly_residual, 0) -
      fare_adjusted_potential_monthly_savings,
    
    fare_adjusted_annual_savings_loss =
      fare_adjusted_monthly_savings_loss * 12
  )

# Calculate fare-adjusted cumulative scores

fare_adjusted_citywide <-
  fare_adjusted_citywide %>%
  mutate(
    fare_adjusted_score =
      as.integer(environmental_disadvantage) +
      as.integer(expanded_geographic_disadvantage) +
      as.integer(fare_adjusted_financial_disadvantage),
    
    geographic_score_improvement =
      original_score - expanded_score,
    
    financial_score_penalty =
      fare_adjusted_score - expanded_score,
    
    net_score_improvement =
      original_score - fare_adjusted_score,
    
    fare_adjusted_category = case_when(
      fare_adjusted_score == 0 ~
        "No identified disadvantage",
      
      fare_adjusted_score == 1 ~
        "One disadvantage",
      
      fare_adjusted_score == 2 ~
        "Two disadvantages",
      
      fare_adjusted_score == 3 ~
        "Three disadvantages",
      
      TRUE ~ NA_character_
    ),
    
    geographic_benefit_offset =
      case_when(
        is.na(geographic_score_improvement) |
          is.na(financial_score_penalty) ~ NA,
        
        geographic_score_improvement > 0 &
          financial_score_penalty > 0 ~ TRUE,
        
        TRUE ~ FALSE
      ),
    
    net_disadvantage_change = case_when(
      is.na(net_score_improvement) ~
        NA_character_,
      
      net_score_improvement > 0 ~
        "Improved",
      
      net_score_improvement == 0 ~
        "Unchanged",
      
      net_score_improvement < 0 ~
        "Worsened"
    )
  )

# Calculate financial resilience categories

fare_adjusted_citywide <-
  fare_adjusted_citywide %>%
  mutate(
    fare_adjusted_resilience_category = case_when(
      is.na(fare_adjusted_monthly_residual) |
        is.na(fare_adjusted_savings_rate_pct) ~
        NA_character_,
      
      fare_adjusted_monthly_residual < 0 ~
        "Financial deficit",
      
      fare_adjusted_savings_rate_pct < 5 ~
        "Severe financial vulnerability",
      
      fare_adjusted_savings_rate_pct < 10 ~
        "Limited financial resilience",
      
      fare_adjusted_savings_rate_pct < 20 ~
        "Moderate financial resilience",
      
      fare_adjusted_savings_rate_pct >= 20 ~
        "Greater financial resilience",
      
      TRUE ~ NA_character_
    ),
    
    fare_adjusted_resilience_category = factor(
      fare_adjusted_resilience_category,
      levels = c(
        "Financial deficit",
        "Severe financial vulnerability",
        "Limited financial resilience",
        "Moderate financial resilience",
        "Greater financial resilience"
      ),
      ordered = TRUE
    ),
    
    fare_adjusted_meets_5pct =
      fare_adjusted_savings_rate_pct >= 5,
    
    fare_adjusted_meets_10pct =
      fare_adjusted_savings_rate_pct >= 10,
    
    fare_adjusted_meets_20pct =
      fare_adjusted_savings_rate_pct >= 20
  )

# Calculate additional income requirements

fare_adjusted_citywide <-
  fare_adjusted_citywide %>%
  mutate(
    fare_adjusted_income_balance =
      pmax(
        -fare_adjusted_monthly_residual,
        0
      ),
    
    fare_adjusted_income_5pct =
      if_else(
        monthly_net_earnings > 0,
        pmax(
          (0.05 * monthly_net_earnings -
             fare_adjusted_monthly_residual) / 0.95,
          0
        ),
        NA_real_
      ),
    
    fare_adjusted_income_10pct =
      if_else(
        monthly_net_earnings > 0,
        pmax(
          (0.10 * monthly_net_earnings -
             fare_adjusted_monthly_residual) / 0.90,
          0
        ),
        NA_real_
      ),
    
    fare_adjusted_income_20pct =
      if_else(
        monthly_net_earnings > 0,
        pmax(
          (0.20 * monthly_net_earnings -
             fare_adjusted_monthly_residual) / 0.80,
          0
        ),
        NA_real_
      )
  ) %>%
  arrange(
    geoid,
    housing,
    scenario_id
  )

dim(fare_adjusted_citywide)

# Review fare-adjusted score distribution

fare_adjusted_citywide %>%
  count(
    housing,
    scenario_id,
    fare_adjusted_score
  ) %>%
  print(n = Inf)

# Summarize citywide cumulative disadvantage

fare_adjusted_disadvantage_summary <-
  fare_adjusted_citywide %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    total_tracts = n(),
    
    complete_tracts =
      sum(!is.na(fare_adjusted_score)),
    
    incomplete_tracts =
      sum(is.na(fare_adjusted_score)),
    
    score_0 =
      sum(fare_adjusted_score == 0, na.rm = TRUE),
    
    score_1 =
      sum(fare_adjusted_score == 1, na.rm = TRUE),
    
    score_2 =
      sum(fare_adjusted_score == 2, na.rm = TRUE),
    
    score_3 =
      sum(fare_adjusted_score == 3, na.rm = TRUE),
    
    at_least_one =
      sum(fare_adjusted_score >= 1, na.rm = TRUE),
    
    at_least_two =
      sum(fare_adjusted_score >= 2, na.rm = TRUE),
    
    original_score_3 =
      sum(original_score == 3, na.rm = TRUE),
    
    expanded_score_3 =
      sum(expanded_score == 3, na.rm = TRUE),
    
    improved_tracts =
      sum(net_score_improvement > 0, na.rm = TRUE),
    
    unchanged_tracts =
      sum(net_score_improvement == 0, na.rm = TRUE),
    
    worsened_tracts =
      sum(net_score_improvement < 0, na.rm = TRUE),
    
    offset_tracts =
      sum(geographic_benefit_offset, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  mutate(
    score_0_pct = score_0 / complete_tracts * 100,
    score_1_pct = score_1 / complete_tracts * 100,
    score_2_pct = score_2 / complete_tracts * 100,
    score_3_pct = score_3 / complete_tracts * 100,
    
    at_least_one_pct =
      at_least_one / complete_tracts * 100,
    
    at_least_two_pct =
      at_least_two / complete_tracts * 100
  )

fare_adjusted_disadvantage_summary %>%
  print(n = Inf, width = Inf)

# Summarize score transitions

fare_adjusted_transition_summary <-
  fare_adjusted_citywide %>%
  filter(!is.na(fare_adjusted_score)) %>%
  group_by(
    housing,
    scenario_id,
    scenario,
    original_score,
    expanded_score,
    fare_adjusted_score
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  )

fare_adjusted_transition_summary %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Summarize population by disadvantage score

fare_adjusted_population_summary <-
  fare_adjusted_citywide %>%
  group_by(
    housing,
    scenario_id,
    scenario,
    fare_adjusted_score
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  ) %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  mutate(
    population_pct =
      population / sum(population) * 100
  ) %>%
  ungroup()

fare_adjusted_population_summary %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Summarize cumulative disadvantage by borough

fare_adjusted_borough_summary <-
  fare_adjusted_citywide %>%
  group_by(
    boroname,
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    total_tracts = n(),
    
    complete_tracts =
      sum(!is.na(fare_adjusted_score)),
    
    incomplete_tracts =
      sum(is.na(fare_adjusted_score)),
    
    score_0 =
      sum(fare_adjusted_score == 0, na.rm = TRUE),
    
    score_1 =
      sum(fare_adjusted_score == 1, na.rm = TRUE),
    
    score_2 =
      sum(fare_adjusted_score == 2, na.rm = TRUE),
    
    score_3 =
      sum(fare_adjusted_score == 3, na.rm = TRUE),
    
    original_score_3 =
      sum(original_score == 3, na.rm = TRUE),
    
    expanded_score_3 =
      sum(expanded_score == 3, na.rm = TRUE),
    
    improved_tracts =
      sum(net_score_improvement > 0, na.rm = TRUE),
    
    offset_tracts =
      sum(geographic_benefit_offset, na.rm = TRUE),
    
    population_score_3 =
      sum(
        population[fare_adjusted_score == 3],
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    score_3_pct =
      score_3 / complete_tracts * 100
  )

fare_adjusted_borough_summary %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Isolate newly covered commuter rail tracts

fare_adjusted_newly_covered <-
  fare_adjusted_citywide %>%
  filter(newly_covered_by_commuter_rail)

dim(fare_adjusted_newly_covered)

# Summarize geographic benefits and financial penalties

fare_adjusted_offset_summary <-
  fare_adjusted_newly_covered %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    newly_covered_tracts = n(),
    
    complete_tracts =
      sum(!is.na(fare_adjusted_score)),
    
    incomplete_tracts =
      sum(is.na(fare_adjusted_score)),
    
    population =
      sum(population),
    
    geographic_improvement_tracts =
      sum(geographic_score_improvement > 0,
          na.rm = TRUE),
    
    newly_financially_disadvantaged =
      sum(financial_score_penalty > 0,
          na.rm = TRUE),
    
    geographic_benefits_offset =
      sum(geographic_benefit_offset,
          na.rm = TRUE),
    
    net_improvement_tracts =
      sum(net_score_improvement > 0,
          na.rm = TRUE),
    
    net_unchanged_tracts =
      sum(net_score_improvement == 0,
          na.rm = TRUE),
    
    net_worsened_tracts =
      sum(net_score_improvement < 0,
          na.rm = TRUE),
    
    population_benefits_offset =
      sum(
        population[geographic_benefit_offset %in% TRUE]
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    geographic_benefits_offset_pct =
      geographic_benefits_offset /
      geographic_improvement_tracts * 100,
    
    net_improvement_pct =
      net_improvement_tracts /
      complete_tracts * 100
  )

fare_adjusted_offset_summary %>%
  print(n = Inf, width = Inf)

# Identify tracts where geographic benefits are offset

fare_adjusted_offset_tracts <-
  fare_adjusted_newly_covered %>%
  filter(geographic_benefit_offset) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname,
    population,
    housing,
    scenario_id,
    scenario,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_rail_entrance_miles,
    nearest_commuter_station_miles,
    original_score,
    expanded_score,
    fare_adjusted_score,
    geographic_score_improvement,
    financial_score_penalty,
    net_score_improvement,
    monthly_net_earnings,
    original_monthly_residual,
    fare_adjusted_monthly_transportation_cost,
    fare_adjusted_monthly_residual,
    fare_adjusted_monthly_budget_shortfall,
    fare_adjusted_savings_rate_pct,
    fare_adjusted_income_5pct,
    fare_adjusted_income_10pct,
    fare_adjusted_income_20pct
  ) %>%
  arrange(
    housing,
    scenario_id,
    desc(fare_adjusted_monthly_budget_shortfall)
  )

fare_adjusted_offset_tracts %>%
  filter(scenario_id %in% c("S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Summarize financial resilience citywide

fare_adjusted_resilience_summary <-
  fare_adjusted_citywide %>%
  filter(!is.na(fare_adjusted_resilience_category)) %>%
  group_by(
    housing,
    scenario_id,
    scenario,
    fare_adjusted_resilience_category
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    
    median_monthly_residual =
      median(fare_adjusted_monthly_residual),
    
    median_monthly_savings =
      median(fare_adjusted_potential_monthly_savings),
    
    median_savings_rate_pct =
      median(fare_adjusted_savings_rate_pct),
    
    .groups = "drop"
  ) %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  mutate(
    census_tract_pct =
      census_tracts / sum(census_tracts) * 100
  ) %>%
  ungroup()

fare_adjusted_resilience_summary %>%
  filter(scenario_id %in% c("S0", "S3", "S6")) %>%
  print(n = Inf, width = Inf)

# Summarize citywide financial targets

fare_adjusted_financial_summary <-
  fare_adjusted_citywide %>%
  filter(!is.na(fare_adjusted_resilience_category)) %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    census_tracts = n(),
    
    financial_deficit_tracts =
      sum(fare_adjusted_financial_disadvantage),
    
    below_5pct_tracts =
      sum(!fare_adjusted_meets_5pct),
    
    below_10pct_tracts =
      sum(!fare_adjusted_meets_10pct),
    
    below_20pct_tracts =
      sum(!fare_adjusted_meets_20pct),
    
    median_monthly_residual =
      median(fare_adjusted_monthly_residual),
    
    median_monthly_savings =
      median(fare_adjusted_potential_monthly_savings),
    
    median_savings_rate_pct =
      median(fare_adjusted_savings_rate_pct),
    
    median_income_balance =
      median(fare_adjusted_income_balance),
    
    median_income_5pct =
      median(fare_adjusted_income_5pct),
    
    median_income_10pct =
      median(fare_adjusted_income_10pct),
    
    median_income_20pct =
      median(fare_adjusted_income_20pct),
    
    .groups = "drop"
  ) %>%
  mutate(
    financial_deficit_pct =
      financial_deficit_tracts / census_tracts * 100,
    
    below_5pct =
      below_5pct_tracts / census_tracts * 100,
    
    below_10pct =
      below_10pct_tracts / census_tracts * 100,
    
    below_20pct =
      below_20pct_tracts / census_tracts * 100
  )

fare_adjusted_financial_summary %>%
  print(n = Inf, width = Inf)

# Prepare tract-level wide-format indicators

fare_adjusted_wide <-
  fare_adjusted_citywide %>%
  select(
    geoid,
    housing,
    scenario_id,
    fare_adjusted_score,
    fare_adjusted_financial_disadvantage,
    fare_adjusted_monthly_transportation_cost,
    fare_adjusted_monthly_residual,
    fare_adjusted_potential_monthly_savings,
    fare_adjusted_savings_rate_pct,
    fare_adjusted_monthly_budget_shortfall,
    fare_adjusted_income_5pct,
    fare_adjusted_income_10pct,
    fare_adjusted_income_20pct,
    fare_adjusted_resilience_category,
    geographic_benefit_offset,
    net_score_improvement
  ) %>%
  mutate(
    housing = recode(
      housing,
      "Solo housing" = "solo",
      "Shared housing" = "shared"
    ),
    
    fare_adjusted_resilience_category =
      as.character(fare_adjusted_resilience_category)
  ) %>%
  pivot_wider(
    id_cols = geoid,
    names_from = c(housing, scenario_id),
    values_from = c(
      fare_adjusted_score,
      fare_adjusted_financial_disadvantage,
      fare_adjusted_monthly_transportation_cost,
      fare_adjusted_monthly_residual,
      fare_adjusted_potential_monthly_savings,
      fare_adjusted_savings_rate_pct,
      fare_adjusted_monthly_budget_shortfall,
      fare_adjusted_income_5pct,
      fare_adjusted_income_10pct,
      fare_adjusted_income_20pct,
      fare_adjusted_resilience_category,
      geographic_benefit_offset,
      net_score_improvement
    ),
    names_glue = "{.value}_{housing}_{scenario_id}"
  )

dim(fare_adjusted_wide)

# Prepare selected indicators for mapping

fare_adjusted_mapping_indicators <-
  fare_adjusted_wide %>%
  select(
    geoid,
    
    matches(
      "^fare_adjusted_score_"
    ),
    
    matches(
      "^fare_adjusted_monthly_residual_.*_S[36]$"
    ),
    
    matches(
      "^fare_adjusted_savings_rate_pct_.*_S[36]$"
    ),
    
    matches(
      "^fare_adjusted_income_10pct_.*_S[36]$"
    ),
    
    matches(
      "^geographic_benefit_offset_.*_S[36]$"
    ),
    
    matches(
      "^net_score_improvement_.*_S[36]$"
    )
  )

dim(fare_adjusted_mapping_indicators)

# Integrate selected mapping indicators

tracts_fare_adjusted <-
  tracts_supplementary %>%
  left_join(
    fare_adjusted_mapping_indicators,
    by = "geoid",
    relationship = "one-to-one"
  )

dim(tracts_fare_adjusted)

# Validate baseline scores

fare_adjusted_baseline_validation <-
  fare_adjusted_citywide %>%
  filter(scenario_id == "S0") %>%
  group_by(housing) %>%
  summarise(
    census_tracts = n(),
    
    score_mismatches =
      sum(
        fare_adjusted_score != expanded_score,
        na.rm = TRUE
      ),
    
    missing_score_mismatches =
      sum(
        is.na(fare_adjusted_score) !=
          is.na(expanded_score)
      ),
    
    financial_flag_mismatches =
      sum(
        fare_adjusted_financial_disadvantage !=
          original_financial_disadvantage,
        na.rm = TRUE
      ),
    
    missing_financial_flag_mismatches =
      sum(
        is.na(fare_adjusted_financial_disadvantage) !=
          is.na(original_financial_disadvantage)
      ),
    
    maximum_residual_difference =
      max(
        abs(
          fare_adjusted_monthly_residual -
            original_monthly_residual
        ),
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

fare_adjusted_baseline_validation %>%
  print(width = Inf)

# Validate unaffected census tracts

fare_adjusted_unaffected_validation <-
  fare_adjusted_citywide %>%
  filter(!newly_covered_by_commuter_rail) %>%
  summarise(
    records = n(),
    
    score_mismatches =
      sum(
        fare_adjusted_score != expanded_score,
        na.rm = TRUE
      ),
    
    missing_score_mismatches =
      sum(
        is.na(fare_adjusted_score) !=
          is.na(expanded_score)
      ),
    
    financial_flag_mismatches =
      sum(
        fare_adjusted_financial_disadvantage !=
          original_financial_disadvantage,
        na.rm = TRUE
      ),
    
    missing_financial_flag_mismatches =
      sum(
        is.na(fare_adjusted_financial_disadvantage) !=
          is.na(original_financial_disadvantage)
      ),
    
    residual_mismatches =
      sum(
        abs(
          fare_adjusted_monthly_residual -
            original_monthly_residual
        ) > 0.000001,
        na.rm = TRUE
      ),
    
    unexpected_fare_adjustments =
      sum(
        fare_adjusted_additional_transportation_cost != 0
      )
  )

fare_adjusted_unaffected_validation %>%
  print(width = Inf)

# Validate financial deficit counts

fare_adjusted_deficit_validation <-
  fare_adjusted_newly_covered %>%
  filter(!is.na(fare_adjusted_financial_disadvantage)) %>%
  group_by(
    housing,
    scenario_id
  ) %>%
  summarise(
    calculated_deficit_tracts =
      sum(fare_adjusted_financial_disadvantage),
    
    calculated_new_deficit_tracts =
      sum(
        !original_financial_disadvantage &
          fare_adjusted_financial_disadvantage,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  left_join(
    commuter_financial_impact_summary %>%
      select(
        housing,
        scenario_id,
        scenario_deficit_tracts,
        newly_deficit_tracts
      ),
    by = c("housing", "scenario_id"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    deficit_count_match =
      calculated_deficit_tracts ==
      scenario_deficit_tracts,
    
    new_deficit_count_match =
      calculated_new_deficit_tracts ==
      newly_deficit_tracts
  )

fare_adjusted_deficit_validation %>%
  print(n = Inf, width = Inf)

# Validate cumulative score distributions

fare_adjusted_distribution_validation <-
  fare_adjusted_disadvantage_summary %>%
  mutate(
    score_total =
      score_0 + score_1 + score_2 + score_3,
    
    score_count_match =
      score_total == complete_tracts,
    
    total_count_match =
      complete_tracts + incomplete_tracts ==
      total_tracts,
    
    transition_count_match =
      improved_tracts +
      unchanged_tracts +
      worsened_tracts ==
      complete_tracts
  ) %>%
  select(
    housing,
    scenario_id,
    score_count_match,
    total_count_match,
    transition_count_match
  )

fare_adjusted_distribution_validation %>%
  print(n = Inf, width = Inf)

# Validate geographic benefit accounting

fare_adjusted_offset_validation <-
  fare_adjusted_offset_summary %>%
  mutate(
    expected_net_improvements =
      geographic_improvement_tracts -
      geographic_benefits_offset,
    
    improvement_count_match =
      net_improvement_tracts ==
      expected_net_improvements
  ) %>%
  select(
    housing,
    scenario_id,
    geographic_improvement_tracts,
    geographic_benefits_offset,
    net_improvement_tracts,
    expected_net_improvements,
    improvement_count_match
  )

fare_adjusted_offset_validation %>%
  print(n = Inf, width = Inf)

# Validate original supplementary indicators

fare_adjusted_original_fields_validation <-
  tibble(
    field = names(tracts_supplementary),
    
    unchanged = map_lgl(
      names(tracts_supplementary),
      ~ identical(
        tracts_supplementary[[.x]],
        tracts_fare_adjusted[[.x]]
      )
    )
  )

fare_adjusted_original_fields_validation %>%
  count(unchanged)

# Validate final integrated datasets

fare_adjusted_validation <- tibble(
  citywide_scenario_records =
    nrow(fare_adjusted_citywide),
  
  newly_covered_scenario_records =
    nrow(fare_adjusted_newly_covered),
  
  unique_tracts =
    n_distinct(fare_adjusted_citywide$geoid),
  
  housing_scenarios =
    n_distinct(fare_adjusted_citywide$housing),
  
  transportation_scenarios =
    n_distinct(fare_adjusted_citywide$scenario_id),
  
  duplicate_records =
    sum(
      duplicated(
        fare_adjusted_citywide %>%
          select(geoid, housing, scenario_id)
      )
    ),
  
  complete_score_records =
    sum(!is.na(
      fare_adjusted_citywide$fare_adjusted_score
    )),
  
  missing_score_records =
    sum(is.na(
      fare_adjusted_citywide$fare_adjusted_score
    )),
  
  invalid_scores =
    sum(
      !is.na(fare_adjusted_citywide$fare_adjusted_score) &
        !fare_adjusted_citywide$fare_adjusted_score %in%
        0:3
    ),
  
  missing_score_changes =
    sum(
      is.na(fare_adjusted_citywide$fare_adjusted_score) !=
        is.na(fare_adjusted_citywide$original_score)
    ),
  
  invalid_financial_penalties =
    sum(
      !is.na(fare_adjusted_citywide$financial_score_penalty) &
        !fare_adjusted_citywide$financial_score_penalty %in%
        0:1
    ),
  
  invalid_net_improvements =
    sum(
      !is.na(fare_adjusted_citywide$net_score_improvement) &
        !fare_adjusted_citywide$net_score_improvement %in%
        0:1
    ),
  
  maximum_score_identity_difference =
    max(
      abs(
        fare_adjusted_citywide$net_score_improvement -
          (
            fare_adjusted_citywide$geographic_score_improvement -
              fare_adjusted_citywide$financial_score_penalty
          )
      ),
      na.rm = TRUE
    ),
  
  maximum_residual_cost_difference =
    max(
      abs(
        fare_adjusted_citywide$fare_adjusted_residual_loss -
          fare_adjusted_citywide$
          fare_adjusted_additional_transportation_cost
      ),
      na.rm = TRUE
    ),
  
  integrated_tracts =
    nrow(tracts_fare_adjusted),
  
  integrated_population =
    sum(tracts_fare_adjusted$population),
  
  original_fields_changed =
    sum(!fare_adjusted_original_fields_validation$unchanged)
)

fare_adjusted_validation %>%
  print(width = Inf)

# Complete final validation

stopifnot(
  nrow(fare_adjusted_citywide) == 32550,
  
  nrow(fare_adjusted_newly_covered) == 1078,
  
  nrow(fare_adjusted_wide) == 2325,
  
  nrow(fare_adjusted_mapping_indicators) == 2325,
  
  nrow(tracts_fare_adjusted) == 2325,
  
  nrow(fare_adjusted_disadvantage_summary) == 14,
  
  nrow(fare_adjusted_borough_summary) == 70,
  
  nrow(fare_adjusted_offset_summary) == 14,
  
  nrow(fare_adjusted_financial_summary) == 14,
  
  fare_adjusted_validation$unique_tracts == 2325,
  
  fare_adjusted_validation$housing_scenarios == 2,
  
  fare_adjusted_validation$transportation_scenarios == 7,
  
  fare_adjusted_validation$duplicate_records == 0,
  
  fare_adjusted_validation$complete_score_records == 30156,
  
  fare_adjusted_validation$missing_score_records == 2394,
  
  fare_adjusted_validation$invalid_scores == 0,
  
  fare_adjusted_validation$missing_score_changes == 0,
  
  fare_adjusted_validation$invalid_financial_penalties == 0,
  
  fare_adjusted_validation$invalid_net_improvements == 0,
  
  fare_adjusted_validation$
    maximum_score_identity_difference == 0,
  
  fare_adjusted_validation$
    maximum_residual_cost_difference < 0.01,
  
  fare_adjusted_validation$integrated_population == 8483844,
  
  fare_adjusted_validation$original_fields_changed == 0,
  
  all(
    fare_adjusted_baseline_validation$score_mismatches == 0
  ),
  
  all(
    fare_adjusted_baseline_validation$
      missing_score_mismatches == 0
  ),
  
  all(
    fare_adjusted_baseline_validation$
      financial_flag_mismatches == 0
  ),
  
  all(
    fare_adjusted_baseline_validation$
      missing_financial_flag_mismatches == 0
  ),
  
  all(
    fare_adjusted_baseline_validation$
      maximum_residual_difference < 0.01
  ),
  
  fare_adjusted_unaffected_validation$
    score_mismatches == 0,
  
  fare_adjusted_unaffected_validation$
    missing_score_mismatches == 0,
  
  fare_adjusted_unaffected_validation$
    financial_flag_mismatches == 0,
  
  fare_adjusted_unaffected_validation$
    missing_financial_flag_mismatches == 0,
  
  fare_adjusted_unaffected_validation$
    residual_mismatches == 0,
  
  fare_adjusted_unaffected_validation$
    unexpected_fare_adjustments == 0,
  
  all(
    fare_adjusted_deficit_validation$deficit_count_match
  ),
  
  all(
    fare_adjusted_deficit_validation$new_deficit_count_match
  ),
  
  all(
    fare_adjusted_distribution_validation$score_count_match
  ),
  
  all(
    fare_adjusted_distribution_validation$total_count_match
  ),
  
  all(
    fare_adjusted_distribution_validation$transition_count_match
  ),
  
  all(
    fare_adjusted_offset_validation$improvement_count_match
  )
)

message("All fare-adjusted disadvantage checks passed.")

# Document fare-adjusted methodology

fare_adjusted_methodology <- tribble(
  ~parameter, ~definition,
  
  "Original cumulative disadvantage",
  "Sum of environmental, original geographic and original financial disadvantage",
  
  "Expanded cumulative disadvantage",
  "Sum of environmental, expanded geographic and original financial disadvantage",
  
  "Fare-adjusted cumulative disadvantage",
  "Sum of environmental, expanded geographic and scenario-adjusted financial disadvantage",
  
  "Environmental disadvantage",
  "Reliable HVI assignment with a score of four or five",
  
  "Original geographic disadvantage",
  "Representative point more than half a mile from a subway or Staten Island Railway entrance",
  
  "Expanded geographic disadvantage",
  "Representative point more than half a mile from the expanded rail access network",
  
  "Financial disadvantage",
  "Negative modeled monthly residual after essential expenditure and transportation costs",
  
  "Fare adjustment population",
  "77 census tracts newly covered by commuter rail",
  
  "Other census tracts",
  "Original financial indicators retained",
  
  "Housing scenarios",
  "Single adult living alone and single adult sharing housing costs",
  
  "Transportation scenarios",
  "Seven transportation fare scenarios based on 2024 fare assumptions",
  
  "Subway baseline",
  "Expanded geographic network with original subway transportation expenditure retained as a counterfactual",
  
  "Geographic score improvement",
  "Original cumulative score minus expanded cumulative score",
  
  "Financial score penalty",
  "Fare-adjusted cumulative score minus expanded cumulative score",
  
  "Net score improvement",
  "Original cumulative score minus fare-adjusted cumulative score",
  
  "Geographic benefit offset",
  "A geographic score improvement counterbalanced by a newly created financial disadvantage",
  
  "Financial resilience",
  "Separate supplementary indicator based on potential savings after modeled essential expenditures",
  
  "Savings thresholds",
  "Researcher-defined thresholds of 5%, 10% and 20% of modeled net income",
  
  "Missing data",
  "Missing disadvantage components propagate to the cumulative score",
  
  "Population interpretation",
  "Population residing in classified census tracts, not individuals experiencing the modeled outcome",
  
  "Accessibility interpretation",
  "Straight-line proximity from representative points, not actual walking distance or observed travel behavior",
  
  "Commuter rail interpretation",
  "Illustrative fare scenarios, not observed fare purchases or verified individual commuting patterns",
  
  "Income requirements",
  "Additional after-tax income required while modeled expenditures remain constant",
  
  "Original indicators",
  "All original supplementary indicators preserved without modification",
  
  "Fare source limitation",
  "Historical fare assumptions require independent verification before publication"
)

fare_adjusted_methodology %>%
  print(n = Inf, width = Inf)

# Export tract-level scenario indicators

write_csv(
  fare_adjusted_citywide,
  "data_processed/nyc_fare_adjusted_citywide_scenarios.csv",
  na = ""
)

write_csv(
  fare_adjusted_newly_covered,
  "data_processed/nyc_fare_adjusted_newly_covered.csv",
  na = ""
)

# Export cumulative disadvantage summaries

write_csv(
  fare_adjusted_disadvantage_summary,
  "data_processed/nyc_fare_adjusted_disadvantage_summary.csv"
)

write_csv(
  fare_adjusted_transition_summary,
  "data_processed/nyc_fare_adjusted_transition_summary.csv"
)

write_csv(
  fare_adjusted_population_summary,
  "data_processed/nyc_fare_adjusted_population_summary.csv",
  na = ""
)

write_csv(
  fare_adjusted_borough_summary,
  "data_processed/nyc_fare_adjusted_borough_summary.csv"
)

# Export geographic benefit offset indicators

write_csv(
  fare_adjusted_offset_summary,
  "data_processed/nyc_fare_adjusted_offset_summary.csv"
)

write_csv(
  fare_adjusted_offset_tracts,
  "data_processed/nyc_fare_adjusted_offset_tracts.csv",
  na = ""
)

# Export financial resilience summaries

write_csv(
  fare_adjusted_resilience_summary,
  "data_processed/nyc_fare_adjusted_resilience_summary.csv"
)

write_csv(
  fare_adjusted_financial_summary,
  "data_processed/nyc_fare_adjusted_financial_summary.csv"
)

# Export wide-format and mapping indicators

write_csv(
  fare_adjusted_wide,
  "data_processed/nyc_fare_adjusted_wide.csv",
  na = ""
)

write_csv(
  fare_adjusted_mapping_indicators,
  "data_processed/nyc_fare_adjusted_mapping_indicators.csv",
  na = ""
)

write_csv(
  tracts_fare_adjusted,
  "data_processed/nyc_tract_fare_adjusted_indicators.csv",
  na = ""
)

# Export validation documentation

write_csv(
  fare_adjusted_baseline_validation,
  "documentation/fare_adjusted_baseline_validation.csv"
)

write_csv(
  fare_adjusted_unaffected_validation,
  "documentation/fare_adjusted_unaffected_validation.csv"
)

write_csv(
  fare_adjusted_deficit_validation,
  "documentation/fare_adjusted_deficit_validation.csv"
)

write_csv(
  fare_adjusted_distribution_validation,
  "documentation/fare_adjusted_distribution_validation.csv"
)

write_csv(
  fare_adjusted_offset_validation,
  "documentation/fare_adjusted_offset_validation.csv"
)

write_csv(
  fare_adjusted_original_fields_validation,
  "documentation/fare_adjusted_original_fields_validation.csv"
)

write_csv(
  fare_adjusted_validation,
  "documentation/fare_adjusted_validation.csv"
)

write_csv(
  fare_adjusted_methodology,
  "documentation/fare_adjusted_methodology.csv"
)

message("Fare-adjusted cumulative disadvantage analysis completed.")

# 8A. Correct population aggregation ------------------------

# Recalculate geographic benefits and financial penalties

fare_adjusted_offset_summary <-
  fare_adjusted_newly_covered %>%
  group_by(
    housing,
    scenario_id,
    scenario
  ) %>%
  summarise(
    newly_covered_tracts = n(),
    
    complete_tracts =
      sum(!is.na(fare_adjusted_score)),
    
    incomplete_tracts =
      sum(is.na(fare_adjusted_score)),
    
    geographic_improvement_tracts =
      sum(
        geographic_score_improvement > 0,
        na.rm = TRUE
      ),
    
    newly_financially_disadvantaged =
      sum(
        financial_score_penalty > 0,
        na.rm = TRUE
      ),
    
    geographic_benefits_offset =
      sum(
        geographic_benefit_offset,
        na.rm = TRUE
      ),
    
    net_improvement_tracts =
      sum(
        net_score_improvement > 0,
        na.rm = TRUE
      ),
    
    net_unchanged_tracts =
      sum(
        net_score_improvement == 0,
        na.rm = TRUE
      ),
    
    net_worsened_tracts =
      sum(
        net_score_improvement < 0,
        na.rm = TRUE
      ),
    
    population_benefits_offset =
      sum(
        population[geographic_benefit_offset %in% TRUE]
      ),
    
    population_net_improvement =
      sum(
        population[net_score_improvement %in% 1]
      ),
    
    population_complete =
      sum(
        population[!is.na(fare_adjusted_score)]
      ),
    
    population_incomplete =
      sum(
        population[is.na(fare_adjusted_score)]
      ),
    
    population =
      sum(population),
    
    .groups = "drop"
  ) %>%
  mutate(
    geographic_benefits_offset_pct =
      geographic_benefits_offset /
      geographic_improvement_tracts * 100,
    
    net_improvement_pct =
      net_improvement_tracts /
      complete_tracts * 100,
    
    population_benefits_offset_pct =
      population_benefits_offset /
      population_complete * 100,
    
    population_net_improvement_pct =
      population_net_improvement /
      population_complete * 100
  )

fare_adjusted_offset_summary %>%
  print(n = Inf, width = Inf)

# Independently calculate affected populations

fare_adjusted_population_crosscheck <-
  fare_adjusted_offset_tracts %>%
  group_by(
    housing,
    scenario_id
  ) %>%
  summarise(
    independent_offset_population =
      sum(population),
    
    .groups = "drop"
  )

# Validate corrected population totals

fare_adjusted_population_validation <-
  fare_adjusted_offset_summary %>%
  left_join(
    fare_adjusted_population_crosscheck,
    by = c("housing", "scenario_id"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    independent_offset_population =
      replace_na(
        independent_offset_population,
        0
      ),
    
    offset_population_match =
      population_benefits_offset ==
      independent_offset_population,
    
    complete_population_match =
      population_benefits_offset +
      population_net_improvement ==
      population_complete,
    
    total_population_match =
      population_complete +
      population_incomplete ==
      population
  ) %>%
  select(
    housing,
    scenario_id,
    population,
    population_complete,
    population_incomplete,
    population_benefits_offset,
    population_net_improvement,
    independent_offset_population,
    offset_population_match,
    complete_population_match,
    total_population_match
  )

fare_adjusted_population_validation %>%
  print(n = Inf, width = Inf)

# Validate corrected population aggregation

stopifnot(
  nrow(fare_adjusted_offset_summary) == 14,
  
  all(
    fare_adjusted_offset_summary$population ==
      232367
  ),
  
  all(
    fare_adjusted_offset_summary$population_complete ==
      231922
  ),
  
  all(
    fare_adjusted_offset_summary$population_incomplete ==
      445
  ),
  
  !anyNA(
    fare_adjusted_offset_summary$
      population_benefits_offset
  ),
  
  all(
    fare_adjusted_population_validation$
      offset_population_match
  ),
  
  all(
    fare_adjusted_population_validation$
      complete_population_match
  ),
  
  all(
    fare_adjusted_population_validation$
      total_population_match
  )
)

# Review population implications

fare_adjusted_offset_summary %>%
  select(
    housing,
    scenario_id,
    scenario,
    geographic_benefits_offset,
    geographic_benefits_offset_pct,
    population_benefits_offset,
    population_benefits_offset_pct,
    population_net_improvement
  ) %>%
  print(n = Inf, width = Inf)

# Export corrected summary

write_csv(
  fare_adjusted_offset_summary,
  "data_processed/nyc_fare_adjusted_offset_summary.csv"
)

# Export additional validation

write_csv(
  fare_adjusted_population_validation,
  "documentation/fare_adjusted_population_validation.csv"
)

message("Population aggregation corrected and validated.")

