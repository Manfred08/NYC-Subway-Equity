# NYC Subway Equity
# Final data visualizations
# Manfred Yuen
# NYU Wagner
# December 2026

# 1. Setup and data import -----------------------------------

library(tidyverse)
library(scales)

# Create output directories

dir.create(
  "charts/final",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "documentation",
  showWarnings = FALSE
)

# Import final analytical datasets

tracts_final <- read_csv(
  "data_processed/nyc_tract_affordability_final.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE
)

commuter_final <- read_csv(
  "data_processed/nyc_commuter_affordability_final_long.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE
)

fare_adjusted_final <- read_csv(
  "data_processed/nyc_fare_adjusted_citywide_final.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE
)

commuter_wide <- read_csv(
  "data_processed/nyc_commuter_affordability_wide.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE
)

# Import subway service indicators

service_frequency <- read_csv(
  "data_processed/nyc_service_frequency_long.csv",
  show_col_types = FALSE
)

station_complexes <- read_csv(
  "data_processed/nyc_station_complex_indicators.csv",
  show_col_types = FALSE
)

# Import publication summaries

publication_commuter <- read_csv(
  "data_processed/nyc_publication_commuter_summary.csv",
  show_col_types = FALSE
)

publication_resilience <- read_csv(
  "data_processed/nyc_publication_resilience_chart.csv",
  show_col_types = FALSE
)

publication_income <- read_csv(
  "data_processed/nyc_publication_income_chart.csv",
  show_col_types = FALSE
)

publication_disadvantage <- read_csv(
  "data_processed/nyc_publication_disadvantage_chart.csv",
  show_col_types = FALSE
)

# Inspect analytical inputs

visualization_inputs <- list(
  tracts_final = tracts_final,
  commuter_final = commuter_final,
  fare_adjusted_final = fare_adjusted_final,
  commuter_wide = commuter_wide,
  service_frequency = service_frequency,
  station_complexes = station_complexes,
  publication_commuter = publication_commuter,
  publication_resilience = publication_resilience,
  publication_income = publication_income,
  publication_disadvantage = publication_disadvantage
)

visualization_input_check <- imap_dfr(
  visualization_inputs,
  function(data, dataset_name) {
    
    tibble(
      dataset = dataset_name,
      rows = nrow(data),
      columns = ncol(data),
      parsing_problems = nrow(problems(data))
    )
  }
)

print(
  visualization_input_check,
  n = Inf,
  width = Inf
)

# Validate analytical inputs

stopifnot(
  nrow(tracts_final) == 2325,
  n_distinct(tracts_final$geoid) == 2325,
  sum(tracts_final$population) == 8483844,
  nrow(commuter_final) == 1078,
  nrow(fare_adjusted_final) == 32550,
  nrow(commuter_wide) == 77,
  nrow(service_frequency) == 1335,
  nrow(station_complexes) == 445,
  nrow(publication_commuter) == 14,
  nrow(publication_resilience) == 56,
  nrow(publication_income) == 56,
  nrow(publication_disadvantage) == 64,
  
  all(
    visualization_input_check$parsing_problems == 0
  )
)

# Export input validation

write_csv(
  visualization_input_check,
  "documentation/final_visualization_input_check.csv"
)


# 1.1. Visualization category order -------------------------

borough_order <- c(
  "Bronx",
  "Brooklyn",
  "Manhattan",
  "Queens",
  "Staten Island"
)

housing_order <- c(
  "Solo housing",
  "Shared housing"
)

accessibility_order <- c(
  "Subway and SIR only",
  "Both rail networks",
  "Commuter rail only",
  "Neither rail network"
)

scenario_order <- c(
  "S0",
  "S3",
  "S1",
  "S2",
  "S6",
  "S4",
  "S5"
)

scenario_labels <- c(
  "S0" = "Subway baseline",
  "S1" = "Off-peak tickets",
  "S2" = "Peak tickets",
  "S3" = "Monthly rail pass",
  "S4" = "Off-peak tickets + subway",
  "S5" = "Peak tickets + subway",
  "S6" = "Monthly rail pass + subway"
)

resilience_order <- c(
  "Financial deficit",
  "Severe financial vulnerability",
  "Limited financial resilience",
  "Moderate financial resilience",
  "Greater financial resilience"
)

resilience_labels <- c(
  "Financial deficit" = "Financial deficit",
  "Severe financial vulnerability" = "0–5%",
  "Limited financial resilience" = "5–10%",
  "Moderate financial resilience" = "10–20%",
  "Greater financial resilience" = "20% or more"
)


# 1.2. Unified visualization color palette ------------------

# Geographic accessibility

accessibility_colors <- c(
  "Subway and SIR only" = "#0072B2",
  "Both rail networks" = "#CC79A7",
  "Commuter rail only" = "#E69F00",
  "Neither rail network" = "#D9D9D9"
)

accessibility_labels <- c(
  "Subway and SIR only" = "Subway & SIR only",
  "Both rail networks" = "Both networks",
  "Commuter rail only" = "LIRR & Metro-North only",
  "Neither rail network" = "Neither network"
)

accessibility_text_colors <- c(
  "Subway and SIR only" = "#FFFFFF",
  "Both rail networks" = "#222222",
  "Commuter rail only" = "#222222",
  "Neither rail network" = "#333333"
)

# Housing arrangements

housing_colors <- c(
  "Solo housing" = "#D55E00",
  "Shared housing" = "#0072B2"
)

# Financial resilience

resilience_colors <- c(
  "Financial deficit" = "#9E2A2B",
  "Severe financial vulnerability" = "#D55E00",
  "Limited financial resilience" = "#E69F00",
  "Moderate financial resilience" = "#80B8A5",
  "Greater financial resilience" = "#007A5E"
)

# Cumulative disadvantage

disadvantage_colors <- c(
  "0" = "#E5E7EB",
  "1" = "#E9B872",
  "2" = "#D97757",
  "3" = "#9E2A2B",
  "Missing" = "#9CA3AF"
)

# Environmental indicators

environmental_colors <- c(
  "Surface temperature" = "#D55E00",
  "Air temperature" = "#0072B2"
)

# Rail transportation modes

railroad_colors <- c(
  "NYC Subway" = "#0072B2",
  "Staten Island Railway" = "#56B4E9",
  "Long Island Rail Road" = "#E69F00",
  "Metro-North Railroad" = "#CC79A7"
)

# Borough comparisons

borough_colors <- c(
  "Bronx" = "#009E73",
  "Brooklyn" = "#0072B2",
  "Manhattan" = "#D55E00",
  "Queens" = "#CC79A7",
  "Staten Island" = "#E69F00"
)

# Income and expenditure

expenditure_colors <- c(
  "Taxes" = "#969696",
  "Housing" = "#0072B2",
  "Food" = "#E69F00",
  "Healthcare" = "#CC79A7",
  "Technology" = "#56B4E9",
  "Miscellaneous" = "#C5B9A3",
  "Transportation" = "#D55E00",
  "Remaining income" = "#009E73",
  "Financial deficit" = "#9E2A2B"
)

# Additional income requirements

income_target_colors <- c(
  "5%" = "#E9B872",
  "10%" = "#D97757",
  "20%" = "#9E2A2B"
)

# Common annotation colors

positive_color <- "#007A5E"
negative_color <- "#9E2A2B"
highlight_color <- "#9A6500"
neutral_color <- "#666666"


# 1.3. Unified visualization theme --------------------------

final_theme <- theme_minimal(
  base_size = 13,
  base_family = "sans"
) +
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.title = element_text(
      face = "bold",
      size = 21,
      color = "#222222",
      lineheight = 1.1,
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#444444",
      lineheight = 1.2,
      margin = margin(b = 12)
    ),
    
    plot.caption = element_text(
      size = 10.5,
      color = "#555555",
      hjust = 0,
      lineheight = 1.2,
      margin = margin(t = 14)
    ),
    
    plot.title.position = "plot",
    plot.caption.position = "plot",
    
    axis.title = element_text(
      size = 12,
      color = "#333333"
    ),
    
    axis.text = element_text(
      size = 11.5,
      color = "#333333"
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major = element_line(
      color = "#E8E8E8",
      linewidth = 0.4
    ),
    
    legend.position = "top",
    
    legend.justification = "left",
    
    legend.box.just = "left",
    
    legend.title = element_text(
      size = 11.5,
      face = "bold"
    ),
    
    legend.text = element_text(
      size = 11.5,
      color = "#333333"
    ),
    
    legend.key.size = grid::unit(
      0.55,
      "cm"
    ),
    
    legend.box.spacing = grid::unit(
      0.1,
      "cm"
    ),
    
    legend.margin = margin(
      0, 0, 10, 0
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 13
    ),
    
    plot.margin = margin(
      20, 25, 20, 20
    )
  )


# 1.4. Common chart export function -------------------------

save_final_chart <- function(
    plot,
    filename,
    width = 11,
    height = 8
) {
  
  ggsave(
    filename = file.path(
      "charts/final",
      filename
    ),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}

message(
  "Final visualization setup completed."
)


# 2. Chart 1: Geographic rail accessibility ------------------

# Validate geographic indicators

stopifnot(
  !anyNA(tracts_final$original_rail_within_half_mile),
  !anyNA(tracts_final$commuter_rail_within_half_mile),
  !anyNA(tracts_final$expanded_rail_within_half_mile),
  !anyNA(tracts_final$newly_covered_by_commuter_rail),
  
  all(
    tracts_final$expanded_rail_within_half_mile ==
      (
        tracts_final$original_rail_within_half_mile |
          tracts_final$commuter_rail_within_half_mile
      )
  ),
  
  all(
    tracts_final$newly_covered_by_commuter_rail ==
      (
        !tracts_final$original_rail_within_half_mile &
          tracts_final$commuter_rail_within_half_mile
      )
  )
)

# Classify geographic accessibility

chart1_tracts <- tracts_final %>%
  transmute(
    geoid,
    borough = boroname,
    population,
    
    original_access =
      original_rail_within_half_mile,
    
    commuter_access =
      commuter_rail_within_half_mile,
    
    accessibility = case_when(
      original_access & commuter_access ~
        "Both rail networks",
      
      original_access & !commuter_access ~
        "Subway and SIR only",
      
      !original_access & commuter_access ~
        "Commuter rail only",
      
      TRUE ~
        "Neither rail network"
    )
  )

chart1_tracts %>%
  count(accessibility)


# 2.1. Summarize geographic accessibility -------------------

# Borough summary

chart1_borough <- chart1_tracts %>%
  group_by(borough, accessibility) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  )

# Citywide summary

chart1_citywide <- chart1_tracts %>%
  group_by(accessibility) %>%
  summarise(
    census_tracts = n(),
    population = sum(population),
    .groups = "drop"
  ) %>%
  mutate(
    borough = "New York City"
  )

# Combine geographic summaries

chart1_data <- bind_rows(
  chart1_borough,
  chart1_citywide
) %>%
  complete(
    borough,
    accessibility = accessibility_order,
    fill = list(
      census_tracts = 0,
      population = 0
    )
  ) %>%
  group_by(borough) %>%
  mutate(
    total_tracts = sum(census_tracts),
    tract_share = census_tracts / total_tracts,
    
    total_population = sum(population),
    population_share = population / total_population
  ) %>%
  ungroup() %>%
  mutate(
    borough = factor(
      borough,
      levels = rev(
        c(borough_order, "New York City")
      )
    ),
    
    accessibility = factor(
      accessibility,
      levels = accessibility_order
    )
  ) %>%
  arrange(borough, accessibility) %>%
  group_by(borough) %>%
  mutate(
    segment_end = cumsum(tract_share),
    segment_start = segment_end - tract_share,
    segment_midpoint = segment_start + tract_share / 2,
    
    percentage_label = if_else(
      tract_share >= 0.07,
      percent(tract_share, accuracy = 0.1),
      ""
    )
  ) %>%
  ungroup()

print(
  chart1_data,
  n = Inf,
  width = Inf
)


# 2.2. Geographic improvement summary -----------------------

chart1_improvements <- chart1_data %>%
  group_by(borough) %>%
  summarise(
    total_tracts = sum(census_tracts),
    
    subway_sir_only = sum(
      census_tracts[
        accessibility == "Subway and SIR only"
      ]
    ),
    
    both_networks = sum(
      census_tracts[
        accessibility == "Both rail networks"
      ]
    ),
    
    commuter_rail_only = sum(
      census_tracts[
        accessibility == "Commuter rail only"
      ]
    ),
    
    neither_network = sum(
      census_tracts[
        accessibility == "Neither rail network"
      ]
    ),
    
    original_coverage =
      subway_sir_only + both_networks,
    
    commuter_coverage =
      commuter_rail_only + both_networks,
    
    newly_covered =
      commuter_rail_only,
    
    expanded_coverage =
      original_coverage + newly_covered,
    
    original_coverage_pct =
      original_coverage / total_tracts * 100,
    
    commuter_coverage_pct =
      commuter_coverage / total_tracts * 100,
    
    expanded_coverage_pct =
      expanded_coverage / total_tracts * 100,
    
    improvement_pp =
      expanded_coverage_pct - original_coverage_pct,
    
    newly_covered_population = sum(
      population[
        accessibility == "Commuter rail only"
      ]
    ),
    
    .groups = "drop"
  ) %>%
  arrange(desc(borough))

print(
  chart1_improvements,
  n = Inf,
  width = Inf
)

# Citywide results

chart1_validation <- chart1_improvements %>%
  filter(borough == "New York City")


# 2.3. Validate geographic results --------------------------

chart1_share_validation <- chart1_data %>%
  group_by(borough) %>%
  summarise(
    total_share = sum(tract_share),
    .groups = "drop"
  )

stopifnot(
  nrow(chart1_tracts) == 2325,
  n_distinct(chart1_tracts$geoid) == 2325,
  nrow(chart1_data) == 24,
  nrow(chart1_improvements) == 6,
  !anyNA(chart1_data$accessibility),
  
  all(
    abs(
      chart1_share_validation$total_share - 1
    ) < 1e-8
  ),
  
  chart1_validation$total_tracts == 2325,
  chart1_validation$subway_sir_only == 1352,
  chart1_validation$both_networks == 195,
  chart1_validation$commuter_rail_only == 77,
  chart1_validation$neither_network == 701,
  chart1_validation$original_coverage == 1547,
  chart1_validation$commuter_coverage == 272,
  chart1_validation$expanded_coverage == 1624,
  chart1_validation$newly_covered_population == 232367,
  
  sum(
    chart1_tracts$borough == "Queens" &
      chart1_tracts$accessibility ==
      "Commuter rail only"
  ) == 63,
  
  sum(
    chart1_tracts$borough == "Bronx" &
      chart1_tracts$accessibility ==
      "Commuter rail only"
  ) == 14
)

message(
  "Chart 1 geographic validation completed."
)


# 2.4. Prepare visualization settings -----------------------

# Borough positions

chart1_positions <- c(
  "Bronx" = 7,
  "Brooklyn" = 6,
  "Manhattan" = 5,
  "Queens" = 4,
  "Staten Island" = 3,
  "New York City" = 1.5
)

chart1_plot_data <- chart1_data %>%
  mutate(
    borough_position = unname(
      chart1_positions[as.character(borough)]
    )
  )

# Additional commuter rail coverage

chart1_annotations <- chart1_improvements %>%
  filter(newly_covered > 0) %>%
  mutate(
    borough_position = unname(
      chart1_positions[as.character(borough)]
    ),
    
    improvement_label = paste0(
      "+",
      comma(newly_covered)
    )
  )

# Simplified legend labels

chart1_legend_labels <- c(
  "Subway and SIR only" = "Subway/SIR only",
  "Both rail networks" = "Both networks",
  "Commuter rail only" = "Commuter rail only",
  "Neither rail network" = "Neither"
)

# Chart subtitle

chart1_subtitle <- paste0(
  "Including Long Island Rail Road and Metro-North brings ",
  comma(chart1_validation$newly_covered),
  " additional census tracts\n",
  "within half a mile of rail, increasing citywide coverage from ",
  
  number(
    chart1_validation$original_coverage_pct,
    accuracy = 0.1
  ),
  
  "% to ",
  
  number(
    chart1_validation$expanded_coverage_pct,
    accuracy = 0.1
  ),
  
  "%."
)


# 2.5. Create final visualization ---------------------------

chart1 <- chart1_plot_data %>%
  ggplot(
    aes(
      x = tract_share,
      y = borough_position,
      fill = accessibility
    )
  ) +
  
  # Geographic accessibility bars
  
  geom_col(
    width = 0.80,
    orientation = "y",
    position = position_stack(
      reverse = TRUE
    )
  ) +
  
  # Percentage labels
  
  geom_text(
    aes(
      x = segment_midpoint,
      label = percentage_label,
      color = accessibility
    ),
    size = 4.3,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  # Separate citywide summary
  
  geom_hline(
    yintercept = 2.25,
    color = "#CCCCCC",
    linewidth = 0.5
  ) +
  
  # Additional coverage column heading
  
  annotate(
    "text",
    x = 1.105,
    y = 7.65,
    label = "Additional\ntracts near rail",
    size = 3.5,
    fontface = "bold",
    color = highlight_color,
    lineheight = 1
  ) +
  
  # Additional commuter rail coverage
  
  geom_text(
    data = chart1_annotations,
    aes(
      x = 1.105,
      y = borough_position,
      label = improvement_label
    ),
    inherit.aes = FALSE,
    size = 4.2,
    fontface = "bold",
    color = highlight_color
  ) +
  
  # Accessibility colors
  
  scale_fill_manual(
    values = accessibility_colors,
    breaks = accessibility_order,
    labels = chart1_legend_labels
  ) +
  
  scale_color_manual(
    values = accessibility_text_colors
  ) +
  
  # Horizontal axis
  
  scale_x_continuous(
    breaks = seq(0, 1, 0.25),
    labels = label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  
  # Vertical axis
  
  scale_y_continuous(
    breaks = unname(chart1_positions),
    labels = names(chart1_positions),
    expand = expansion(add = c(0.5, 0.35))
  ) +
  
  coord_cartesian(
    xlim = c(0, 1.22),
    clip = "off"
  ) +
  
  # Chart title and source notes
  
  labs(
    title =
      "Commuter rail helps fill NYC's rail access gaps",
    
    subtitle = chart1_subtitle,
    
    x = "Percentage of census tracts",
    y = NULL,
    
    fill = "Rail networks within half a mile",
    
    caption = paste0(
      "SIR = Staten Island Railway. ",
      "Commuter rail = Long Island Rail Road and Metro-North.\n",
      
      "Census tracts are small geographic areas used ",
      "to report local population statistics.\n",
      
      "Distances are measured from representative points, ",
      "not along walking routes. All 2,325 tracts are included.\n",
      
      "Source: MTA rail inventories; ",
      "NYC 2020 census tract boundaries."
    )
  ) +
  
  final_theme +
  
  # Chart-specific formatting
  
  theme(
    panel.grid.major.y = element_blank(),
    
    axis.text.y = element_text(
      face = "bold",
      size = 12.5
    ),
    
    axis.text.x = element_text(
      size = 11.5
    ),
    
    axis.title.x = element_text(
      size = 12,
      margin = margin(t = 8)
    ),
    
    legend.position = "top",
    
    legend.direction = "horizontal",
    
    legend.text = element_text(
      size = 11
    ),
    
    legend.key.width = grid::unit(
      0.65, "cm"
    ),
    
    legend.spacing.x = grid::unit(
      0.2, "cm"
    ),
    
    plot.caption = element_text(
      size = 10,
      lineheight = 1.2,
      hjust = 0,
      margin = margin(t = 12)
    )
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 1,
      byrow = TRUE,
      title.position = "top"
    )
  )

# Display chart

chart1


# 2.6. Export final chart and supporting data ----------------

save_final_chart(
  plot = chart1,
  filename = "01_geographic_accessibility.png",
  width = 11,
  height = 9
)

write_csv(
  chart1_data,
  "data_processed/nyc_final_chart01_accessibility.csv"
)

write_csv(
  chart1_improvements,
  "data_processed/nyc_final_chart01_improvements.csv"
)

# Validate chart export

stopifnot(
  file.exists(
    "charts/final/01_geographic_accessibility.png"
  ),
  
  file.size(
    "charts/final/01_geographic_accessibility.png"
  ) > 0
)

message(
  "Final Chart 1 completed and exported."
)

# 3. Chart 2: Unequal subway service -------------------------

# Import station complex indicators

station_complexes <- read_csv(
  "data_processed/nyc_station_complex_indicators.csv",
  col_types = cols(
    complex_id = col_character()
  ),
  show_col_types = FALSE
)

# Inspect imported dataset

dim(station_complexes)

names(station_complexes)

# Select subway station complexes

chart2_complexes <- station_complexes %>%
  filter(transit_mode == "subway") %>%
  select(
    complex_id,
    borough,
    transit_mode,
    departures_per_hour_am,
    departures_per_hour_midday,
    departures_per_hour_pm,
    avg_selected_frequency,
    midday_service_reduction_pct
  )

# Inspect subway station complexes

dim(chart2_complexes)

glimpse(chart2_complexes)

chart2_complexes %>%
  count(borough)

# Validate subway station complexes

stopifnot(
  nrow(chart2_complexes) == 424,
  n_distinct(chart2_complexes$complex_id) == 424,
  n_distinct(chart2_complexes$borough) == 4,
  !anyNA(chart2_complexes),
  
  all(chart2_complexes$departures_per_hour_am >= 0),
  all(chart2_complexes$departures_per_hour_midday >= 0),
  all(chart2_complexes$departures_per_hour_pm >= 0)
)

message("Chart 2 input validation completed.")


# 3.1. Summarize subway service by borough ------------------

chart2_summary <- chart2_complexes %>%
  group_by(borough) %>%
  summarise(
    station_complexes = n(),
    
    morning_frequency =
      mean(departures_per_hour_am),
    
    midday_frequency =
      mean(departures_per_hour_midday),
    
    evening_frequency =
      mean(departures_per_hour_pm),
    
    average_frequency =
      mean(avg_selected_frequency),
    
    midday_reduction_pct =
      mean(midday_service_reduction_pct),
    
    .groups = "drop"
  ) %>%
  arrange(desc(average_frequency))

# Inspect borough service summary

print(
  chart2_summary,
  n = Inf,
  width = Inf
)

# Compare Manhattan and the Bronx

chart2_manhattan <- chart2_summary %>%
  filter(borough == "Manhattan") %>%
  pull(average_frequency)

chart2_bronx <- chart2_summary %>%
  filter(borough == "Bronx") %>%
  pull(average_frequency)

chart2_frequency_ratio <-
  chart2_manhattan / chart2_bronx

chart2_frequency_difference <-
  chart2_manhattan - chart2_bronx

# Summarize frequency comparison

chart2_comparison <- tibble(
  manhattan_frequency = chart2_manhattan,
  bronx_frequency = chart2_bronx,
  frequency_difference = chart2_frequency_difference,
  frequency_ratio = chart2_frequency_ratio
)

print(
  chart2_comparison,
  width = Inf
)

# Validate borough summary

stopifnot(
  nrow(chart2_summary) == 4,
  sum(chart2_summary$station_complexes) == 424,
  
  chart2_summary$borough[1] == "Manhattan",
  chart2_summary$borough[4] == "Bronx",
  
  abs(chart2_frequency_ratio - 1.97) < 0.02
)


# 3.2. Prepare visualization data --------------------------

# Define service period order

chart2_period_order <- c(
  "Morning",
  "Midday",
  "Evening"
)

# Convert service indicators to long format

chart2_data <- chart2_summary %>%
  select(
    borough,
    station_complexes,
    morning_frequency,
    midday_frequency,
    evening_frequency
  ) %>%
  pivot_longer(
    cols = c(
      morning_frequency,
      midday_frequency,
      evening_frequency
    ),
    names_to = "service_period",
    values_to = "departures_per_hour"
  ) %>%
  mutate(
    service_period = recode(
      service_period,
      "morning_frequency" = "Morning",
      "midday_frequency" = "Midday",
      "evening_frequency" = "Evening"
    ),
    
    service_period = factor(
      service_period,
      levels = chart2_period_order
    ),
    
    period_position =
      as.numeric(service_period),
    
    borough = factor(
      borough,
      levels = borough_order
    ),
    
    frequency_label = number(
      departures_per_hour,
      accuracy = 0.1
    )
  ) %>%
  arrange(borough, service_period)

# Inspect visualization data

print(
  chart2_data,
  n = Inf,
  width = Inf
)

# Validate visualization data

stopifnot(
  nrow(chart2_data) == 12,
  !anyNA(chart2_data),
  
  all(
    chart2_data %>%
      count(borough) %>%
      pull(n) == 3
  )
)


# 3.3. Prepare visualization settings ----------------------

# High-contrast borough colors

chart2_colors <- c(
  "Manhattan" = "#D55E00",
  "Queens" = "#A23B92",
  "Brooklyn" = "#0072B2",
  "Bronx" = "#007A5E"
)

# Borough line styles

chart2_line_types <- c(
  "Manhattan" = "solid",
  "Queens" = "longdash",
  "Brooklyn" = "solid",
  "Bronx" = "dotted"
)

# Borough marker shapes

chart2_shapes <- c(
  "Manhattan" = 21,
  "Queens" = 23,
  "Brooklyn" = 22,
  "Bronx" = 24
)

# Evening borough label positions

chart2_label_positions <- c(
  "Manhattan" = 45.4,
  "Queens" = 31.5,
  "Brooklyn" = 26.5,
  "Bronx" = 20.5
)

# Prepare direct borough labels

chart2_labels <- chart2_data %>%
  filter(service_period == "Evening") %>%
  mutate(
    label_position = unname(
      chart2_label_positions[
        as.character(borough)
      ]
    ),
    
    borough_label = paste0(
      borough,
      "  ",
      frequency_label
    )
  )

# Position morning and midday numerical labels

chart2_value_labels <- chart2_data %>%
  filter(service_period != "Evening") %>%
  mutate(
    label_position = case_when(
      
      borough == "Manhattan" ~
        departures_per_hour + 2.5,
      
      borough == "Queens" &
        service_period == "Morning" ~
        departures_per_hour + 3,
      
      borough == "Queens" &
        service_period == "Midday" ~
        departures_per_hour - 3.8,
      
      borough == "Brooklyn" &
        service_period == "Morning" ~
        departures_per_hour - 2.5,
      
      borough == "Brooklyn" &
        service_period == "Midday" ~
        departures_per_hour + 3,
      
      borough == "Bronx" &
        service_period == "Morning" ~
        departures_per_hour - 3.2,
      
      borough == "Bronx" &
        service_period == "Midday" ~
        departures_per_hour - 5.9
    ),
    
    label_x = case_when(
      
      borough == "Brooklyn" &
        service_period == "Morning" ~
        period_position + 0.08,
      
      borough == "Queens" &
        service_period == "Midday" ~
        period_position + 0.08,
      
      borough == "Bronx" &
        service_period == "Midday" ~
        period_position - 0.08,
      
      TRUE ~ period_position
    )
  )

# Validate label positions

stopifnot(
  nrow(chart2_labels) == 4,
  nrow(chart2_value_labels) == 8,
  !anyNA(chart2_labels$label_position),
  !anyNA(chart2_value_labels$label_position),
  !anyNA(chart2_value_labels$label_x)
)

# Prepare shortened horizontal gridlines

chart2_major_gridlines <- tibble(
  gridline = seq(0, 50, 10),
  x_start = 0.8,
  x_end = 3.05
)

chart2_minor_gridlines <- tibble(
  gridline = seq(5, 45, 10),
  x_start = 0.8,
  x_end = 3.05
)

# Prepare chart subtitle

chart2_subtitle <- paste0(
  "On October 15, 2024, Manhattan averaged ",
  
  number(
    chart2_manhattan,
    accuracy = 0.1
  ),
  
  " scheduled train departures per hour\n",
  "per station complex across three periods, compared with ",
  
  number(
    chart2_bronx,
    accuracy = 0.1
  ),
  
  " in the Bronx."
)


# 3.4. Create final visualization --------------------------

chart2 <- chart2_data %>%
  ggplot(
    aes(
      x = period_position,
      y = departures_per_hour,
      color = borough,
      group = borough
    )
  ) +
  
  # Shortened intermediate gridlines
  
  geom_segment(
    data = chart2_minor_gridlines,
    aes(
      x = x_start,
      xend = x_end,
      y = gridline,
      yend = gridline
    ),
    inherit.aes = FALSE,
    color = "#F0F0F0",
    linewidth = 0.3
  ) +
  
  # Shortened major gridlines
  
  geom_segment(
    data = chart2_major_gridlines,
    aes(
      x = x_start,
      xend = x_end,
      y = gridline,
      yend = gridline
    ),
    inherit.aes = FALSE,
    color = "#E0E0E0",
    linewidth = 0.4
  ) +
  
  # Borough service lines
  
  geom_line(
    aes(linetype = borough),
    linewidth = 1.2,
    lineend = "round"
  ) +
  
  # Morning and midday label connectors
  
  geom_segment(
    data = chart2_value_labels,
    aes(
      x = period_position,
      xend = label_x,
      y = departures_per_hour,
      yend = label_position
    ),
    linewidth = 0.35,
    alpha = 0.7,
    show.legend = FALSE
  ) +
  
  # Evening borough label connectors
  
  geom_segment(
    data = chart2_labels,
    aes(
      x = 3.025,
      xend = 3.15,
      y = departures_per_hour,
      yend = label_position
    ),
    linewidth = 0.5,
    show.legend = FALSE
  ) +
  
  # Distinct station service markers
  
  geom_point(
    aes(
      fill = borough,
      shape = borough
    ),
    size = 4,
    color = "white",
    stroke = 0.7
  ) +
  
  # Morning and midday numerical labels
  
  geom_label(
    data = chart2_value_labels,
    aes(
      x = label_x,
      y = label_position,
      label = frequency_label
    ),
    size = 4,
    fontface = "bold",
    fill = "white",
    linewidth = 0,
    label.padding = grid::unit(
      0.10, "lines"
    ),
    label.r = grid::unit(
      0, "lines"
    ),
    show.legend = FALSE
  ) +
  
  # Direct borough and evening frequency labels
  
  geom_text(
    data = chart2_labels,
    aes(
      x = 3.19,
      y = label_position,
      label = borough_label
    ),
    hjust = 0,
    size = 4.2,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  # Horizontal measurement label
  
  annotate(
    "text",
    x = 0.8,
    y = 54,
    label = paste(
      "Average train departures per hour",
      "per station complex"
    ),
    hjust = 0,
    size = 3.8,
    fontface = "bold",
    color = "#444444"
  ) +
  
  # Borough colors
  
  scale_color_manual(
    values = chart2_colors
  ) +
  
  scale_fill_manual(
    values = chart2_colors
  ) +
  
  # Borough line styles
  
  scale_linetype_manual(
    values = chart2_line_types
  ) +
  
  # Borough marker shapes
  
  scale_shape_manual(
    values = chart2_shapes
  ) +
  
  # Service period axis
  
  scale_x_continuous(
    breaks = c(1, 2, 3),
    labels = c(
      "Morning\n7–10 AM",
      "Midday\n12–3 PM",
      "Evening\n4–7 PM"
    ),
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  # Scheduled departure axis
  
  scale_y_continuous(
    breaks = seq(0, 50, 5),
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  coord_cartesian(
    xlim = c(0.8, 3.85),
    ylim = c(0, 57),
    clip = "off"
  ) +
  
  # Chart title and source notes
  
  labs(
    title = paste0(
      "Manhattan subway stations have nearly twice\n",
      "as many scheduled departures as those in the Bronx"
    ),
    
    subtitle = chart2_subtitle,
    
    x = NULL,
    y = NULL,
    
    color = NULL,
    fill = NULL,
    linetype = NULL,
    shape = NULL,
    
    caption = paste0(
      "A station complex is a station or group of connected stations. ",
      "Departures include all subway routes and directions.\n",
      
      "Scheduled departures do not measure actual passenger ",
      "waiting times or service reliability. ",
      "Staten Island Railway is excluded.\n",
      
      "Source: MTA subway schedules, October 15, 2024; ",
      "MTA station inventories."
    )
  ) +
  
  final_theme +
  
  # Chart-specific formatting
  
  theme(
    legend.position = "none",
    
    panel.grid.major = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    axis.text.x = element_text(
      size = 12,
      face = "bold",
      lineheight = 1.3,
      margin = margin(t = 10)
    ),
    
    axis.text.y = element_text(
      size = 11.5,
      margin = margin(r = 6)
    ),
    
    axis.title.y = element_blank(),
    
    plot.subtitle = element_text(
      size = 12,
      lineheight = 1.2,
      margin = margin(b = 15)
    ),
    
    plot.caption = element_text(
      size = 10,
      lineheight = 1.25,
      hjust = 0,
      margin = margin(t = 15)
    ),
    
    plot.margin = margin(
      20, 30, 20, 20
    )
  )

# Display chart

chart2


# 3.5. Export final chart and supporting data ---------------

save_final_chart(
  plot = chart2,
  filename = "02_unequal_subway_service.png",
  width = 11,
  height = 9
)

# Export visualization data

write_csv(
  chart2_data,
  "data_processed/nyc_final_chart02_service.csv"
)

# Export borough summary

write_csv(
  chart2_summary,
  "data_processed/nyc_final_chart02_borough_summary.csv"
)

# Export Manhattan and Bronx comparison

write_csv(
  chart2_comparison,
  "data_processed/nyc_final_chart02_comparison.csv"
)

# Validate chart export

stopifnot(
  file.exists(
    "charts/final/02_unequal_subway_service.png"
  ),
  
  file.size(
    "charts/final/02_unequal_subway_service.png"
  ) > 0
)

message(
  "Final Chart 2 completed and exported."
)

# 4. Chart 3: Income and essential expenditure ---------------

# Import final affordability indicators

chart3_tracts <- read_csv(
  "data_processed/nyc_tract_affordability_final.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE
)

# Import original personal earnings indicators

chart3_original_earnings <- read_csv(
  "data_processed/nyc_tract_personal_earnings_indicators.csv",
  col_types = cols(
    geoid = col_character()
  ),
  show_col_types = FALSE
)

dim(chart3_tracts)

dim(chart3_original_earnings)


# 4.1. Calculate original earnings quartile thresholds -------

chart3_earnings_sample <- chart3_original_earnings %>%
  select(
    geoid,
    median_earnings,
    earnings_quartile
  ) %>%
  filter(
    !is.na(median_earnings),
    !is.na(earnings_quartile)
  )

# Inspect original classification sample

dim(chart3_earnings_sample)

chart3_earnings_sample %>%
  count(earnings_quartile)

# Validate original classification sample

stopifnot(
  nrow(chart3_earnings_sample) == 2220,
  
  n_distinct(chart3_earnings_sample$geoid) == 2220,
  
  n_distinct(
    chart3_earnings_sample$earnings_quartile
  ) == 4,
  
  all(
    chart3_earnings_sample$median_earnings > 0
  )
)

# Calculate original quartile thresholds

chart3_thresholds <- quantile(
  chart3_earnings_sample$median_earnings,
  probs = c(0.25, 0.50, 0.75),
  na.rm = TRUE,
  type = 7
)

print(chart3_thresholds)

# Extract individual thresholds

chart3_q1_threshold <- unname(
  chart3_thresholds[1]
)

chart3_q2_threshold <- unname(
  chart3_thresholds[2]
)

chart3_q3_threshold <- unname(
  chart3_thresholds[3]
)

# Validate original thresholds

stopifnot(
  abs(chart3_q1_threshold - 38203) < 0.01,
  
  abs(chart3_q2_threshold - 48061.50) < 0.01,
  
  abs(chart3_q3_threshold - 64258) < 0.01
)

# Reproduce threshold-based classifications

chart3_earnings_validation <- chart3_earnings_sample %>%
  mutate(
    calculated_quartile = case_when(
      median_earnings <= chart3_q1_threshold ~ "Q1",
      
      median_earnings <= chart3_q2_threshold ~ "Q2",
      
      median_earnings <= chart3_q3_threshold ~ "Q3",
      
      TRUE ~ "Q4"
    ),
    
    classification_match =
      earnings_quartile == calculated_quartile
  )

# Inspect classification agreement

chart3_earnings_validation %>%
  count(
    earnings_quartile,
    calculated_quartile,
    classification_match
  ) %>%
  print(n = Inf)

# Identify classification discrepancies

chart3_classification_mismatches <-
  chart3_earnings_validation %>%
  filter(!classification_match)

print(
  chart3_classification_mismatches,
  n = Inf
)

# Validate original quartile assignments

stopifnot(
  nrow(chart3_classification_mismatches) == 0
)

message(
  "Original earnings quartile thresholds validated."
)


# 4.2. Prepare earnings threshold labels ---------------------

# Format thresholds

chart3_format_threshold <- function(x) {
  
  scales::dollar(
    x,
    accuracy = ifelse(
      abs(x - round(x)) < 0.001,
      1,
      0.01
    )
  )
}

# Prepare quartile definitions

chart3_quartile_definitions <- tibble(
  earnings_quartile = c(
    "Q1",
    "Q2",
    "Q3",
    "Q4"
  ),
  
  quartile_label = c(
    "Q1 — Lowest earnings",
    "Q2 — Lower-middle earnings",
    "Q3 — Upper-middle earnings",
    "Q4 — Highest earnings"
  ),
  
  lower_threshold = c(
    NA_real_,
    chart3_q1_threshold,
    chart3_q2_threshold,
    chart3_q3_threshold
  ),
  
  upper_threshold = c(
    chart3_q1_threshold,
    chart3_q2_threshold,
    chart3_q3_threshold,
    NA_real_
  ),
  
  earnings_range = c(
    paste0(
      chart3_format_threshold(chart3_q1_threshold),
      " or below"
    ),
    
    paste0(
      "Above ",
      chart3_format_threshold(chart3_q1_threshold),
      " to ",
      chart3_format_threshold(chart3_q2_threshold)
    ),
    
    paste0(
      "Above ",
      chart3_format_threshold(chart3_q2_threshold),
      " to ",
      chart3_format_threshold(chart3_q3_threshold)
    ),
    
    paste0(
      "Above ",
      chart3_format_threshold(chart3_q3_threshold)
    )
  )
)

# Inspect quartile definitions

print(
  chart3_quartile_definitions,
  n = Inf,
  width = Inf
)


# 4.3. Select eligible affordability indicators -------------

chart3_eligible <- chart3_tracts %>%
  filter(affordability_eligible == TRUE) %>%
  select(
    geoid,
    earnings_quartile,
    median_earnings,
    monthly_net_earnings,
    monthly_housing_solo,
    monthly_essential_before_transit_solo,
    monthly_subway_fare,
    monthly_essential_total_solo,
    monthly_residual_after_transit_solo
  ) %>%
  mutate(
    monthly_other_essentials =
      monthly_essential_before_transit_solo -
      monthly_housing_solo
  )

# Inspect eligible census tracts

dim(chart3_eligible)

glimpse(chart3_eligible)

chart3_eligible %>%
  count(earnings_quartile)

# Compare final and original classifications

chart3_eligible_validation <- chart3_eligible %>%
  select(
    geoid,
    median_earnings,
    earnings_quartile
  ) %>%
  left_join(
    chart3_earnings_sample %>%
      rename(
        original_median_earnings = median_earnings,
        
        original_earnings_quartile = earnings_quartile
      ),
    
    by = "geoid"
  )

# Validate original earnings assignments

stopifnot(
  nrow(chart3_eligible_validation) == 2175,
  
  !anyNA(
    chart3_eligible_validation$original_earnings_quartile
  ),
  
  all(
    chart3_eligible_validation$earnings_quartile ==
      chart3_eligible_validation$original_earnings_quartile
  ),
  
  all(
    abs(
      chart3_eligible_validation$median_earnings -
        chart3_eligible_validation$original_median_earnings
    ) < 0.01
  )
)

# Validate affordability indicators

stopifnot(
  nrow(chart3_eligible) == 2175,
  
  n_distinct(chart3_eligible$geoid) == 2175,
  
  n_distinct(chart3_eligible$earnings_quartile) == 4,
  
  !anyNA(chart3_eligible),
  
  all(chart3_eligible$monthly_net_earnings > 0),
  
  all(chart3_eligible$monthly_housing_solo > 0),
  
  all(chart3_eligible$monthly_other_essentials >= 0),
  
  all(
    abs(
      chart3_eligible$monthly_housing_solo +
        chart3_eligible$monthly_other_essentials +
        chart3_eligible$monthly_subway_fare -
        chart3_eligible$monthly_essential_total_solo
    ) < 0.01
  ),
  
  all(
    abs(
      chart3_eligible$monthly_net_earnings -
        chart3_eligible$monthly_essential_total_solo -
        chart3_eligible$monthly_residual_after_transit_solo
    ) < 0.01
  )
)

message(
  "Chart 3 affordability indicators validated."
)


# 4.4. Summarize monthly income and expenditure -------------

chart3_summary <- chart3_eligible %>%
  group_by(earnings_quartile) %>%
  summarise(
    census_tracts = n(),
    
    mean_annual_gross_earnings =
      mean(median_earnings),
    
    mean_monthly_gross_earnings =
      mean(median_earnings) / 12,
    
    mean_net_earnings =
      mean(monthly_net_earnings),
    
    mean_housing =
      mean(monthly_housing_solo),
    
    mean_other_essentials =
      mean(monthly_other_essentials),
    
    mean_subway_fare =
      mean(monthly_subway_fare),
    
    mean_total_expenditure =
      mean(monthly_essential_total_solo),
    
    mean_remaining_balance =
      mean(monthly_residual_after_transit_solo),
    
    .groups = "drop"
  ) %>%
  left_join(
    chart3_quartile_definitions,
    by = "earnings_quartile"
  ) %>%
  arrange(earnings_quartile) %>%
  mutate(
    quartile_position = row_number(),
    
    group_position =
      (5 - quartile_position) * 2.25,
    
    housing_share_pct =
      mean_housing / mean_net_earnings * 100,
    
    expenditure_share_pct =
      mean_total_expenditure /
      mean_net_earnings * 100,
    
    balance_share_pct =
      mean_remaining_balance /
      mean_net_earnings * 100
  )

# Inspect financial summary

print(
  chart3_summary,
  n = Inf,
  width = Inf
)

# Compare gross and net earnings

chart3_summary %>%
  select(
    earnings_quartile,
    census_tracts,
    mean_annual_gross_earnings,
    mean_monthly_gross_earnings,
    mean_net_earnings,
    mean_total_expenditure,
    mean_remaining_balance
  ) %>%
  print(
    n = Inf,
    width = Inf
  )

# Validate financial summary

stopifnot(
  nrow(chart3_summary) == 4,
  
  sum(chart3_summary$census_tracts) == 2175,
  
  all(
    chart3_summary$census_tracts ==
      c(540, 549, 545, 541)
  ),
  
  all(
    diff(chart3_summary$mean_net_earnings) > 0
  ),
  
  all(
    chart3_summary$mean_monthly_gross_earnings >=
      chart3_summary$mean_net_earnings
  ),
  
  all(
    abs(
      chart3_summary$mean_housing +
        chart3_summary$mean_other_essentials +
        chart3_summary$mean_subway_fare -
        chart3_summary$mean_total_expenditure
    ) < 0.01
  ),
  
  all(
    abs(
      chart3_summary$mean_net_earnings -
        chart3_summary$mean_total_expenditure -
        chart3_summary$mean_remaining_balance
    ) < 0.01
  ),
  
  sum(
    chart3_summary$mean_remaining_balance < 0
  ) == 2
)

message(
  "Chart 3 financial summary validated."
)


# 4.5. Define bar thickness and spacing ---------------------

# Retain bar thickness

chart3_bar_height <- 0.48

chart3_half_height <- chart3_bar_height / 2

# Retain paired bar spacing

chart3_income_offset <- 0.33

chart3_expenditure_offset <- -0.33

# Increase heading clearance

chart3_heading_offset <- 1.35

chart3_range_offset <- 0.92

# Calculate spacing

chart3_bar_gap <-
  chart3_income_offset -
  chart3_expenditure_offset -
  chart3_bar_height

chart3_heading_gap <-
  chart3_heading_offset -
  chart3_range_offset

chart3_range_clearance <-
  chart3_range_offset -
  chart3_income_offset -
  chart3_half_height

chart3_group_gap <-
  2.25 +
  chart3_expenditure_offset -
  chart3_half_height -
  chart3_heading_offset

# Inspect spacing

tibble(
  bar_height = chart3_bar_height,
  
  paired_bar_gap = chart3_bar_gap,
  
  heading_gap = chart3_heading_gap,
  
  earnings_range_clearance = chart3_range_clearance,
  
  intergroup_gap = chart3_group_gap
)

# Validate coordinate spacing

stopifnot(
  abs(chart3_bar_height - 0.48) < 0.001,
  
  abs(chart3_bar_gap - 0.18) < 0.001,
  
  abs(chart3_heading_gap - 0.43) < 0.001,
  
  abs(chart3_range_clearance - 0.35) < 0.001,
  
  abs(chart3_group_gap - 0.33) < 0.001
)


# 4.6. Prepare income bars ----------------------------------

chart3_income <- chart3_summary %>%
  transmute(
    earnings_quartile,
    quartile_label,
    quartile_position,
    group_position,
    
    category = "Take-home earnings",
    
    amount = mean_net_earnings,
    
    x_start = 0,
    
    x_end = mean_net_earnings,
    
    y_position =
      group_position + chart3_income_offset,
    
    y_min =
      y_position - chart3_half_height,
    
    y_max =
      y_position + chart3_half_height
  )

print(
  chart3_income,
  n = Inf,
  width = Inf
)


# 4.7. Prepare stacked expenditure bars ---------------------

chart3_expenditure <- chart3_summary %>%
  select(
    earnings_quartile,
    quartile_label,
    quartile_position,
    group_position,
    mean_housing,
    mean_other_essentials,
    mean_subway_fare
  ) %>%
  pivot_longer(
    cols = c(
      mean_housing,
      mean_other_essentials,
      mean_subway_fare
    ),
    
    names_to = "category",
    
    values_to = "amount"
  ) %>%
  mutate(
    category = recode(
      category,
      "mean_housing" = "Housing",
      "mean_other_essentials" = "Other essentials",
      "mean_subway_fare" = "Subway fares"
    ),
    
    category = factor(
      category,
      levels = c(
        "Housing",
        "Other essentials",
        "Subway fares"
      )
    )
  ) %>%
  group_by(earnings_quartile) %>%
  arrange(category, .by_group = TRUE) %>%
  mutate(
    x_end = cumsum(amount),
    
    x_start = x_end - amount,
    
    y_position =
      group_position + chart3_expenditure_offset,
    
    y_min =
      y_position - chart3_half_height,
    
    y_max =
      y_position + chart3_half_height
  ) %>%
  ungroup()

print(
  chart3_expenditure,
  n = Inf,
  width = Inf
)

# Combine income and expenditure bars

chart3_data <- bind_rows(
  chart3_income,
  chart3_expenditure
) %>%
  mutate(
    category = factor(
      category,
      levels = c(
        "Take-home earnings",
        "Housing",
        "Other essentials",
        "Subway fares"
      )
    )
  )

# Validate visualization data

stopifnot(
  nrow(chart3_income) == 4,
  
  nrow(chart3_expenditure) == 12,
  
  nrow(chart3_data) == 16,
  
  !anyNA(chart3_data),
  
  all(chart3_data$amount >= 0),
  
  all(
    abs(
      chart3_data$x_end -
        chart3_data$x_start -
        chart3_data$amount
    ) < 0.01
  ),
  
  all(
    abs(
      chart3_data$y_max -
        chart3_data$y_min -
        chart3_bar_height
    ) < 0.001
  )
)


# 4.8. Prepare quartile headings and earnings ranges ---------

chart3_quartile_labels <- chart3_summary %>%
  mutate(
    x_position = 0,
    
    y_position =
      group_position + chart3_heading_offset,
    
    range_y_position =
      group_position + chart3_range_offset,
    
    heading = quartile_label,
    
    sample_label = paste0(
      "(n = ",
      scales::comma(census_tracts),
      ")"
    )
  )

# Inspect heading labels

chart3_quartile_labels %>%
  select(
    heading,
    sample_label,
    earnings_range,
    y_position,
    range_y_position
  ) %>%
  print(
    n = Inf,
    width = Inf
  )

# Create combined heading and sample size labels

chart3_heading_grobs <- lapply(
  seq_len(nrow(chart3_quartile_labels)),
  function(i) {
    
    heading_grob <- grid::textGrob(
      label = chart3_quartile_labels$heading[i],
      
      x = grid::unit(0, "npc"),
      
      y = grid::unit(0.5, "npc"),
      
      just = c("left", "centre"),
      
      gp = grid::gpar(
        fontsize = 4.1 * ggplot2::.pt,
        
        fontface = "bold",
        
        col = "#333333"
      )
    )
    
    sample_grob <- grid::textGrob(
      label = chart3_quartile_labels$sample_label[i],
      
      x = grid::grobWidth(heading_grob) +
        grid::unit(2, "mm"),
      
      y = grid::unit(0.5, "npc"),
      
      just = c("left", "centre"),
      
      gp = grid::gpar(
        fontsize = 3.3 * ggplot2::.pt,
        
        fontface = "plain",
        
        col = "#666666"
      )
    )
    
    grid::grobTree(
      heading_grob,
      sample_grob
    )
  }
)

# Prepare heading annotation layers

chart3_heading_layers <- lapply(
  seq_len(nrow(chart3_quartile_labels)),
  function(i) {
    
    annotation_custom(
      grob = chart3_heading_grobs[[i]],
      
      xmin = 0,
      
      xmax = 7500,
      
      ymin =
        chart3_quartile_labels$y_position[i] - 0.05,
      
      ymax =
        chart3_quartile_labels$y_position[i] + 0.05
    )
  }
)


# 4.9. Prepare income and expenditure labels ----------------

# Internal take-home earnings labels

chart3_income_labels <- chart3_income %>%
  transmute(
    earnings_quartile,
    
    x_position = x_end - 100,
    
    y_position,
    
    amount_label = scales::dollar(
      amount,
      accuracy = 1
    )
  )

# Housing and other essentials labels

chart3_component_labels <- chart3_expenditure %>%
  filter(
    category %in% c(
      "Housing",
      "Other essentials"
    )
  ) %>%
  mutate(
    x_position =
      (x_start + x_end) / 2,
    
    amount_label = scales::dollar(
      amount,
      accuracy = 1
    )
  )

# Total expenditure labels

chart3_expenditure_labels <- chart3_summary %>%
  transmute(
    earnings_quartile,
    
    x_position =
      mean_total_expenditure + 150,
    
    y_position =
      group_position + chart3_expenditure_offset,
    
    amount_label = scales::dollar(
      mean_total_expenditure,
      accuracy = 1
    )
  )

# Inspect individual spending labels

chart3_component_labels %>%
  select(
    earnings_quartile,
    category,
    amount,
    amount_label
  ) %>%
  print(n = Inf)


# 4.10. Prepare subway fare legend label --------------------

chart3_fare_amount <- chart3_expenditure %>%
  filter(category == "Subway fares") %>%
  pull(amount)

# Validate uniform subway fare

stopifnot(
  length(chart3_fare_amount) == 4,
  
  all(
    abs(chart3_fare_amount - 127.60) < 0.01
  )
)

# Prepare single fare legend label

chart3_fare_legend <- paste0(
  "Subway fares (",
  
  scales::dollar(
    mean(chart3_fare_amount),
    accuracy = 0.01
  ),
  
  ")"
)

print(chart3_fare_legend)


# 4.11. Prepare remaining balance labels --------------------

chart3_balance_labels <- chart3_summary %>%
  mutate(
    x_position = 7350,
    
    y_position =
      group_position + 0.20,
    
    status_y_position =
      y_position - 0.40,
    
    balance_label = case_when(
      mean_remaining_balance < 0 ~
        paste0(
          "−",
          
          scales::dollar(
            abs(mean_remaining_balance),
            accuracy = 1
          )
        ),
      
      TRUE ~
        paste0(
          "+",
          
          scales::dollar(
            mean_remaining_balance,
            accuracy = 1
          )
        )
    ),
    
    balance_status = if_else(
      mean_remaining_balance < 0,
      "Deficit",
      "Surplus"
    ),
    
    balance_color = if_else(
      mean_remaining_balance < 0,
      "#B33A3A",
      "#007A5E"
    )
  )

# Inspect remaining balance labels

chart3_balance_labels %>%
  select(
    earnings_quartile,
    mean_remaining_balance,
    balance_label,
    balance_status
  ) %>%
  print(n = Inf)

# Validate chart labels

stopifnot(
  nrow(chart3_quartile_labels) == 4,
  
  nrow(chart3_income_labels) == 4,
  
  nrow(chart3_component_labels) == 8,
  
  nrow(chart3_expenditure_labels) == 4,
  
  nrow(chart3_balance_labels) == 4,
  
  length(chart3_heading_layers) == 4,
  
  !anyNA(chart3_quartile_labels$earnings_range),
  
  !anyNA(chart3_income_labels$amount_label),
  
  !anyNA(chart3_component_labels$amount_label),
  
  !anyNA(chart3_expenditure_labels$amount_label),
  
  !anyNA(chart3_balance_labels$balance_label)
)


# 4.12. Prepare visualization settings ----------------------

# Bold editorial color palette

chart3_colors <- c(
  "Take-home earnings" = "#14213D",
  
  "Housing" = "#FFB000",
  
  "Other essentials" = "#56B4E9",
  
  "Subway fares" = "#D81B60"
)

# Define plotting boundaries

chart3_x_min <- 0

chart3_x_max <- 7500

chart3_axis_max <- 6000

chart3_y_min <-
  min(chart3_summary$group_position) - 0.75

chart3_y_max <-
  max(chart3_summary$group_position) + 1.58

# Prepare vertical monetary gridlines

chart3_gridlines <- tibble(
  amount = seq(0, 6000, 1000),
  
  y_start = chart3_y_min,
  
  y_end =
    max(chart3_summary$group_position) +
    chart3_income_offset +
    chart3_half_height
)

# Prepare quartile separators

chart3_separators <- chart3_summary %>%
  arrange(quartile_position) %>%
  mutate(
    expenditure_bottom =
      group_position +
      chart3_expenditure_offset -
      chart3_half_height,
    
    next_heading =
      lead(group_position) +
      chart3_heading_offset,
    
    separator_position =
      (expenditure_bottom + next_heading) / 2
  ) %>%
  filter(quartile_position < 4) %>%
  transmute(
    y_position = separator_position,
    
    x_start = 0,
    
    x_end = 7350,
    
    expenditure_bottom,
    
    next_heading
  )

# Validate separator positions

stopifnot(
  nrow(chart3_separators) == 3,
  
  all(
    chart3_separators$y_position <
      chart3_separators$expenditure_bottom
  ),
  
  all(
    chart3_separators$y_position >
      chart3_separators$next_heading
  )
)

# Center axis title beneath monetary axis

chart3_axis_title_hjust <-
  (chart3_axis_max / 2 - chart3_x_min) /
  (chart3_x_max - chart3_x_min)

stopifnot(
  abs(chart3_axis_title_hjust - 0.40) < 0.001
)

# Prepare chart title

chart3_title <-
  "Essential living costs exceed take-home pay for lower earners"

# Clarify earnings classification

chart3_subtitle <- paste0(
  "Modeled monthly budgets for a single adult living alone, ",
  "by tract median annual earnings before taxes, 2024."
)

# Define expenditure categories in footnotes

chart3_caption <- paste0(
  "Quartiles use 2,220 tract median gross earnings estimates; ",
  "bars show unweighted modeled budgets for 2,175 eligible tracts.\n",
  
  "*Other essentials: food, healthcare, technology and miscellaneous ",
  "necessities (statewide benchmarks). Housing: local median gross rent.\n",
  
  "Sources: 2024 ACS five-year estimates; United For ALICE; ",
  "2024 tax schedules; MTA fares (44 trips × $2.90)."
)


# 4.13. Create final visualization --------------------------

chart3 <- ggplot() +
  
  # Vertical monetary gridlines
  
  geom_segment(
    data = chart3_gridlines,
    
    aes(
      x = amount,
      xend = amount,
      y = y_start,
      yend = y_end
    ),
    
    color = "#E5E7EB",
    
    linewidth = 0.35
  ) +
  
  # Subtle quartile separators
  
  geom_segment(
    data = chart3_separators,
    
    aes(
      x = x_start,
      xend = x_end,
      y = y_position,
      yend = y_position
    ),
    
    color = "#E5E7EB",
    
    linewidth = 0.25
  ) +
  
  # Income and expenditure bars
  
  geom_rect(
    data = chart3_data,
    
    aes(
      xmin = x_start,
      xmax = x_end,
      ymin = y_min,
      ymax = y_max,
      fill = category
    ),
    
    color = NA
  ) +
  
  # Quartile headings and sample sizes
  
  chart3_heading_layers +
  
  # Annual gross earnings thresholds
  
  geom_text(
    data = chart3_quartile_labels,
    
    aes(
      x = x_position,
      y = range_y_position,
      label = earnings_range
    ),
    
    hjust = 0,
    
    size = 3.5,
    
    fontface = "plain",
    
    color = "#555555"
  ) +
  
  # Internal take-home earnings labels
  
  geom_text(
    data = chart3_income_labels,
    
    aes(
      x = x_position,
      y = y_position,
      label = amount_label
    ),
    
    hjust = 1,
    
    size = 4.2,
    
    fontface = "bold",
    
    color = "#FFFFFF"
  ) +
  
  # Housing and other essentials labels
  
  geom_text(
    data = chart3_component_labels,
    
    aes(
      x = x_position,
      y = y_position,
      label = amount_label
    ),
    
    hjust = 0.5,
    
    size = 3.9,
    
    fontface = "bold",
    
    color = "#14213D"
  ) +
  
  # Total expenditure labels
  
  geom_text(
    data = chart3_expenditure_labels,
    
    aes(
      x = x_position,
      y = y_position,
      label = amount_label
    ),
    
    hjust = 0,
    
    size = 4.2,
    
    fontface = "bold",
    
    color = "#444444"
  ) +
  
  # Remaining balance labels
  
  geom_text(
    data = chart3_balance_labels,
    
    aes(
      x = x_position,
      y = y_position,
      label = balance_label,
      color = balance_color
    ),
    
    hjust = 1,
    
    size = 5,
    
    fontface = "bold"
  ) +
  
  # Remaining balance descriptions
  
  geom_text(
    data = chart3_balance_labels,
    
    aes(
      x = x_position,
      y = status_y_position,
      label = balance_status,
      color = balance_color
    ),
    
    hjust = 1,
    
    size = 3.3,
    
    fontface = "plain"
  ) +
  
  # Balance column heading
  
  annotate(
    "text",
    
    x = 7350,
    
    y = max(chart3_summary$group_position) +
      chart3_heading_offset,
    
    label = "Monthly balance",
    
    hjust = 1,
    
    size = 3.8,
    
    fontface = "bold",
    
    color = "#444444"
  ) +
  
  # Bold editorial colors and expenditure definition
  
  scale_fill_manual(
    values = chart3_colors,
    
    breaks = names(chart3_colors),
    
    labels = c(
      "Take-home earnings",
      "Housing",
      "Other essentials*",
      chart3_fare_legend
    )
  ) +
  
  # Remaining balance colors
  
  scale_color_identity() +
  
  # Monthly amount axis
  
  scale_x_continuous(
    breaks = seq(0, 6000, 1000),
    
    labels = scales::label_dollar(
      accuracy = 1
    ),
    
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  # Hide vertical axis labels
  
  scale_y_continuous(
    breaks = NULL,
    
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  coord_cartesian(
    xlim = c(
      chart3_x_min,
      chart3_x_max
    ),
    
    ylim = c(
      chart3_y_min,
      chart3_y_max
    ),
    
    clip = "off"
  ) +
  
  # Chart title and source notes
  
  labs(
    title = chart3_title,
    
    subtitle = chart3_subtitle,
    
    x = "Monthly amount (USD)",
    
    y = NULL,
    
    fill = NULL,
    
    caption = chart3_caption
  ) +
  
  final_theme +
  
  # Legend formatting
  
  guides(
    fill = guide_legend(
      nrow = 1,
      
      byrow = TRUE
    )
  ) +
  
  # Chart-specific formatting
  
  theme(
    plot.title = element_text(
      size = 19,
      
      face = "bold",
      
      lineheight = 1.05,
      
      margin = margin(b = 5)
    ),
    
    plot.subtitle = element_text(
      size = 10.5,
      
      lineheight = 1.10,
      
      margin = margin(b = 6)
    ),
    
    legend.position = "top",
    
    legend.justification = "left",
    
    legend.text = element_text(
      size = 10.5
    ),
    
    legend.key.width = grid::unit(
      0.45, "cm"
    ),
    
    legend.key.height = grid::unit(
      0.45, "cm"
    ),
    
    legend.spacing.x = grid::unit(
      0.15, "cm"
    ),
    
    legend.margin = margin(
      0, 0, 4, 0
    ),
    
    legend.box.spacing = grid::unit(
      0.10, "cm"
    ),
    
    panel.grid.major = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    axis.text.y = element_blank(),
    
    axis.ticks.y = element_blank(),
    
    axis.title.y = element_blank(),
    
    axis.text.x = element_text(
      size = 10.5,
      
      margin = margin(t = 6)
    ),
    
    axis.title.x = element_text(
      size = 11,
      
      hjust = chart3_axis_title_hjust,
      
      margin = margin(t = 6)
    ),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      size = 9,
      
      lineheight = 1.15,
      
      hjust = 0,
      
      margin = margin(t = 8)
    ),
    
    plot.margin = margin(
      15, 25, 15, 20
    )
  )

# Display chart

chart3


# 4.14. Export final chart and supporting data ---------------

save_final_chart(
  plot = chart3,
  
  filename = "03_income_and_essential_expenditure.png",
  
  width = 12,
  
  height = 9
)

# Export visualization data

write_csv(
  chart3_data,
  
  "data_processed/nyc_final_chart03_expenditure.csv"
)

# Export quartile summary

write_csv(
  chart3_summary,
  
  "data_processed/nyc_final_chart03_quartile_summary.csv"
)

# Export original earnings thresholds

write_csv(
  chart3_quartile_definitions,
  
  "data_processed/nyc_final_chart03_earnings_thresholds.csv"
)

# Export remaining balance indicators

chart3_balance_labels %>%
  select(
    earnings_quartile,
    quartile_label,
    earnings_range,
    census_tracts,
    mean_annual_gross_earnings,
    mean_monthly_gross_earnings,
    mean_net_earnings,
    mean_total_expenditure,
    mean_remaining_balance,
    balance_share_pct,
    balance_status
  ) %>%
  write_csv(
    "data_processed/nyc_final_chart03_balance.csv"
  )

# Validate exported files

chart3_export_files <- c(
  "charts/final/03_income_and_essential_expenditure.png",
  
  "data_processed/nyc_final_chart03_expenditure.csv",
  
  "data_processed/nyc_final_chart03_quartile_summary.csv",
  
  "data_processed/nyc_final_chart03_earnings_thresholds.csv",
  
  "data_processed/nyc_final_chart03_balance.csv"
)

stopifnot(
  all(file.exists(chart3_export_files)),
  
  all(file.size(chart3_export_files) > 0)
)

message("Final Chart 3 completed and exported.")

# 5. Chart 4: Racial and ethnic disparities ----------------

# 5.1. Import existing datasets ----------------------------

chart4_acs <- read_csv(
  "data_raw/nyc_acs_2024.csv",
  col_types = cols(GEOID = col_character()),
  show_col_types = FALSE
)

chart4_metadata <- read_csv(
  "references/acs_variable_metadata_2024.csv",
  show_col_types = FALSE
)

chart4_spatial <- read_csv(
  "data_processed/nyc_tract_supplementary_indicators.csv",
  col_types = cols(geoid = col_character()),
  show_col_types = FALSE
)

dim(chart4_acs)
dim(chart4_metadata)
dim(chart4_spatial)

chart4_metadata %>%
  filter(str_detect(name, "B03002")) %>%
  print(n = Inf, width = Inf)


# 5.2. Define demographic categories -----------------------

chart4_demographic_lookup <- tribble(
  ~acs_variable, ~field, ~demographic_group,
  
  "B03002_003", "white_nh",
  "White",
  
  "B03002_004", "black_nh",
  "Black",
  
  "B03002_005", "native_american_nh",
  "American Indian or\nAlaska Native",
  
  "B03002_006", "asian_nh",
  "Asian",
  
  "B03002_007", "pacific_islander_nh",
  "Native Hawaiian or\nPacific Islander",
  
  "B03002_008", "other_race_nh",
  "Other race",
  
  "B03002_009", "multiracial_nh",
  "Two or more races",
  
  "B03002_012", "hispanic",
  "Hispanic or Latino"
)

# Verify original ACS variable assignments

chart4_collection_code <- readLines(
  "scripts/01_data_collection.R",
  warn = FALSE
)

chart4_variable_validation <- chart4_demographic_lookup %>%
  mutate(
    assignment_verified = map2_lgl(
      field,
      acs_variable,
      ~ any(
        str_detect(
          chart4_collection_code,
          paste0("\\b", .x, "\\b")
        ) &
          str_detect(
            chart4_collection_code,
            fixed(.y)
          )
      )
    )
  )

print(
  chart4_variable_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(chart4_variable_validation$assignment_verified),
  
  all(
    chart4_demographic_lookup$acs_variable %in%
      chart4_metadata$name
  )
)

message("Original ACS demographic assignments validated.")


# 5.3. Prepare ACS demographic estimates -------------------

chart4_demographic_fields <- chart4_demographic_lookup %>%
  pull(field)

chart4_required_fields <- c(
  "GEOID",
  "total_populationE",
  "race_totalE",
  paste0(chart4_demographic_fields, "E")
)

stopifnot(
  all(chart4_required_fields %in% names(chart4_acs))
)

chart4_demographics <- chart4_acs %>%
  select(all_of(chart4_required_fields)) %>%
  rename(geoid = GEOID) %>%
  rename_with(
    ~ str_remove(.x, "E$"),
    -geoid
  )

glimpse(chart4_demographics)

stopifnot(
  !anyNA(chart4_demographics$geoid),
  !anyDuplicated(chart4_demographics$geoid),
  all(nchar(chart4_demographics$geoid) == 11)
)


# 5.4. Prepare rail accessibility indicators ---------------

chart4_accessibility <- chart4_spatial %>%
  select(
    geoid,
    borough = boroname,
    population,
    nearest_subway_entrance_miles,
    nearest_rail_entrance_miles,
    nearest_expanded_rail_miles
  ) %>%
  mutate(
    limited_subway =
      nearest_subway_entrance_miles > 0.5,
    
    limited_rail =
      nearest_rail_entrance_miles > 0.5,
    
    limited_expanded =
      nearest_expanded_rail_miles > 0.5
  )

# Validate geographic accessibility

stopifnot(
  nrow(chart4_accessibility) == 2325,
  !anyDuplicated(chart4_accessibility$geoid),
  !anyNA(chart4_accessibility),
  
  setequal(
    unique(chart4_accessibility$borough),
    c(
      "Bronx",
      "Brooklyn",
      "Manhattan",
      "Queens",
      "Staten Island"
    )
  ),
  
  all(chart4_accessibility$population >= 0),
  
  all(
    chart4_accessibility$nearest_subway_entrance_miles >= 0
  ),
  
  all(
    chart4_accessibility$nearest_rail_entrance_miles >= 0
  ),
  
  all(
    chart4_accessibility$nearest_expanded_rail_miles >= 0
  ),
  
  all(
    chart4_accessibility$nearest_rail_entrance_miles <=
      chart4_accessibility$nearest_subway_entrance_miles + 1e-8
  ),
  
  all(
    chart4_accessibility$nearest_expanded_rail_miles <=
      chart4_accessibility$nearest_rail_entrance_miles + 1e-8
  ),
  
  sum(chart4_accessibility$limited_subway) == 806,
  sum(chart4_accessibility$limited_rail) == 778,
  sum(chart4_accessibility$limited_expanded) == 701,
  sum(chart4_accessibility$population) == 8483844
)

chart4_accessibility %>%
  summarise(
    census_tracts = n(),
    total_population = sum(population),
    limited_subway = sum(limited_subway),
    limited_rail = sum(limited_rail),
    limited_expanded = sum(limited_expanded)
  ) %>%
  print(width = Inf)

message("Existing geographic accessibility results validated.")


# 5.5. Integrate demographic and spatial indicators --------

chart4_tracts <- chart4_accessibility %>%
  left_join(
    chart4_demographics,
    by = "geoid"
  )

chart4_unmatched <- chart4_accessibility %>%
  anti_join(
    chart4_demographics,
    by = "geoid"
  )

print(chart4_unmatched)

# Validate demographic counts

stopifnot(
  nrow(chart4_tracts) == 2325,
  !anyDuplicated(chart4_tracts$geoid),
  nrow(chart4_unmatched) == 0,
  !anyNA(chart4_tracts),
  
  all(
    as.matrix(
      chart4_tracts %>%
        select(
          total_population,
          race_total,
          all_of(chart4_demographic_fields)
        )
    ) >= 0
  )
)

# Reconcile demographic categories

chart4_tracts <- chart4_tracts %>%
  mutate(
    demographic_sum = rowSums(
      across(all_of(chart4_demographic_fields))
    ),
    
    demographic_difference =
      demographic_sum - race_total,
    
    population_difference =
      race_total - total_population
  )

chart4_population_validation <- chart4_tracts %>%
  summarise(
    census_tracts = n(),
    total_population = sum(total_population),
    race_total = sum(race_total),
    demographic_sum = sum(demographic_sum),
    
    mismatched_demographic_tracts =
      sum(demographic_difference != 0),
    
    mismatched_population_tracts =
      sum(population_difference != 0),
    
    mismatched_spatial_population =
      sum(population != total_population)
  )

print(
  chart4_population_validation,
  width = Inf
)

stopifnot(
  all(chart4_tracts$demographic_difference == 0),
  all(chart4_tracts$population_difference == 0),
  
  all(
    chart4_tracts$population ==
      chart4_tracts$total_population
  ),
  
  sum(chart4_tracts$total_population) == 8483844
)

message("All eight demographic categories reconcile.")


# 5.6. Restrict analysis to populated census tracts --------

chart4_populated <- chart4_tracts %>%
  filter(total_population > 0)

chart4_sample_summary <- chart4_tracts %>%
  summarise(
    all_tracts = n(),
    
    populated_tracts =
      sum(total_population > 0),
    
    unpopulated_tracts =
      sum(total_population == 0),
    
    total_population =
      sum(total_population)
  )

print(
  chart4_sample_summary,
  width = Inf
)

stopifnot(
  nrow(chart4_populated) == 2243,
  
  sum(chart4_populated$total_population) ==
    sum(chart4_tracts$total_population),
  
  all(chart4_populated$total_population > 0)
)


# 5.7. Calculate citywide accessibility benchmarks --------

chart4_network_lookup <- tribble(
  ~network_field, ~rail_network,
  
  "limited_subway",
  "NYC Subway only",
  
  "limited_rail",
  "Subway and Staten Island Railway",
  
  "limited_expanded",
  "Expanded MTA rail network"
)

chart4_citywide <- chart4_populated %>%
  pivot_longer(
    cols = c(
      limited_subway,
      limited_rail,
      limited_expanded
    ),
    names_to = "network_field",
    values_to = "limited_access"
  ) %>%
  group_by(network_field) %>%
  summarise(
    populated_tracts = n(),
    
    limited_tracts =
      sum(limited_access),
    
    citywide_population =
      sum(total_population),
    
    limited_population =
      sum(total_population[limited_access]),
    
    accessible_population =
      sum(total_population[!limited_access]),
    
    citywide_limited_rate =
      limited_population /
      citywide_population * 100,
    
    .groups = "drop"
  ) %>%
  left_join(
    chart4_network_lookup,
    by = "network_field"
  )

print(
  chart4_citywide,
  n = Inf,
  width = Inf
)

stopifnot(
  nrow(chart4_citywide) == 3,
  
  all(
    chart4_citywide$citywide_population == 8483844
  ),
  
  all(
    chart4_citywide$limited_population +
      chart4_citywide$accessible_population ==
      chart4_citywide$citywide_population
  ),
  
  all(
    chart4_citywide$citywide_limited_rate > 0 &
      chart4_citywide$citywide_limited_rate < 100
  )
)


# 5.8. Calculate demographic accessibility indicators ------

chart4_demographic_long <- chart4_populated %>%
  select(
    geoid,
    borough,
    total_population,
    limited_subway,
    limited_rail,
    limited_expanded,
    all_of(chart4_demographic_fields)
  ) %>%
  pivot_longer(
    cols = all_of(chart4_demographic_fields),
    names_to = "field",
    values_to = "group_population"
  ) %>%
  left_join(
    chart4_demographic_lookup,
    by = "field"
  ) %>%
  pivot_longer(
    cols = c(
      limited_subway,
      limited_rail,
      limited_expanded
    ),
    names_to = "network_field",
    values_to = "limited_access"
  )

# Aggregate demographic population counts

chart4_summary <- chart4_demographic_long %>%
  group_by(
    network_field,
    field,
    demographic_group
  ) %>%
  summarise(
    total_group_population =
      sum(group_population),
    
    limited_group_population =
      sum(group_population[limited_access]),
    
    accessible_group_population =
      sum(group_population[!limited_access]),
    
    .groups = "drop"
  ) %>%
  left_join(
    chart4_citywide,
    by = "network_field"
  ) %>%
  mutate(
    group_limited_rate =
      limited_group_population /
      total_group_population * 100,
    
    group_accessible_rate =
      accessible_group_population /
      total_group_population * 100,
    
    accessibility_gap_pp =
      group_limited_rate -
      citywide_limited_rate,
    
    citywide_population_share =
      total_group_population /
      citywide_population * 100,
    
    limited_population_share =
      limited_group_population /
      limited_population * 100,
    
    representation_gap_pp =
      limited_population_share -
      citywide_population_share,
    
    relative_limited_rate =
      group_limited_rate /
      citywide_limited_rate
  ) %>%
  arrange(
    network_field,
    desc(group_limited_rate)
  )

print(
  chart4_summary,
  n = Inf,
  width = Inf
)


# 5.9. Validate aggregated demographic results -------------

# Preserve original population weights

chart4_aggregation_validation <- chart4_summary %>%
  group_by(network_field) %>%
  summarise(
    demographic_groups = n(),
    
    weighted_limited_rate =
      weighted.mean(
        group_limited_rate,
        total_group_population
      ),
    
    expected_limited_rate =
      first(citywide_limited_rate),
    
    aggregated_group_population =
      sum(total_group_population),
    
    expected_population =
      first(citywide_population),
    
    aggregated_limited_population =
      sum(limited_group_population),
    
    expected_limited_population =
      first(limited_population),
    
    aggregated_accessible_population =
      sum(accessible_group_population),
    
    expected_accessible_population =
      first(accessible_population),
    
    citywide_share_sum =
      sum(citywide_population_share),
    
    limited_share_sum =
      sum(limited_population_share),
    
    representation_gap_sum =
      sum(representation_gap_pp),
    
    .groups = "drop"
  )

print(
  chart4_aggregation_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  nrow(chart4_summary) == 24,
  !anyNA(chart4_summary),
  
  all(chart4_summary$total_group_population > 0),
  
  all(
    chart4_summary$limited_group_population +
      chart4_summary$accessible_group_population ==
      chart4_summary$total_group_population
  ),
  
  all(
    chart4_summary$group_limited_rate >= 0 &
      chart4_summary$group_limited_rate <= 100
  ),
  
  all(
    abs(
      chart4_summary$group_limited_rate +
        chart4_summary$group_accessible_rate - 100
    ) < 1e-8
  ),
  
  all(
    chart4_aggregation_validation$demographic_groups == 8
  ),
  
  all(
    chart4_aggregation_validation$aggregated_group_population ==
      chart4_aggregation_validation$expected_population
  ),
  
  all(
    chart4_aggregation_validation$aggregated_limited_population ==
      chart4_aggregation_validation$expected_limited_population
  ),
  
  all(
    chart4_aggregation_validation$aggregated_accessible_population ==
      chart4_aggregation_validation$expected_accessible_population
  ),
  
  all(
    abs(
      chart4_aggregation_validation$citywide_share_sum - 100
    ) < 1e-8
  ),
  
  all(
    abs(
      chart4_aggregation_validation$limited_share_sum - 100
    ) < 1e-8
  ),
  
  all(
    abs(
      chart4_aggregation_validation$representation_gap_sum
    ) < 1e-8
  ),
  
  all(
    abs(
      chart4_aggregation_validation$weighted_limited_rate -
        chart4_aggregation_validation$expected_limited_rate
    ) < 1e-8
  )
)

message("Demographic accessibility calculations validated.")


# 5.10. Compare rail network sensitivity -------------------

chart4_sensitivity <- chart4_summary %>%
  select(
    field,
    demographic_group,
    total_group_population,
    network_field,
    limited_group_population,
    group_limited_rate
  ) %>%
  pivot_wider(
    names_from = network_field,
    values_from = c(
      limited_group_population,
      group_limited_rate
    )
  ) %>%
  mutate(
    sir_improvement_pp =
      group_limited_rate_limited_subway -
      group_limited_rate_limited_rail,
    
    commuter_rail_improvement_pp =
      group_limited_rate_limited_rail -
      group_limited_rate_limited_expanded,
    
    total_improvement_pp =
      group_limited_rate_limited_subway -
      group_limited_rate_limited_expanded,
    
    additional_population_with_proximity =
      limited_group_population_limited_subway -
      limited_group_population_limited_expanded
  ) %>%
  arrange(
    desc(group_limited_rate_limited_subway)
  )

print(
  chart4_sensitivity,
  n = Inf,
  width = Inf
)

stopifnot(
  nrow(chart4_sensitivity) == 8,
  
  all(
    chart4_sensitivity$sir_improvement_pp >= -1e-8
  ),
  
  all(
    chart4_sensitivity$commuter_rail_improvement_pp >= -1e-8
  ),
  
  all(
    chart4_sensitivity$total_improvement_pp >= -1e-8
  ),
  
  all(
    chart4_sensitivity$additional_population_with_proximity >= 0
  )
)


# 5.11. Calculate borough-level demographic indicators -----

chart4_borough_summary <- chart4_demographic_long %>%
  group_by(
    borough,
    network_field,
    field,
    demographic_group
  ) %>%
  summarise(
    total_group_population =
      sum(group_population),
    
    limited_group_population =
      sum(group_population[limited_access]),
    
    .groups = "drop"
  ) %>%
  mutate(
    group_limited_rate = if_else(
      total_group_population > 0,
      limited_group_population /
        total_group_population * 100,
      NA_real_
    )
  ) %>%
  left_join(
    chart4_network_lookup,
    by = "network_field"
  )

print(
  chart4_borough_summary,
  n = 20,
  width = Inf
)

# Reconcile borough and citywide population counts

chart4_borough_validation <- chart4_borough_summary %>%
  group_by(
    network_field,
    field
  ) %>%
  summarise(
    borough_population =
      sum(total_group_population),
    
    borough_limited_population =
      sum(limited_group_population),
    
    .groups = "drop"
  ) %>%
  left_join(
    chart4_summary %>%
      select(
        network_field,
        field,
        total_group_population,
        limited_group_population
      ),
    by = c(
      "network_field",
      "field"
    )
  )

stopifnot(
  nrow(chart4_borough_summary) == 120,
  
  all(
    chart4_borough_validation$borough_population ==
      chart4_borough_validation$total_group_population
  ),
  
  all(
    chart4_borough_validation$borough_limited_population ==
      chart4_borough_validation$limited_group_population
  )
)


# 5.12. Prepare primary subway-only chart data -------------

chart4_data <- chart4_summary %>%
  filter(network_field == "limited_subway") %>%
  arrange(desc(group_limited_rate)) %>%
  mutate(
    row_position =
      n() - row_number() + 1,
    
    comparison = case_when(
      accessibility_gap_pp > 1e-8 ~
        "Above NYC rate",
      
      accessibility_gap_pp < -1e-8 ~
        "Below NYC rate",
      
      TRUE ~
        "Equal to NYC rate"
    ),
    
    rate_label = paste0(
      scales::number(
        group_limited_rate,
        accuracy = 0.1
      ),
      "%"
    ),
    
    gap_label = case_when(
      round(accessibility_gap_pp, 1) > 0 ~
        paste0(
          "+",
          scales::number(
            accessibility_gap_pp,
            accuracy = 0.1
          )
        ),
      
      round(accessibility_gap_pp, 1) < 0 ~
        paste0(
          "\u2212",
          scales::number(
            abs(accessibility_gap_pp),
            accuracy = 0.1
          )
        ),
      
      TRUE ~ "0.0"
    )
  )

chart4_data %>%
  select(
    demographic_group,
    total_group_population,
    limited_group_population,
    group_limited_rate,
    citywide_limited_rate,
    accessibility_gap_pp,
    representation_gap_pp
  ) %>%
  print(
    n = Inf,
    width = Inf
  )

stopifnot(
  nrow(chart4_data) == 8,
  !anyNA(chart4_data),
  n_distinct(chart4_data$demographic_group) == 8,
  all(diff(chart4_data$group_limited_rate) <= 0)
)


# 5.13. Prepare visualization settings ---------------------

chart4_colors <- c(
  "Above NYC rate" = "#D81B60",
  "Below NYC rate" = "#56B4E9",
  "Equal to NYC rate" = "#9CA3AF"
)

chart4_text_colors <- c(
  "Above NYC rate" = "#D81B60",
  "Below NYC rate" = "#216A91",
  "Equal to NYC rate" = "#555555"
)

chart4_citywide_rate <- chart4_data %>%
  pull(citywide_limited_rate) %>%
  unique()

stopifnot(
  length(chart4_citywide_rate) == 1
)

chart4_benchmark_label <- paste0(
  "NYC overall: ",
  scales::number(
    chart4_citywide_rate,
    accuracy = 0.1
  ),
  "%"
)

# Determine axis ranges from actual results

chart4_rate_max <- max(
  50,
  ceiling(
    max(chart4_data$group_limited_rate) / 10
  ) * 10
)

chart4_gap_max <- max(
  5,
  ceiling(
    max(abs(chart4_data$accessibility_gap_pp)) / 5
  ) * 5
)

chart4_rate_ticks <- seq(
  0,
  chart4_rate_max,
  by = 10
)

chart4_gap_ticks <- seq(
  -chart4_gap_max,
  chart4_gap_max,
  by = 5
)

# Set panel positions

chart4_left_start <- 0
chart4_left_width <- 100

chart4_right_start <- 145
chart4_right_width <- 85

chart4_right_center <-
  chart4_right_start +
  chart4_right_width / 2

chart4_bar_height <- 0.55

chart4_y_min <- -0.55
chart4_y_max <- 10.05


# 5.14. Prepare left-panel accessibility bars --------------

chart4_left_bars <- chart4_data %>%
  mutate(
    x_min = chart4_left_start,
    
    x_max =
      chart4_left_start +
      group_limited_rate /
      chart4_rate_max *
      chart4_left_width,
    
    y_min =
      row_position -
      chart4_bar_height / 2,
    
    y_max =
      row_position +
      chart4_bar_height / 2,
    
    label_x = x_max + 2
  )

chart4_left_grid <- tibble(
  value = chart4_rate_ticks
) %>%
  mutate(
    x_position =
      chart4_left_start +
      value /
      chart4_rate_max *
      chart4_left_width,
    
    axis_label = paste0(value, "%")
  )

chart4_benchmark_x <-
  chart4_left_start +
  chart4_citywide_rate /
  chart4_rate_max *
  chart4_left_width


# 5.15. Prepare right-panel disparity bars -----------------

chart4_right_bars <- chart4_data %>%
  mutate(
    gap_endpoint =
      chart4_right_center +
      accessibility_gap_pp /
      chart4_gap_max *
      chart4_right_width / 2,
    
    x_min = pmin(
      chart4_right_center,
      gap_endpoint
    ),
    
    x_max = pmax(
      chart4_right_center,
      gap_endpoint
    ),
    
    y_min =
      row_position -
      chart4_bar_height / 2,
    
    y_max =
      row_position +
      chart4_bar_height / 2,
    
    label_x = if_else(
      accessibility_gap_pp >= 0,
      gap_endpoint + 2,
      gap_endpoint - 2
    ),
    
    label_hjust = if_else(
      accessibility_gap_pp >= 0,
      0,
      1
    )
  )

chart4_right_grid <- tibble(
  value = chart4_gap_ticks
) %>%
  mutate(
    x_position =
      chart4_right_center +
      value /
      chart4_gap_max *
      chart4_right_width / 2,
    
    axis_label = case_when(
      value > 0 ~ paste0("+", value),
      
      value < 0 ~ paste0(
        "\u2212",
        abs(value)
      ),
      
      TRUE ~ "0"
    )
  )

# Validate plotting coordinates

stopifnot(
  nrow(chart4_left_bars) == 8,
  nrow(chart4_right_bars) == 8,
  
  all(
    chart4_left_bars$x_max >=
      chart4_left_bars$x_min
  ),
  
  all(
    chart4_right_bars$x_max >=
      chart4_right_bars$x_min
  ),
  
  all(
    chart4_left_bars$label_x <
      chart4_right_start - 15
  ),
  
  chart4_benchmark_x >= chart4_left_start,
  
  chart4_benchmark_x <=
    chart4_left_start + chart4_left_width,
  
  all(
    abs(
      chart4_left_bars$y_max -
        chart4_left_bars$y_min -
        chart4_bar_height
    ) < 1e-8
  ),
  
  all(
    abs(
      chart4_right_bars$y_max -
        chart4_right_bars$y_min -
        chart4_bar_height
    ) < 1e-8
  )
)


# 5.16. Prepare titles and methodological notes -------------

chart4_title <-
  "Subway accessibility across NYC's racial and ethnic populations"

chart4_subtitle <- paste0(
  "Share of each population group living in census tracts ",
  "with limited subway proximity, 2024."
)

chart4_caption <- paste0(
  "All racial categories are non-Hispanic; ",
  "Hispanic or Latino includes people of any race.\n",
  
  "Percentages use aggregated population counts across ",
  scales::comma(nrow(chart4_populated)),
  " populated census tracts. ",
  "Differences are descriptive, not tests of statistical significance.\n",
  
  "Limited proximity means more than half a mile in straight-line ",
  "distance from a tract representative point to a subway entrance, ",
  "not an individual walking distance.\n",
  
  "NYC Subway only; Staten Island Railway and commuter rail ",
  "are excluded from this chart.\n",
  
  "Sources: 2024 ACS five-year estimates, Table B03002; ",
  "MTA subway entrance inventory."
)


# 5.17. Create final two-panel demographic chart -----------

chart4 <- ggplot() +
  
  # Left-panel gridlines
  
  geom_segment(
    data = chart4_left_grid,
    aes(
      x = x_position,
      xend = x_position,
      y = 0.55,
      yend = 8.45
    ),
    color = "#E5E7EB",
    linewidth = 0.35
  ) +
  
  # Right-panel gridlines
  
  geom_segment(
    data = chart4_right_grid %>%
      filter(value != 0),
    aes(
      x = x_position,
      xend = x_position,
      y = 0.55,
      yend = 8.45
    ),
    color = "#E5E7EB",
    linewidth = 0.35
  ) +
  
  # Left-panel population shares
  
  geom_rect(
    data = chart4_left_bars,
    aes(
      xmin = x_min,
      xmax = x_max,
      ymin = y_min,
      ymax = y_max,
      fill = comparison
    ),
    color = NA
  ) +
  
  # Right-panel percentage-point differences
  
  geom_rect(
    data = chart4_right_bars,
    aes(
      xmin = x_min,
      xmax = x_max,
      ymin = y_min,
      ymax = y_max,
      fill = comparison
    ),
    color = NA
  ) +
  
  # Citywide accessibility benchmark
  
  annotate(
    "segment",
    x = chart4_benchmark_x,
    xend = chart4_benchmark_x,
    y = 0.55,
    yend = 8.45,
    color = "#14213D",
    linewidth = 0.65,
    linetype = "dashed"
  ) +
  
  # Right-panel zero reference
  
  annotate(
    "segment",
    x = chart4_right_center,
    xend = chart4_right_center,
    y = 0.55,
    yend = 8.45,
    color = "#14213D",
    linewidth = 0.65
  ) +
  
  # Demographic group labels
  
  geom_text(
    data = chart4_data,
    aes(
      x = -4,
      y = row_position,
      label = demographic_group
    ),
    hjust = 1,
    size = 4.1,
    lineheight = 0.95,
    color = "#333333"
  ) +
  
  # Left-panel percentage labels
  
  geom_text(
    data = chart4_left_bars,
    aes(
      x = label_x,
      y = row_position,
      label = rate_label
    ),
    hjust = 0,
    size = 4.3,
    fontface = "bold",
    color = "#333333"
  ) +
  
  # Right-panel difference labels
  
  geom_text(
    data = chart4_right_bars,
    aes(
      x = label_x,
      y = row_position,
      label = gap_label,
      hjust = label_hjust,
      color = comparison
    ),
    size = 4.2,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  # Left-panel axis labels
  
  geom_text(
    data = chart4_left_grid,
    aes(
      x = x_position,
      y = 0.25,
      label = axis_label
    ),
    size = 3.6,
    color = "#555555"
  ) +
  
  # Right-panel axis labels
  
  geom_text(
    data = chart4_right_grid,
    aes(
      x = x_position,
      y = 0.25,
      label = axis_label
    ),
    size = 3.6,
    color = "#555555"
  ) +
  
  # Left-panel heading
  
  annotate(
    "text",
    x = chart4_left_start,
    y = 9.75,
    label = "Limited subway proximity",
    hjust = 0,
    size = 4.8,
    fontface = "bold",
    color = "#14213D"
  ) +
  
  annotate(
    "text",
    x = chart4_left_start,
    y = 9.25,
    label = "Share of each population group",
    hjust = 0,
    size = 3.8,
    color = "#666666"
  ) +
  
  # Right-panel heading
  
  annotate(
    "text",
    x = chart4_right_start,
    y = 9.75,
    label = "Difference from NYC overall",
    hjust = 0,
    size = 4.8,
    fontface = "bold",
    color = "#14213D"
  ) +
  
  annotate(
    "text",
    x = chart4_right_start,
    y = 9.25,
    label = "Percentage-point difference",
    hjust = 0,
    size = 3.8,
    color = "#666666"
  ) +
  
  # Citywide benchmark label
  
  annotate(
    "text",
    x = chart4_benchmark_x,
    y = 8.75,
    label = chart4_benchmark_label,
    size = 3.6,
    fontface = "bold",
    color = "#14213D"
  ) +
  
  # Axis titles
  
  annotate(
    "text",
    x = chart4_left_start + chart4_left_width / 2,
    y = -0.30,
    label = "Population share (%)",
    size = 3.8,
    color = "#555555"
  ) +
  
  annotate(
    "text",
    x = chart4_right_center,
    y = -0.30,
    label = "Difference (percentage points)",
    size = 3.8,
    color = "#555555"
  ) +
  
  # Editorial colors
  
  scale_fill_manual(
    values = chart4_colors,
    breaks = c(
      "Below NYC rate",
      "Equal to NYC rate",
      "Above NYC rate"
    )
  ) +
  
  scale_color_manual(
    values = chart4_text_colors
  ) +
  
  # Custom plotting coordinates
  
  scale_x_continuous(
    breaks = NULL,
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    breaks = NULL,
    expand = expansion(mult = 0)
  ) +
  
  coord_cartesian(
    xlim = c(-62, 245),
    ylim = c(chart4_y_min, chart4_y_max),
    clip = "off"
  ) +
  
  labs(
    title = chart4_title,
    subtitle = chart4_subtitle,
    x = NULL,
    y = NULL,
    fill = NULL,
    color = NULL,
    caption = chart4_caption
  ) +
  
  final_theme +
  
  guides(
    fill = guide_legend(
      nrow = 1,
      byrow = TRUE
    ),
    color = "none"
  ) +
  
  theme(
    plot.title = element_text(
      size = 19,
      face = "bold",
      lineheight = 1.05,
      margin = margin(b = 6)
    ),
    
    plot.subtitle = element_text(
      size = 10.5,
      lineheight = 1.15,
      margin = margin(b = 10)
    ),
    
    legend.position = "top",
    
    legend.justification = "left",
    
    legend.text = element_text(
      size = 10.5
    ),
    
    legend.key.width =
      grid::unit(0.5, "cm"),
    
    legend.key.height =
      grid::unit(0.4, "cm"),
    
    legend.spacing.x =
      grid::unit(0.2, "cm"),
    
    legend.margin =
      margin(0, 0, 8, 0),
    
    panel.grid.major = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    axis.text = element_blank(),
    
    axis.ticks = element_blank(),
    
    axis.line = element_blank(),
    
    axis.title = element_blank(),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      size = 9.5,
      lineheight = 1.2,
      hjust = 0,
      color = "#555555",
      margin = margin(t = 15)
    ),
    
    plot.margin =
      margin(20, 25, 20, 20)
  )

# Display final chart

print(chart4)


# 5.18. Export final chart and supporting data --------------

save_final_chart(
  plot = chart4,
  filename = "04_demographic_subway_accessibility.png",
  width = 13,
  height = 8
)

# Export primary chart data

write_csv(
  chart4_data,
  "data_processed/nyc_final_chart04_demographic_access.csv"
)

# Export all three rail network comparisons

write_csv(
  chart4_summary,
  "data_processed/nyc_final_chart04_network_summary.csv"
)

# Export network sensitivity analysis

write_csv(
  chart4_sensitivity,
  "data_processed/nyc_final_chart04_network_sensitivity.csv"
)

# Export citywide benchmarks

write_csv(
  chart4_citywide,
  "data_processed/nyc_final_chart04_citywide_benchmarks.csv"
)

# Export borough-level results

write_csv(
  chart4_borough_summary,
  "data_processed/nyc_final_chart04_borough_summary.csv"
)

# Export demographic variable validation

write_csv(
  chart4_variable_validation,
  "documentation/chart04_demographic_variable_validation.csv"
)

# Export population reconciliation

write_csv(
  chart4_population_validation,
  "documentation/chart04_population_validation.csv"
)

# Export aggregation validation

write_csv(
  chart4_aggregation_validation,
  "documentation/chart04_aggregation_validation.csv"
)

# Validate exported files

chart4_export_files <- c(
  "charts/final/04_demographic_subway_accessibility.png",
  "data_processed/nyc_final_chart04_demographic_access.csv",
  "data_processed/nyc_final_chart04_network_summary.csv",
  "data_processed/nyc_final_chart04_network_sensitivity.csv",
  "data_processed/nyc_final_chart04_citywide_benchmarks.csv",
  "data_processed/nyc_final_chart04_borough_summary.csv",
  "documentation/chart04_demographic_variable_validation.csv",
  "documentation/chart04_population_validation.csv",
  "documentation/chart04_aggregation_validation.csv"
)

stopifnot(
  all(file.exists(chart4_export_files)),
  all(file.size(chart4_export_files) > 0)
)

# Display final analytical results

chart4_data %>%
  select(
    demographic_group,
    total_group_population,
    limited_group_population,
    group_limited_rate,
    citywide_limited_rate,
    accessibility_gap_pp
  ) %>%
  mutate(
    across(
      c(
        group_limited_rate,
        citywide_limited_rate,
        accessibility_gap_pp
      ),
      ~ round(.x, 2)
    )
  ) %>%
  print(
    n = Inf,
    width = Inf
  )

chart4_citywide %>%
  print(n = Inf, width = Inf)

chart4_sensitivity %>%
  print(n = Inf, width = Inf)

# Final completion summary

cat(
  "\n",
  "==============================================\n",
  "CHART 4: DEMOGRAPHIC ACCESSIBILITY COMPLETED\n",
  "==============================================\n",
  "\n",
  "Populated census tracts: ",
  nrow(chart4_populated),
  "\n",
  "Total population: ",
  scales::comma(sum(chart4_populated$total_population)),
  "\n",
  "Demographic categories: ",
  nrow(chart4_data),
  "\n",
  "Rail network scenarios: ",
  nrow(chart4_citywide),
  "\n",
  "NYC subway-only limited proximity rate: ",
  round(chart4_citywide_rate, 2),
  "%",
  "\n",
  "Exported files: ",
  length(chart4_export_files),
  "\n",
  "Chart dimensions: 13 x 8 inches",
  "\n",
  "Chart saved to: ",
  "charts/final/04_demographic_subway_accessibility.png",
  "\n",
  "==============================================\n")

message("Final Chart 4 completed and exported.")

# 6. Chart 5: Additional commuting costs --------------------

# Examine the additional transportation expenditure
# associated with commuter rail accessibility in census
# tracts located outside the original subway and Staten
# Island Railway accessibility coverage.
#
# Compare six commuter rail fare scenarios against the
# hypothetical monthly subway expenditure benchmark.
#
# Construct a vertical grouped lollipop chart with
# sufficient horizontal spacing between fare zones
# and clearly visible expenditure annotations.


# 6.1. Load processed commuter rail datasets ----------------

chart5_transport <- read_csv(
  "data_processed/nyc_commuter_transportation_cost_summary.csv",
  show_col_types = FALSE
)

chart5_monthly_pass <- read_csv(
  "data_processed/nyc_commuter_monthly_pass_summary.csv",
  show_col_types = FALSE
)

chart5_scenarios <- read_csv(
  "data_processed/transportation_scenario_lookup.csv",
  show_col_types = FALSE
)


# Display imported dataset dimensions

print(dim(chart5_transport))

print(dim(chart5_monthly_pass))

print(dim(chart5_scenarios))


# 6.2. Validate source datasets -----------------------------

# Establish required transportation expenditure variables

chart5_required_variables <- c(
  "nearest_commuter_mode",
  "nearest_commuter_zone",
  "scenario_id",
  "scenario",
  "census_tracts",
  "population",
  "monthly_transportation_cost",
  "annualized_transportation_cost",
  "additional_monthly_cost",
  "transportation_cost_increase_pct"
)


# Validate required variables and dataset dimensions

stopifnot(
  all(
    chart5_required_variables %in%
      names(chart5_transport)
  ),
  
  nrow(chart5_transport) == 21,
  
  nrow(chart5_monthly_pass) == 3,
  
  n_distinct(
    chart5_transport$scenario_id
  ) == 7,
  
  !anyNA(
    chart5_transport$monthly_transportation_cost
  ),
  
  !anyNA(
    chart5_transport$additional_monthly_cost
  ),
  
  all(
    chart5_transport$monthly_transportation_cost > 0
  )
)


# Validate scenario coverage

chart5_scenario_validation <- chart5_transport %>%
  group_by(
    scenario_id,
    scenario
  ) %>%
  summarise(
    fare_zones = n(),
    
    census_tracts = sum(
      census_tracts
    ),
    
    population = sum(
      population
    ),
    
    .groups = "drop"
  )


stopifnot(
  nrow(chart5_scenario_validation) == 7,
  
  all(
    chart5_scenario_validation$fare_zones == 3
  ),
  
  all(
    chart5_scenario_validation$census_tracts == 77
  ),
  
  all(
    chart5_scenario_validation$population == 232367
  )
)


print(chart5_scenario_validation)


# 6.3. Establish geographic coverage ------------------------

# Use the subway benchmark scenario to establish the
# number of newly accessible census tracts and residents
# without duplicating observations across fare scenarios.

chart5_geographic_coverage <- chart5_transport %>%
  filter(
    scenario_id == "S0"
  ) %>%
  summarise(
    fare_zones = n(),
    
    census_tracts = sum(
      census_tracts
    ),
    
    population = sum(
      population
    )
  )


stopifnot(
  chart5_geographic_coverage$fare_zones == 3,
  
  chart5_geographic_coverage$census_tracts == 77,
  
  chart5_geographic_coverage$population == 232367
)


print(chart5_geographic_coverage)


# 6.4. Prepare transportation expenditure summary -----------

# Establish consistent commuter rail fare zone labels
# using the original railroad names and fare zone numbers.

chart5_transport_summary <- chart5_transport %>%
  mutate(
    rail_zone = case_when(
      nearest_commuter_mode == "Metro-North Railroad" &
        nearest_commuter_zone == 2 ~ "Metro-North Zone 2",
      
      nearest_commuter_mode == "Long Island Rail Road" &
        nearest_commuter_zone == 3 ~ "LIRR Zone 3",
      
      nearest_commuter_mode == "Long Island Rail Road" &
        nearest_commuter_zone == 4 ~ "LIRR Zone 4",
      
      TRUE ~ NA_character_
    )
  ) %>%
  select(
    rail_zone,
    nearest_commuter_mode,
    nearest_commuter_zone,
    scenario_id,
    scenario,
    census_tracts,
    population,
    monthly_transportation_cost,
    annualized_transportation_cost,
    additional_monthly_cost,
    transportation_cost_increase_pct
  )


# Validate commuter rail fare zone classifications

stopifnot(
  !anyNA(
    chart5_transport_summary$rail_zone
  ),
  
  n_distinct(
    chart5_transport_summary$rail_zone
  ) == 3
)


# Validate transportation expenditure by fare zone

chart5_transport_validation <- chart5_transport_summary %>%
  group_by(
    rail_zone
  ) %>%
  summarise(
    fare_scenarios = n_distinct(
      scenario_id
    ),
    
    consistent_tract_count = n_distinct(
      census_tracts
    ) == 1,
    
    consistent_population = n_distinct(
      population
    ) == 1,
    
    census_tracts = first(
      census_tracts
    ),
    
    population = first(
      population
    ),
    
    .groups = "drop"
  )


stopifnot(
  nrow(chart5_transport_validation) == 3,
  
  all(
    chart5_transport_validation$fare_scenarios == 7
  ),
  
  all(
    chart5_transport_validation$consistent_tract_count
  ),
  
  all(
    chart5_transport_validation$consistent_population
  ),
  
  sum(
    chart5_transport_validation$census_tracts
  ) == 77,
  
  sum(
    chart5_transport_validation$population
  ) == 232367
)


print(
  chart5_transport_validation,
  width = Inf
)


# Prepare transportation expenditure comparison

chart5_transport_comparison <- chart5_transport_summary %>%
  select(
    rail_zone,
    census_tracts,
    population,
    scenario_id,
    monthly_transportation_cost
  ) %>%
  pivot_wider(
    names_from = scenario_id,
    values_from = monthly_transportation_cost
  ) %>%
  rename(
    subway_baseline = S0,
    off_peak_tickets = S1,
    peak_tickets = S2,
    monthly_pass = S3,
    off_peak_with_subway = S4,
    peak_with_subway = S5,
    monthly_pass_with_subway = S6
  )


print(
  chart5_transport_comparison,
  width = Inf
)


message(
  "Chart 5 transportation expenditure summary validated."
)


# 6.5. Compare monthly commuter rail passes -----------------

# Compare monthly commuter rail passes with individual
# off-peak and peak ticket purchases.

chart5_pass_comparison <- chart5_transport_summary %>%
  filter(
    scenario_id %in% c(
      "S0",
      "S1",
      "S2",
      "S3"
    )
  ) %>%
  select(
    rail_zone,
    census_tracts,
    population,
    scenario_id,
    monthly_transportation_cost
  ) %>%
  pivot_wider(
    names_from = scenario_id,
    values_from = monthly_transportation_cost
  ) %>%
  rename(
    subway_cost = S0,
    off_peak_cost = S1,
    peak_cost = S2,
    monthly_pass_cost = S3
  ) %>%
  mutate(
    monthly_savings_vs_off_peak = round(
      off_peak_cost - monthly_pass_cost,
      2
    ),
    
    monthly_savings_vs_peak = round(
      peak_cost - monthly_pass_cost,
      2
    ),
    
    additional_cost_vs_subway = round(
      monthly_pass_cost - subway_cost,
      2
    ),
    
    annual_savings_vs_off_peak = round(
      monthly_savings_vs_off_peak * 12,
      2
    ),
    
    annual_savings_vs_peak = round(
      monthly_savings_vs_peak * 12,
      2
    ),
    
    additional_annual_cost_vs_subway = round(
      additional_cost_vs_subway * 12,
      2
    )
  )


# Validate monthly pass expenditure comparisons

stopifnot(
  nrow(chart5_pass_comparison) == 3,
  
  all(
    chart5_pass_comparison$monthly_savings_vs_off_peak > 0
  ),
  
  all(
    chart5_pass_comparison$monthly_savings_vs_peak > 0
  ),
  
  all(
    chart5_pass_comparison$additional_cost_vs_subway > 0
  )
)


print(
  chart5_pass_comparison,
  width = Inf
)


# 6.6. Establish subway expenditure benchmark ---------------

# The subway benchmark represents the hypothetical
# expenditure associated with 44 one-way subway trips
# per month at the historical fare of $2.90 per trip.

chart5_monthly_trips <- 44

chart5_subway_fare <- 2.90

chart5_subway_benchmark <- round(
  chart5_monthly_trips * chart5_subway_fare,
  2
)


# Validate benchmark against processed transportation data

chart5_benchmark_validation <- chart5_transport_summary %>%
  filter(
    scenario_id == "S0"
  ) %>%
  summarise(
    fare_zones = n_distinct(
      rail_zone
    ),
    
    minimum_cost = min(
      monthly_transportation_cost
    ),
    
    maximum_cost = max(
      monthly_transportation_cost
    ),
    
    valid_benchmark = all(
      near(
        monthly_transportation_cost,
        chart5_subway_benchmark
      )
    )
  )


stopifnot(
  near(
    chart5_subway_benchmark,
    127.60
  ),
  
  chart5_benchmark_validation$fare_zones == 3,
  
  chart5_benchmark_validation$valid_benchmark
)


print(chart5_benchmark_validation)


# 6.7. Calculate additional commuting expenditure -----------

# Calculate additional monthly transportation expenditure
# relative to the hypothetical subway benchmark.
#
# Retain the original total transportation expenditure
# and annualized expenditure for supporting documentation.

chart5_additional_cost_data <- chart5_transport_summary %>%
  filter(
    scenario_id != "S0"
  ) %>%
  mutate(
    subway_benchmark = chart5_subway_benchmark,
    
    additional_cost = round(
      monthly_transportation_cost - subway_benchmark,
      2
    ),
    
    additional_annual_cost = round(
      additional_cost * 12,
      2
    ),
    
    additional_cost_pct = (
      additional_cost / subway_benchmark
    ) * 100,
    
    additional_cost_label = paste0(
      "+",
      scales::dollar(
        additional_cost,
        accuracy = 0.01
      )
    )
  )


# Validate calculated additional transportation expenditure

chart5_additional_cost_validation <-
  chart5_additional_cost_data %>%
  group_by(
    rail_zone
  ) %>%
  summarise(
    fare_scenarios = n_distinct(
      scenario_id
    ),
    
    minimum_additional_cost = min(
      additional_cost
    ),
    
    maximum_additional_cost = max(
      additional_cost
    ),
    
    valid_additional_cost = all(
      near(
        additional_cost,
        additional_monthly_cost
      )
    ),
    
    positive_additional_cost = all(
      additional_cost > 0
    ),
    
    .groups = "drop"
  )


stopifnot(
  nrow(chart5_additional_cost_data) == 18,
  
  n_distinct(
    chart5_additional_cost_data$rail_zone
  ) == 3,
  
  n_distinct(
    chart5_additional_cost_data$scenario_id
  ) == 6,
  
  !anyNA(
    chart5_additional_cost_data$additional_cost
  ),
  
  all(
    chart5_additional_cost_validation$fare_scenarios == 6
  ),
  
  all(
    chart5_additional_cost_validation$valid_additional_cost
  ),
  
  all(
    chart5_additional_cost_validation$positive_additional_cost
  )
)


print(chart5_additional_cost_validation)


# 6.8. Prepare final visualization data ---------------------

# Establish scenario display order from left to right

chart5_scenario_order <- c(
  "S3",
  "S1",
  "S2",
  "S6",
  "S4",
  "S5"
)


# Establish descriptive fare scenario labels
#
# Use multiline labels to prevent overlapping scenario
# descriptions along the horizontal axis.

chart5_scenario_labels <- c(
  "S3" = "Monthly\npass",
  
  "S1" = "Off-peak\ntickets",
  
  "S2" = "Peak\ntickets",
  
  "S6" = "Monthly pass\n+ subway",
  
  "S4" = "Off-peak tickets\n+ subway",
  
  "S5" = "Peak tickets\n+ subway"
)


# Establish commuter rail fare zone order

chart5_zone_order <- c(
  "Metro-North Zone 2",
  "LIRR Zone 3",
  "LIRR Zone 4"
)


# Establish horizontal spacing between fare scenario groups

chart5_scenario_spacing <- 4


# Establish horizontal spacing between individual fare zones
#
# Explicit numeric offsets ensure that observations
# with identical expenditure values remain separated.

chart5_zone_offsets <- c(
  "Metro-North Zone 2" = -1,
  "LIRR Zone 3" = 0,
  "LIRR Zone 4" = 1
)


# Establish vertical spacing between points and labels

chart5_label_offset <- 12


# Prepare vertical lollipop chart data

chart5_cost_plot_data <- chart5_additional_cost_data %>%
  mutate(
    scenario_label = factor(
      scenario_id,
      levels = chart5_scenario_order,
      labels = unname(
        chart5_scenario_labels[
          chart5_scenario_order
        ]
      )
    ),
    
    rail_zone = factor(
      rail_zone,
      levels = chart5_zone_order
    ),
    
    scenario_position = as.numeric(
      scenario_label
    ) * chart5_scenario_spacing,
    
    zone_offset = unname(
      chart5_zone_offsets[
        as.character(rail_zone)
      ]
    ),
    
    plot_position = scenario_position +
      zone_offset,
    
    label_position = additional_cost +
      chart5_label_offset
  ) %>%
  arrange(
    scenario_position,
    rail_zone
  )


# Validate visualization data and plot positions

chart5_plot_validation <- chart5_cost_plot_data %>%
  group_by(
    scenario_id,
    scenario_label
  ) %>%
  summarise(
    fare_zones = n_distinct(
      rail_zone
    ),
    
    observations = n(),
    
    unique_plot_positions = n_distinct(
      plot_position
    ),
    
    minimum_horizontal_spacing = min(
      diff(
        sort(plot_position)
      )
    ),
    
    minimum_additional_cost = min(
      additional_cost
    ),
    
    maximum_additional_cost = max(
      additional_cost
    ),
    
    .groups = "drop"
  )


stopifnot(
  nrow(chart5_cost_plot_data) == 18,
  
  nrow(chart5_plot_validation) == 6,
  
  !anyNA(
    chart5_cost_plot_data$scenario_label
  ),
  
  !anyNA(
    chart5_cost_plot_data$rail_zone
  ),
  
  !anyNA(
    chart5_cost_plot_data$plot_position
  ),
  
  all(
    chart5_plot_validation$fare_zones == 3
  ),
  
  all(
    chart5_plot_validation$observations == 3
  ),
  
  all(
    chart5_plot_validation$unique_plot_positions == 3
  ),
  
  all(
    near(
      chart5_plot_validation$minimum_horizontal_spacing,
      1
    )
  ),
  
  n_distinct(
    chart5_cost_plot_data$plot_position
  ) == 18
)


print(chart5_plot_validation)


# Display prepared visualization data

print(
  chart5_cost_plot_data %>%
    select(
      rail_zone,
      scenario_id,
      scenario_label,
      monthly_transportation_cost,
      subway_benchmark,
      additional_cost,
      additional_annual_cost,
      plot_position,
      label_position
    ),
  n = Inf,
  width = Inf
)


# 6.9. Establish chart design and supporting text -----------

# Establish commuter rail fare zone colors

chart5_zone_colors <- c(
  "Metro-North Zone 2" = "#0072B2",
  "LIRR Zone 3" = "#E69F00",
  "LIRR Zone 4" = "#737373"
)


# Establish fare zone legend labels

chart5_zone_labels <- c(
  "Metro-North Zone 2" =
    "Metro-North Zone 2 (14 tracts)",
  
  "LIRR Zone 3" =
    "LIRR Zone 3 (62 tracts)",
  
  "LIRR Zone 4" =
    "LIRR Zone 4 (1 tract)"
)


# Establish horizontal axis positions

chart5_x_breaks <- seq_along(
  chart5_scenario_order
) * chart5_scenario_spacing


# Establish horizontal axis limits
#
# Include additional space before the first scenario
# and after the final scenario.

chart5_x_limits <- c(
  0.5,
  length(chart5_scenario_order) + 0.5
) * chart5_scenario_spacing


# Establish vertical expenditure axis
#
# Reserve sufficient space above the maximum additional
# transportation expenditure for rotated dollar labels.

chart5_y_max <- 720

chart5_y_breaks <- seq(
  0,
  600,
  100
)


# Establish subtle separators between fare scenario groups

chart5_group_separators <- tibble(
  separator_position = seq(
    1.5,
    length(chart5_scenario_order) - 0.5,
    1
  ) * chart5_scenario_spacing
)


# Establish chart title and subtitle

chart5_title <- paste0(
  "Commuter rail access comes ",
  "at an additional cost"
)

chart5_subtitle <- paste0(
  "Additional monthly expenditure above ",
  "the $127.60 subway benchmark"
)


# Establish methodological notes and source attribution

chart5_caption <- paste0(
  "Notes: Transportation expenditure assumes ",
  "44 one-way trips per month. ",
  "The subway benchmark is hypothetical.\n",
  
  "Analysis covers 77 census tracts newly accessible ",
  "through commuter rail, representing 232,367 residents.\n",
  
  "Monthly passes and individual tickets reflect ",
  "the fare schedules used in the underlying analysis.\n",
  
  "Source: Author's commuter rail accessibility ",
  "and affordability analysis."
)


# Establish publication dimensions
#
# Use a landscape canvas to provide sufficient
# horizontal spacing for all 18 lollipops.

chart5_export_width <- 16

chart5_export_height <- 10


# Validate visualization settings

stopifnot(
  all(
    chart5_zone_order %in%
      names(chart5_zone_colors)
  ),
  
  all(
    chart5_zone_order %in%
      names(chart5_zone_labels)
  ),
  
  min(
    chart5_cost_plot_data$plot_position
  ) > chart5_x_limits[1],
  
  max(
    chart5_cost_plot_data$plot_position
  ) < chart5_x_limits[2],
  
  max(
    chart5_cost_plot_data$label_position
  ) < chart5_y_max,
  
  chart5_scenario_spacing >
    (
      max(chart5_zone_offsets) -
        min(chart5_zone_offsets)
    )
)


message(
  "Chart 5 visualization data prepared and validated."
)


# 6.10. Construct final chart -------------------------------

# Construct a vertical grouped lollipop chart illustrating
# additional monthly transportation expenditure across
# six commuter rail fare scenarios and three fare zones.
#
# Maintain sufficient horizontal spacing between
# individual fare zones and rotate expenditure labels
# vertically to prevent overlapping annotations.

chart5 <- ggplot(
  chart5_cost_plot_data
) +
  
  # Separate individual fare scenario groups
  
  geom_vline(
    data = chart5_group_separators,
    aes(
      xintercept = separator_position
    ),
    color = "#E5E5E5",
    linewidth = 0.4,
    linetype = "dashed"
  ) +
  
  # Establish the zero additional expenditure benchmark
  
  geom_hline(
    yintercept = 0,
    color = "#888888",
    linewidth = 0.6
  ) +
  
  # Construct vertical lollipop stems
  
  geom_segment(
    aes(
      x = plot_position,
      xend = plot_position,
      y = 0,
      yend = additional_cost,
      color = rail_zone
    ),
    linewidth = 1.1,
    alpha = 0.85,
    lineend = "round",
    show.legend = FALSE
  ) +
  
  # Display additional transportation expenditure points
  
  geom_point(
    aes(
      x = plot_position,
      y = additional_cost,
      color = rail_zone
    ),
    size = 4
  ) +
  
  # Annotate additional monthly expenditure
  #
  # Rotate annotations by 90 degrees to ensure that
  # identical and similar expenditure values remain
  # independently readable.
  
  geom_text(
    aes(
      x = plot_position,
      y = label_position,
      label = additional_cost_label
    ),
    angle = 90,
    hjust = 0,
    vjust = 0.5,
    size = 4.5,
    fontface = "bold",
    color = "#222222"
  ) +
  
  # Establish commuter rail fare zone colors and labels
  
  scale_color_manual(
    values = chart5_zone_colors,
    breaks = chart5_zone_order,
    labels = unname(
      chart5_zone_labels[
        chart5_zone_order
      ]
    )
  ) +
  
  # Establish fare scenario labels and horizontal spacing
  
  scale_x_continuous(
    breaks = chart5_x_breaks,
    
    labels = unname(
      chart5_scenario_labels[
        chart5_scenario_order
      ]
    ),
    
    limits = chart5_x_limits,
    
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  # Establish additional monthly expenditure axis
  
  scale_y_continuous(
    breaks = chart5_y_breaks,
    
    labels = scales::label_dollar(
      accuracy = 1
    ),
    
    limits = c(
      0,
      chart5_y_max
    ),
    
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  # Establish legend layout
  
  guides(
    color = guide_legend(
      nrow = 1,
      byrow = TRUE,
      override.aes = list(
        size = 4.5,
        alpha = 1
      )
    )
  ) +
  
  # Establish chart annotations
  
  labs(
    title = chart5_title,
    subtitle = chart5_subtitle,
    x = NULL,
    y = "Additional monthly transportation cost",
    color = NULL,
    caption = chart5_caption
  ) +
  
  # Establish publication-ready visualization theme
  
  theme_minimal(
    base_size = 13
  ) +
  
  theme(
    plot.title.position = "plot",
    
    plot.title = element_text(
      size = 25,
      face = "bold",
      color = "#222222",
      margin = margin(
        b = 10
      )
    ),
    
    plot.subtitle = element_text(
      size = 14,
      color = "#555555",
      margin = margin(
        b = 20
      )
    ),
    
    axis.title.x = element_blank(),
    
    axis.title.y = element_text(
      size = 12.5,
      color = "#555555",
      margin = margin(
        r = 16
      )
    ),
    
    axis.text.x = element_text(
      size = 13,
      face = "bold",
      color = "#333333",
      lineheight = 1.15,
      margin = margin(
        t = 12
      )
    ),
    
    axis.text.y = element_text(
      size = 12,
      color = "#555555",
      margin = margin(
        r = 8
      )
    ),
    
    axis.ticks = element_blank(),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.major.y = element_line(
      color = "#E8E8E8",
      linewidth = 0.4
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    legend.position = "top",
    
    legend.justification = "left",
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = 12,
      color = "#333333"
    ),
    
    legend.key.width = grid::unit(
      0.5,
      "cm"
    ),
    
    legend.key.height = grid::unit(
      0.5,
      "cm"
    ),
    
    legend.spacing.x = grid::unit(
      0.35,
      "cm"
    ),
    
    legend.margin = margin(
      t = 0,
      r = 0,
      b = 20,
      l = 0
    ),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      size = 10.5,
      color = "#555555",
      hjust = 0,
      lineheight = 1.3,
      margin = margin(
        t = 22
      )
    ),
    
    plot.margin = margin(
      25,
      30,
      25,
      25
    )
  )


# Display final chart

print(chart5)


# 6.11. Export final chart and supporting data ---------------

# Validate availability of the original export function

stopifnot(
  exists(
    "save_final_chart",
    mode = "function"
  )
)


# Export publication-ready chart

save_final_chart(
  plot = chart5,
  filename = "05_commuter_rail_additional_cost.png",
  width = chart5_export_width,
  height = chart5_export_height
)


# Export final visualization data

write_csv(
  chart5_cost_plot_data,
  "data_processed/nyc_final_chart05_additional_cost.csv"
)


# Export complete transportation expenditure data

write_csv(
  chart5_transport_summary,
  "data_processed/nyc_final_chart05_transportation_cost.csv"
)


# Export transportation expenditure comparison

write_csv(
  chart5_transport_comparison,
  "data_processed/nyc_final_chart05_transportation_comparison.csv"
)


# Export monthly commuter rail pass comparison

write_csv(
  chart5_pass_comparison,
  "data_processed/nyc_final_chart05_monthly_pass.csv"
)


# Export geographic coverage validation

write_csv(
  chart5_geographic_coverage,
  "documentation/chart05_coverage_validation.csv"
)


# Export scenario validation

write_csv(
  chart5_scenario_validation,
  "documentation/chart05_scenario_validation.csv"
)


# Export transportation expenditure validation

write_csv(
  chart5_transport_validation,
  "documentation/chart05_transport_validation.csv"
)


# Export subway benchmark validation

write_csv(
  chart5_benchmark_validation,
  "documentation/chart05_benchmark_validation.csv"
)


# Export additional transportation expenditure validation

write_csv(
  chart5_additional_cost_validation,
  "documentation/chart05_additional_cost_validation.csv"
)


# Export final visualization validation

write_csv(
  chart5_plot_validation,
  "documentation/chart05_plot_validation.csv"
)


# Establish exported file inventory

chart5_export_files <- c(
  "charts/final/05_commuter_rail_additional_cost.png",
  
  "data_processed/nyc_final_chart05_additional_cost.csv",
  
  "data_processed/nyc_final_chart05_transportation_cost.csv",
  
  "data_processed/nyc_final_chart05_transportation_comparison.csv",
  
  "data_processed/nyc_final_chart05_monthly_pass.csv",
  
  "documentation/chart05_coverage_validation.csv",
  
  "documentation/chart05_scenario_validation.csv",
  
  "documentation/chart05_transport_validation.csv",
  
  "documentation/chart05_benchmark_validation.csv",
  
  "documentation/chart05_additional_cost_validation.csv",
  
  "documentation/chart05_plot_validation.csv"
)


# Validate exported files

stopifnot(
  all(
    file.exists(
      chart5_export_files
    )
  ),
  
  all(
    file.size(
      chart5_export_files
    ) > 0
  )
)


# Display final transportation expenditure comparison

print(
  chart5_transport_comparison,
  width = Inf
)


# Display monthly commuter rail pass comparison

print(
  chart5_pass_comparison,
  width = Inf
)


# Display additional monthly expenditure by fare scenario

print(
  chart5_cost_plot_data %>%
    select(
      rail_zone,
      scenario_label,
      monthly_transportation_cost,
      subway_benchmark,
      additional_cost,
      additional_annual_cost
    ),
  n = Inf,
  width = Inf
)


# Display final analytical results

cat(
  "\n",
  "==============================================\n",
  "CHART 5: ADDITIONAL COMMUTING COSTS COMPLETED\n",
  "==============================================\n",
  
  "Newly accessible census tracts: ",
  chart5_geographic_coverage$census_tracts,
  "\n",
  
  "Population within newly accessible tracts: ",
  format(
    chart5_geographic_coverage$population,
    big.mark = ","
  ),
  "\n",
  
  "Commuter rail fare zones: ",
  n_distinct(
    chart5_cost_plot_data$rail_zone
  ),
  "\n",
  
  "Total fare scenarios retained: ",
  n_distinct(
    chart5_transport_summary$scenario_id
  ),
  "\n",
  
  "Fare scenarios visualized: ",
  n_distinct(
    chart5_cost_plot_data$scenario_id
  ),
  "\n",
  
  "Monthly subway benchmark: ",
  scales::dollar(
    chart5_subway_benchmark,
    accuracy = 0.01
  ),
  "\n",
  
  "Minimum additional monthly cost: ",
  scales::dollar(
    min(
      chart5_cost_plot_data$additional_cost
    ),
    accuracy = 0.01
  ),
  "\n",
  
  "Maximum additional monthly cost: ",
  scales::dollar(
    max(
      chart5_cost_plot_data$additional_cost
    ),
    accuracy = 0.01
  ),
  "\n",
  
  "Chart orientation: Vertical grouped lollipop\n",
  
  "Horizontal spacing between individual fare zones: ",
  min(
    chart5_plot_validation$minimum_horizontal_spacing
  ),
  "\n",
  
  "Horizontal spacing between scenario centers: ",
  chart5_scenario_spacing,
  "\n",
  
  "Exported files: ",
  length(
    chart5_export_files
  ),
  "\n",
  
  "Chart dimensions: ",
  chart5_export_width,
  " x ",
  chart5_export_height,
  " inches\n",
  
  "Chart resolution: 300 DPI\n",
  
  "Chart location:\n",
  "charts/final/05_commuter_rail_additional_cost.png\n",
  
  "==============================================\n",
  sep = ""
)


message(
  "Final Chart 5 completed and exported."
)


# Open the exported publication-ready image
#
# Inspect the full-resolution chart rather than the
# compressed RStudio plotting pane.

if (interactive()) {
  browseURL(
    normalizePath(
      "charts/final/05_commuter_rail_additional_cost.png"
    )
  )
}

# 7. Chart 6: Financial consequences of higher fares --------

# Examine the financial consequences of higher commuter
# rail transportation expenditure in census tracts newly
# accessible through commuter rail.
#
# Compare modeled monthly budget deficits under solo
# and shared housing arrangements.
#
# Distinguish between census tracts already experiencing
# modeled deficits under the hypothetical subway benchmark,
# census tracts entering new deficits under higher fares,
# and census tracts remaining without modeled deficits.
#
# Construct a horizontal stacked bar chart with separate
# panels for solo and shared housing arrangements.


# 7.1. Load processed commuter rail financial datasets ------

chart6_financial <- read_csv(
  "data_processed/nyc_commuter_financial_impact_summary.csv",
  show_col_types = FALSE
)

chart6_transport <- read_csv(
  "data_processed/nyc_commuter_transportation_cost_summary.csv",
  show_col_types = FALSE
)

chart6_scenarios <- read_csv(
  "data_processed/transportation_scenario_lookup.csv",
  show_col_types = FALSE
)


# Display imported dataset dimensions

print(dim(chart6_financial))

print(dim(chart6_transport))

print(dim(chart6_scenarios))


# Display imported financial variables

print(names(chart6_financial))


# 7.2. Validate source datasets -----------------------------

# Establish required financial impact variables

chart6_required_variables <- c(
  "housing",
  "scenario_id",
  "scenario",
  "census_tracts",
  "population",
  "baseline_deficit_tracts",
  "scenario_deficit_tracts",
  "newly_deficit_tracts",
  "worsened_deficit_tracts",
  "resilience_decline_tracts",
  "resilience_decline_pct",
  "median_monthly_savings_loss",
  "median_additional_budget_shortfall"
)


# Validate required variables and dataset dimensions

stopifnot(
  all(
    chart6_required_variables %in%
      names(chart6_financial)
  ),
  
  nrow(chart6_financial) == 14,
  
  n_distinct(
    chart6_financial$housing
  ) == 2,
  
  n_distinct(
    chart6_financial$scenario_id
  ) == 7,
  
  setequal(
    unique(chart6_financial$housing),
    c(
      "Solo housing",
      "Shared housing"
    )
  ),
  
  setequal(
    unique(chart6_financial$scenario_id),
    paste0("S", 0:6)
  ),
  
  !anyNA(
    chart6_financial$baseline_deficit_tracts
  ),
  
  !anyNA(
    chart6_financial$scenario_deficit_tracts
  ),
  
  !anyNA(
    chart6_financial$newly_deficit_tracts
  )
)


# Validate housing and fare scenario combinations

chart6_scenario_validation <- chart6_financial %>%
  count(
    housing,
    scenario_id,
    name = "observations"
  )


stopifnot(
  nrow(chart6_scenario_validation) == 14,
  
  all(
    chart6_scenario_validation$observations == 1
  )
)


print(
  chart6_scenario_validation,
  n = Inf
)


# 7.3. Establish geographic and financial coverage ----------

# Establish geographic coverage using the hypothetical
# subway expenditure benchmark.
#
# Avoid duplicating geographic observations across
# multiple transportation scenarios.

chart6_geographic_coverage <- chart6_transport %>%
  filter(
    scenario_id == "S0"
  ) %>%
  summarise(
    fare_zones = n(),
    
    census_tracts = sum(
      census_tracts
    ),
    
    population = sum(
      population
    )
  )


# Establish available financial coverage separately
# for each housing arrangement.

chart6_financial_coverage <- chart6_financial %>%
  distinct(
    housing,
    census_tracts,
    population
  )


# Validate geographic and financial coverage

stopifnot(
  chart6_geographic_coverage$census_tracts == 77,
  
  chart6_geographic_coverage$population == 232367,
  
  nrow(chart6_financial_coverage) == 2,
  
  all(
    chart6_financial_coverage$census_tracts == 76
  ),
  
  all(
    chart6_financial_coverage$population == 231922
  )
)


# Calculate financial data availability

chart6_coverage_validation <- chart6_financial_coverage %>%
  mutate(
    geographic_tracts =
      chart6_geographic_coverage$census_tracts,
    
    geographic_population =
      chart6_geographic_coverage$population,
    
    excluded_tracts =
      geographic_tracts - census_tracts,
    
    excluded_population =
      geographic_population - population,
    
    financial_coverage_pct =
      100 * census_tracts / geographic_tracts,
    
    population_coverage_pct =
      100 * population / geographic_population
  )


stopifnot(
  all(
    chart6_coverage_validation$excluded_tracts == 1
  ),
  
  all(
    chart6_coverage_validation$excluded_population == 445
  )
)


print(
  chart6_coverage_validation,
  width = Inf
)


message(
  "Chart 6 geographic and financial coverage validated."
)


# 7.4. Establish modeled financial outcome categories -------

# Distinguish three mutually exclusive financial outcomes:
#
# 1. Baseline deficit:
#    Census tracts already experiencing modeled budget
#    deficits under the hypothetical subway benchmark.
#
# 2. New deficit:
#    Census tracts entering modeled budget deficits
#    under higher transportation expenditure.
#
# 3. No deficit:
#    Census tracts remaining without modeled budget
#    deficits under the corresponding fare scenario.


chart6_data <- chart6_financial %>%
  mutate(
    existing_deficit_tracts =
      baseline_deficit_tracts,
    
    no_deficit_tracts =
      census_tracts - scenario_deficit_tracts,
    
    existing_deficit_rate =
      100 * existing_deficit_tracts / census_tracts,
    
    newly_deficit_rate =
      100 * newly_deficit_tracts / census_tracts,
    
    no_deficit_rate =
      100 * no_deficit_tracts / census_tracts,
    
    total_deficit_rate =
      100 * scenario_deficit_tracts / census_tracts,
    
    deficit_increase_pp =
      total_deficit_rate - existing_deficit_rate,
    
    relative_deficit_increase_pct = if_else(
      existing_deficit_tracts > 0,
      
      100 * newly_deficit_tracts /
        existing_deficit_tracts,
      
      NA_real_
    )
  )


# Validate financial outcome classifications

chart6_aggregation_validation <- chart6_data %>%
  mutate(
    total_classified_tracts =
      existing_deficit_tracts +
      newly_deficit_tracts +
      no_deficit_tracts,
    
    total_classified_rate =
      existing_deficit_rate +
      newly_deficit_rate +
      no_deficit_rate,
    
    valid_deficit_count =
      existing_deficit_tracts +
      newly_deficit_tracts ==
      scenario_deficit_tracts,
    
    valid_tract_count =
      total_classified_tracts == census_tracts,
    
    valid_percentage = near(
      total_classified_rate,
      100
    ),
    
    valid_deficit_increase = near(
      deficit_increase_pp,
      newly_deficit_rate
    )
  ) %>%
  select(
    housing,
    scenario_id,
    census_tracts,
    existing_deficit_tracts,
    newly_deficit_tracts,
    no_deficit_tracts,
    total_classified_tracts,
    total_classified_rate,
    valid_deficit_count,
    valid_tract_count,
    valid_percentage,
    valid_deficit_increase
  )


stopifnot(
  all(
    chart6_data$existing_deficit_tracts >= 0
  ),
  
  all(
    chart6_data$newly_deficit_tracts >= 0
  ),
  
  all(
    chart6_data$no_deficit_tracts >= 0
  ),
  
  all(
    chart6_data$scenario_deficit_tracts <=
      chart6_data$census_tracts
  ),
  
  all(
    chart6_aggregation_validation$valid_deficit_count
  ),
  
  all(
    chart6_aggregation_validation$valid_tract_count
  ),
  
  all(
    chart6_aggregation_validation$valid_percentage
  ),
  
  all(
    chart6_aggregation_validation$valid_deficit_increase
  )
)


print(
  chart6_aggregation_validation,
  n = Inf,
  width = Inf
)


# 7.5. Validate hypothetical subway benchmark ---------------

# Establish baseline modeled financial outcomes for
# solo and shared housing arrangements.

chart6_baseline_summary <- chart6_data %>%
  filter(
    scenario_id == "S0"
  ) %>%
  select(
    housing,
    census_tracts,
    population,
    existing_deficit_tracts,
    newly_deficit_tracts,
    scenario_deficit_tracts,
    no_deficit_tracts,
    total_deficit_rate
  )


# Validate baseline financial outcomes

stopifnot(
  nrow(chart6_baseline_summary) == 2,
  
  all(
    chart6_baseline_summary$newly_deficit_tracts == 0
  ),
  
  all(
    chart6_baseline_summary$existing_deficit_tracts ==
      chart6_baseline_summary$scenario_deficit_tracts
  ),
  
  chart6_baseline_summary$scenario_deficit_tracts[
    chart6_baseline_summary$housing == "Solo housing"
  ] == 36,
  
  chart6_baseline_summary$scenario_deficit_tracts[
    chart6_baseline_summary$housing == "Shared housing"
  ] == 8
)


# Validate consistent baseline deficit counts across
# all transportation scenarios.

chart6_baseline_validation <- chart6_data %>%
  group_by(
    housing
  ) %>%
  summarise(
    fare_scenarios = n_distinct(
      scenario_id
    ),
    
    baseline_deficit_counts = n_distinct(
      existing_deficit_tracts
    ),
    
    baseline_deficit_tracts = first(
      existing_deficit_tracts
    ),
    
    baseline_deficit_rate = first(
      existing_deficit_rate
    ),
    
    .groups = "drop"
  )


stopifnot(
  all(
    chart6_baseline_validation$fare_scenarios == 7
  ),
  
  all(
    chart6_baseline_validation$baseline_deficit_counts == 1
  )
)


print(
  chart6_baseline_summary,
  width = Inf
)

print(
  chart6_baseline_validation,
  width = Inf
)


# 7.6. Compare solo and shared housing outcomes --------------

# Prepare complete financial outcome summary by
# housing arrangement and transportation scenario.

chart6_housing_summary <- chart6_data %>%
  select(
    housing,
    scenario_id,
    scenario,
    census_tracts,
    population,
    existing_deficit_tracts,
    newly_deficit_tracts,
    scenario_deficit_tracts,
    no_deficit_tracts,
    existing_deficit_rate,
    newly_deficit_rate,
    no_deficit_rate,
    total_deficit_rate,
    deficit_increase_pp,
    relative_deficit_increase_pct,
    worsened_deficit_tracts,
    resilience_decline_tracts,
    resilience_decline_pct,
    median_monthly_savings_loss,
    median_additional_budget_shortfall
  )


# Compare financial outcomes between solo and shared
# housing arrangements under identical fare scenarios.

chart6_housing_comparison <- chart6_housing_summary %>%
  mutate(
    housing_type = case_when(
      housing == "Solo housing" ~ "solo",
      
      housing == "Shared housing" ~ "shared",
      
      TRUE ~ NA_character_
    )
  ) %>%
  select(
    scenario_id,
    scenario,
    housing_type,
    scenario_deficit_tracts,
    newly_deficit_tracts,
    total_deficit_rate,
    deficit_increase_pp,
    resilience_decline_tracts
  ) %>%
  pivot_wider(
    names_from = housing_type,
    
    values_from = c(
      scenario_deficit_tracts,
      newly_deficit_tracts,
      total_deficit_rate,
      deficit_increase_pp,
      resilience_decline_tracts
    ),
    
    names_glue = "{.value}_{housing_type}"
  ) %>%
  mutate(
    housing_deficit_gap_tracts =
      scenario_deficit_tracts_solo -
      scenario_deficit_tracts_shared,
    
    housing_deficit_gap_pp =
      total_deficit_rate_solo -
      total_deficit_rate_shared
  )


# Validate housing arrangement comparisons

chart6_housing_validation <- chart6_housing_comparison %>%
  mutate(
    valid_deficit_comparison =
      scenario_deficit_tracts_solo >=
      scenario_deficit_tracts_shared,
    
    valid_deficit_rate_comparison =
      total_deficit_rate_solo >=
      total_deficit_rate_shared
  )


stopifnot(
  nrow(chart6_housing_summary) == 14,
  
  nrow(chart6_housing_comparison) == 7,
  
  !anyNA(
    chart6_housing_comparison$housing_deficit_gap_tracts
  ),
  
  all(
    chart6_housing_validation$valid_deficit_comparison
  ),
  
  all(
    chart6_housing_validation$valid_deficit_rate_comparison
  )
)


print(
  chart6_housing_summary,
  n = Inf,
  width = Inf
)


print(
  chart6_housing_comparison,
  n = Inf,
  width = Inf
)


message(
  "Chart 6 housing arrangement comparisons validated."
)


# 7.7. Compare financial benefits of monthly passes ---------

# Compare modeled financial outcomes under individual
# peak ticket purchases and monthly commuter rail passes.
#
# Conduct comparisons separately for commuter rail-only
# journeys and journeys requiring additional subway travel.

chart6_pass_financial_comparison <- chart6_data %>%
  filter(
    scenario_id %in% c(
      "S2",
      "S3",
      "S5",
      "S6"
    )
  ) %>%
  select(
    housing,
    scenario_id,
    scenario_deficit_tracts,
    total_deficit_rate
  ) %>%
  pivot_wider(
    names_from = scenario_id,
    
    values_from = c(
      scenario_deficit_tracts,
      total_deficit_rate
    ),
    
    names_glue = "{.value}_{scenario_id}"
  ) %>%
  mutate(
    avoided_deficit_tracts_rail_only =
      scenario_deficit_tracts_S2 -
      scenario_deficit_tracts_S3,
    
    avoided_deficit_rate_pp_rail_only =
      total_deficit_rate_S2 -
      total_deficit_rate_S3,
    
    avoided_deficit_tracts_with_subway =
      scenario_deficit_tracts_S5 -
      scenario_deficit_tracts_S6,
    
    avoided_deficit_rate_pp_with_subway =
      total_deficit_rate_S5 -
      total_deficit_rate_S6
  )


# Validate monthly pass financial comparisons

stopifnot(
  nrow(chart6_pass_financial_comparison) == 2,
  
  all(
    chart6_pass_financial_comparison$
      avoided_deficit_tracts_rail_only >= 0
  ),
  
  all(
    chart6_pass_financial_comparison$
      avoided_deficit_tracts_with_subway >= 0
  )
)


print(
  chart6_pass_financial_comparison,
  width = Inf
)


# 7.8. Establish principal analytical findings --------------

# Retain the hypothetical subway benchmark, monthly
# commuter rail passes, individual peak tickets and
# corresponding scenarios requiring subway travel.

chart6_key_findings <- chart6_data %>%
  filter(
    scenario_id %in% c(
      "S0",
      "S2",
      "S3",
      "S5",
      "S6"
    )
  ) %>%
  select(
    housing,
    scenario_id,
    scenario,
    census_tracts,
    existing_deficit_tracts,
    newly_deficit_tracts,
    scenario_deficit_tracts,
    total_deficit_rate,
    deficit_increase_pp,
    worsened_deficit_tracts,
    resilience_decline_tracts,
    resilience_decline_pct
  )


# Identify the fare scenario with the highest modeled
# deficit rate for each housing arrangement.

chart6_highest_deficit <- chart6_data %>%
  group_by(
    housing
  ) %>%
  slice_max(
    order_by = total_deficit_rate,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    housing,
    scenario_id,
    scenario,
    census_tracts,
    existing_deficit_tracts,
    newly_deficit_tracts,
    scenario_deficit_tracts,
    existing_deficit_rate,
    total_deficit_rate,
    deficit_increase_pp
  )


# Validate principal analytical findings

stopifnot(
  nrow(chart6_highest_deficit) == 2,
  
  all(
    chart6_highest_deficit$scenario_id == "S5"
  ),
  
  chart6_highest_deficit$scenario_deficit_tracts[
    chart6_highest_deficit$housing == "Solo housing"
  ] == 54,
  
  chart6_highest_deficit$newly_deficit_tracts[
    chart6_highest_deficit$housing == "Solo housing"
  ] == 18,
  
  chart6_highest_deficit$scenario_deficit_tracts[
    chart6_highest_deficit$housing == "Shared housing"
  ] == 15,
  
  chart6_highest_deficit$newly_deficit_tracts[
    chart6_highest_deficit$housing == "Shared housing"
  ] == 7
)


print(
  chart6_key_findings,
  n = Inf,
  width = Inf
)


print(
  chart6_highest_deficit,
  width = Inf
)


# 7.9. Prepare final visualization data ---------------------

# Establish fare scenario display order.
#
# Maintain the same order used in Chart 5 while
# including the hypothetical subway benchmark.

chart6_scenario_order <- c(
  "S0",
  "S3",
  "S1",
  "S2",
  "S6",
  "S4",
  "S5"
)


# Establish descriptive fare scenario labels

chart6_scenario_labels <- c(
  "S0" = "Subway benchmark",
  
  "S3" = "Monthly pass",
  
  "S1" = "Off-peak tickets",
  
  "S2" = "Peak tickets",
  
  "S6" = "Monthly pass + subway",
  
  "S4" = "Off-peak tickets + subway",
  
  "S5" = "Peak tickets + subway"
)


# Establish housing arrangement display order

chart6_housing_order <- c(
  "Solo housing",
  "Shared housing"
)


# Establish financial outcome display order

chart6_outcome_order <- c(
  "Baseline deficit",
  "New deficit",
  "No deficit"
)


# Establish vertical spacing between individual bars

chart6_scenario_spacing <- 1.5


# Establish individual bar thickness
#
# Maintain sufficient white space between bars
# to improve readability.

chart6_bar_width <- 0.80


# Prepare financial outcome data in long format

chart6_plot_data <- chart6_data %>%
  select(
    housing,
    scenario_id,
    scenario,
    census_tracts,
    existing_deficit_tracts,
    newly_deficit_tracts,
    no_deficit_tracts,
    total_deficit_rate
  ) %>%
  pivot_longer(
    cols = c(
      existing_deficit_tracts,
      newly_deficit_tracts,
      no_deficit_tracts
    ),
    
    names_to = "financial_outcome",
    
    values_to = "tract_count"
  ) %>%
  mutate(
    tract_rate =
      100 * tract_count / census_tracts,
    
    scenario_label = factor(
      scenario_id,
      
      levels = rev(
        chart6_scenario_order
      ),
      
      labels = unname(
        chart6_scenario_labels[
          rev(chart6_scenario_order)
        ]
      )
    ),
    
    scenario_position =
      as.numeric(scenario_label) *
      chart6_scenario_spacing,
    
    housing = factor(
      housing,
      levels = chart6_housing_order
    ),
    
    financial_outcome = factor(
      financial_outcome,
      
      levels = c(
        "existing_deficit_tracts",
        "newly_deficit_tracts",
        "no_deficit_tracts"
      ),
      
      labels = chart6_outcome_order
    )
  ) %>%
  arrange(
    housing,
    desc(scenario_position),
    financial_outcome
  )


# Prepare total modeled deficit percentage annotations

chart6_deficit_labels <- chart6_plot_data %>%
  distinct(
    housing,
    scenario_id,
    scenario_label,
    scenario_position,
    total_deficit_rate
  ) %>%
  mutate(
    deficit_label = scales::percent(
      total_deficit_rate / 100,
      accuracy = 0.1
    ),
    
    label_position = 103
  )


# Prepare annotations for newly occurring modeled deficits
#
# Position annotations at the center of each red segment.

chart6_new_deficit_labels <- chart6_data %>%
  filter(
    newly_deficit_tracts > 0
  ) %>%
  mutate(
    scenario_label = factor(
      scenario_id,
      
      levels = rev(
        chart6_scenario_order
      ),
      
      labels = unname(
        chart6_scenario_labels[
          rev(chart6_scenario_order)
        ]
      )
    ),
    
    scenario_position =
      as.numeric(scenario_label) *
      chart6_scenario_spacing,
    
    housing = factor(
      housing,
      levels = chart6_housing_order
    ),
    
    label_position =
      existing_deficit_rate +
      newly_deficit_rate / 2,
    
    new_deficit_label = paste0(
      "+",
      newly_deficit_tracts
    )
  )


# Validate final visualization data

chart6_plot_validation <- chart6_plot_data %>%
  group_by(
    housing,
    scenario_id
  ) %>%
  summarise(
    outcome_categories = n_distinct(
      financial_outcome
    ),
    
    total_tracts = sum(
      tract_count
    ),
    
    total_rate = sum(
      tract_rate
    ),
    
    valid_tract_count =
      total_tracts == 76,
    
    valid_percentage = near(
      total_rate,
      100
    ),
    
    .groups = "drop"
  )


stopifnot(
  nrow(chart6_plot_data) == 42,
  
  nrow(chart6_deficit_labels) == 14,
  
  nrow(chart6_new_deficit_labels) == 10,
  
  nrow(chart6_plot_validation) == 14,
  
  !anyNA(
    chart6_plot_data$scenario_position
  ),
  
  !anyNA(
    chart6_plot_data$financial_outcome
  ),
  
  !anyNA(
    chart6_plot_data$housing
  ),
  
  all(
    chart6_plot_validation$outcome_categories == 3
  ),
  
  all(
    chart6_plot_validation$valid_tract_count
  ),
  
  all(
    chart6_plot_validation$valid_percentage
  ),
  
  chart6_scenario_spacing > chart6_bar_width
)


print(
  chart6_plot_validation,
  n = Inf,
  width = Inf
)


print(
  chart6_plot_data,
  n = Inf,
  width = Inf
)


message(
  "Chart 6 visualization data prepared and validated."
)


# 7.10. Establish chart design and supporting text ----------

# Establish financial outcome colors
#
# Use neutral gray for existing modeled deficits,
# red for newly occurring modeled deficits and
# light gray for tracts remaining without deficits.

chart6_outcome_colors <- c(
  "Baseline deficit" = "#969DA5",
  
  "New deficit" = "#C74740",
  
  "No deficit" = "#E6E8EB"
)


# Establish horizontal percentage axis

chart6_x_breaks <- c(
  0,
  25,
  50,
  75,
  100
)


# Reserve additional space for percentage annotations
# positioned outside the stacked bars.

chart6_x_limits <- c(
  0,
  120
)


# Establish vertical scenario axis positions

chart6_y_breaks <- seq_along(
  chart6_scenario_order
) * chart6_scenario_spacing


# Establish vertical axis limits

chart6_y_limits <- c(
  0.5,
  length(chart6_scenario_order) + 0.5
) * chart6_scenario_spacing


# Establish chart title and subtitle

chart6_title <- paste0(
  "Higher commuter rail fares push more ",
  "modeled budgets into deficit"
)

chart6_subtitle <- paste0(
  "Financial outcomes under solo and shared housing ",
  "in newly rail-accessible NYC census tracts"
)


# Establish methodological notes and source attribution

chart6_caption <- paste0(
  "Notes: Financial analysis covers 76 of 77 newly ",
  "rail-accessible census tracts, representing ",
  "231,922 residents.\n",
  
  "The subway benchmark represents hypothetical ",
  "monthly transportation expenditure of $127.60. ",
  "Fare scenarios assume 44 one-way trips per month.\n",
  
  "Red segments and positive annotations indicate ",
  "additional census tracts entering modeled budget ",
  "deficits relative to the subway benchmark.\n",
  
  "Percentages indicate total modeled deficit rates. ",
  "Financial outcomes represent tract-level budget ",
  "models, not observed individual household outcomes.\n",
  
  "Source: Author's commuter rail accessibility ",
  "and affordability analysis."
)


# Establish publication dimensions
#
# Use a wide landscape canvas to provide sufficient
# space for both housing arrangement panels and
# percentage annotations.

chart6_export_width <- 16

chart6_export_height <- 10


# Validate visualization settings

stopifnot(
  all(
    chart6_outcome_order %in%
      names(chart6_outcome_colors)
  ),
  
  max(
    chart6_deficit_labels$label_position
  ) < chart6_x_limits[2],
  
  min(
    chart6_plot_data$scenario_position
  ) > chart6_y_limits[1],
  
  max(
    chart6_plot_data$scenario_position
  ) < chart6_y_limits[2]
)


# 7.11. Construct final chart -------------------------------

# Construct a horizontal stacked bar chart illustrating
# modeled financial outcomes under seven transportation
# scenarios and two housing arrangements.
#
# Use separate panels to communicate the differences
# between solo and shared housing arrangements.
#
# Maintain generous spacing between individual bars
# and between the two housing arrangement panels.

chart6 <- ggplot(
  chart6_plot_data,
  
  aes(
    x = tract_rate,
    y = scenario_position,
    fill = financial_outcome,
    group = financial_outcome
  )
) +
  
  # Construct horizontal stacked bars
  
  geom_col(
    position = position_stack(
      reverse = TRUE
    ),
    
    orientation = "y",
    
    width = chart6_bar_width
  ) +
  
  # Annotate newly occurring modeled deficits
  
  geom_text(
    data = chart6_new_deficit_labels,
    
    aes(
      x = label_position,
      y = scenario_position,
      label = new_deficit_label
    ),
    
    inherit.aes = FALSE,
    
    color = "white",
    
    fontface = "bold",
    
    size = 4
  ) +
  
  # Display total modeled deficit percentages
  
  geom_text(
    data = chart6_deficit_labels,
    
    aes(
      x = label_position,
      y = scenario_position,
      label = deficit_label
    ),
    
    inherit.aes = FALSE,
    
    hjust = 0,
    
    vjust = 0.5,
    
    fontface = "bold",
    
    color = "#333333",
    
    size = 4.5
  ) +
  
  # Separate solo and shared housing arrangements
  
  facet_wrap(
    ~ housing,
    
    nrow = 1
  ) +
  
  # Establish financial outcome colors
  
  scale_fill_manual(
    values = chart6_outcome_colors,
    
    breaks = chart6_outcome_order,
    
    drop = FALSE
  ) +
  
  # Establish horizontal percentage axis
  
  scale_x_continuous(
    breaks = chart6_x_breaks,
    
    labels = scales::label_percent(
      scale = 1,
      accuracy = 1
    ),
    
    limits = chart6_x_limits,
    
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  # Establish vertical fare scenario axis
  
  scale_y_continuous(
    breaks = chart6_y_breaks,
    
    labels = unname(
      chart6_scenario_labels[
        rev(chart6_scenario_order)
      ]
    ),
    
    limits = chart6_y_limits,
    
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  # Establish legend layout
  
  guides(
    fill = guide_legend(
      nrow = 1,
      
      byrow = TRUE
    )
  ) +
  
  # Establish chart annotations
  
  labs(
    title = chart6_title,
    
    subtitle = chart6_subtitle,
    
    x = "Share of census tracts",
    
    y = NULL,
    
    fill = NULL,
    
    caption = chart6_caption
  ) +
  
  # Establish publication-ready visualization theme
  
  theme_minimal(
    base_size = 13
  ) +
  
  theme(
    plot.title.position = "plot",
    
    plot.title = element_text(
      size = 23,
      
      face = "bold",
      
      color = "#222222",
      
      margin = margin(
        b = 10
      )
    ),
    
    plot.subtitle = element_text(
      size = 13,
      
      color = "#555555",
      
      margin = margin(
        b = 20
      )
    ),
    
    axis.title.x = element_text(
      size = 12,
      
      color = "#555555",
      
      margin = margin(
        t = 16
      )
    ),
    
    axis.title.y = element_blank(),
    
    axis.text.x = element_text(
      size = 11,
      
      color = "#555555"
    ),
    
    axis.text.y = element_text(
      size = 12,
      
      color = "#333333",
      
      face = "bold",
      
      margin = margin(
        r = 12
      )
    ),
    
    axis.ticks = element_blank(),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    panel.background = element_rect(
      fill = "white",
      
      color = NA
    ),
    
    plot.background = element_rect(
      fill = "white",
      
      color = NA
    ),
    
    strip.background = element_blank(),
    
    strip.text = element_text(
      size = 16,
      
      face = "bold",
      
      color = "#222222",
      
      margin = margin(
        t = 8,
        b = 18
      )
    ),
    
    panel.spacing.x = grid::unit(
      1.2,
      "cm"
    ),
    
    legend.position = "top",
    
    legend.justification = "left",
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = 12,
      
      color = "#333333"
    ),
    
    legend.key.width = grid::unit(
      0.6,
      "cm"
    ),
    
    legend.key.height = grid::unit(
      0.5,
      "cm"
    ),
    
    legend.spacing.x = grid::unit(
      0.35,
      "cm"
    ),
    
    legend.margin = margin(
      t = 0,
      r = 0,
      b = 15,
      l = 0
    ),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      size = 10,
      
      color = "#555555",
      
      hjust = 0,
      
      lineheight = 1.3,
      
      margin = margin(
        t = 20
      )
    ),
    
    plot.margin = margin(
      25,
      30,
      25,
      25
    )
  )


# Display final chart

print(chart6)


# 7.12. Export final chart and supporting data ---------------

# Validate availability of the original export function

stopifnot(
  exists(
    "save_final_chart",
    mode = "function"
  )
)


# Export publication-ready chart

save_final_chart(
  plot = chart6,
  
  filename = "06_commuter_rail_financial_consequences.png",
  
  width = chart6_export_width,
  
  height = chart6_export_height
)


# Export final visualization data

write_csv(
  chart6_plot_data,
  
  "data_processed/nyc_final_chart06_financial_outcomes.csv"
)


# Export complete housing arrangement summary

write_csv(
  chart6_housing_summary,
  
  "data_processed/nyc_final_chart06_housing_summary.csv"
)


# Export housing arrangement comparison

write_csv(
  chart6_housing_comparison,
  
  "data_processed/nyc_final_chart06_housing_comparison.csv"
)


# Export monthly pass financial comparison

write_csv(
  chart6_pass_financial_comparison,
  
  "data_processed/nyc_final_chart06_pass_comparison.csv"
)


# Export principal analytical findings

write_csv(
  chart6_key_findings,
  
  "data_processed/nyc_final_chart06_key_findings.csv"
)


# Export highest modeled deficit scenarios

write_csv(
  chart6_highest_deficit,
  
  "data_processed/nyc_final_chart06_highest_deficit.csv"
)


# Export baseline financial outcome summary

write_csv(
  chart6_baseline_summary,
  
  "data_processed/nyc_final_chart06_baseline_summary.csv"
)


# Export geographic and financial coverage validation

write_csv(
  chart6_coverage_validation,
  
  "documentation/chart06_coverage_validation.csv"
)


# Export housing and scenario validation

write_csv(
  chart6_scenario_validation,
  
  "documentation/chart06_scenario_validation.csv"
)


# Export financial outcome aggregation validation

write_csv(
  chart6_aggregation_validation,
  
  "documentation/chart06_aggregation_validation.csv"
)


# Export baseline financial validation

write_csv(
  chart6_baseline_validation,
  
  "documentation/chart06_baseline_validation.csv"
)


# Export housing arrangement validation

write_csv(
  chart6_housing_validation,
  
  "documentation/chart06_housing_validation.csv"
)


# Export final visualization validation

write_csv(
  chart6_plot_validation,
  
  "documentation/chart06_plot_validation.csv"
)


# Establish exported file inventory

chart6_export_files <- c(
  "charts/final/06_commuter_rail_financial_consequences.png",
  
  "data_processed/nyc_final_chart06_financial_outcomes.csv",
  
  "data_processed/nyc_final_chart06_housing_summary.csv",
  
  "data_processed/nyc_final_chart06_housing_comparison.csv",
  
  "data_processed/nyc_final_chart06_pass_comparison.csv",
  
  "data_processed/nyc_final_chart06_key_findings.csv",
  
  "data_processed/nyc_final_chart06_highest_deficit.csv",
  
  "data_processed/nyc_final_chart06_baseline_summary.csv",
  
  "documentation/chart06_coverage_validation.csv",
  
  "documentation/chart06_scenario_validation.csv",
  
  "documentation/chart06_aggregation_validation.csv",
  
  "documentation/chart06_baseline_validation.csv",
  
  "documentation/chart06_housing_validation.csv",
  
  "documentation/chart06_plot_validation.csv"
)


# Validate exported files

stopifnot(
  all(
    file.exists(
      chart6_export_files
    )
  ),
  
  all(
    file.size(
      chart6_export_files
    ) > 0
  )
)


# Display final housing arrangement comparisons

print(
  chart6_housing_comparison %>%
    select(
      scenario,
      scenario_deficit_tracts_solo,
      scenario_deficit_tracts_shared,
      newly_deficit_tracts_solo,
      newly_deficit_tracts_shared,
      total_deficit_rate_solo,
      total_deficit_rate_shared,
      housing_deficit_gap_pp
    ),
  
  n = Inf,
  
  width = Inf
)


# Display financial benefits of monthly commuter rail passes

print(
  chart6_pass_financial_comparison,
  
  width = Inf
)


# Display highest modeled deficit scenarios

print(
  chart6_highest_deficit,
  
  width = Inf
)


# 7.13. Display final analytical results ---------------------

# Extract solo housing benchmark

chart6_solo_baseline <- chart6_data %>%
  filter(
    housing == "Solo housing",
    
    scenario_id == "S0"
  )


# Extract shared housing benchmark

chart6_shared_baseline <- chart6_data %>%
  filter(
    housing == "Shared housing",
    
    scenario_id == "S0"
  )


# Extract highest-cost solo housing scenario

chart6_solo_peak_subway <- chart6_data %>%
  filter(
    housing == "Solo housing",
    
    scenario_id == "S5"
  )


# Extract highest-cost shared housing scenario

chart6_shared_peak_subway <- chart6_data %>%
  filter(
    housing == "Shared housing",
    
    scenario_id == "S5"
  )


# Display final analytical results

cat(
  "\n",
  "==============================================\n",
  "CHART 6: FINANCIAL CONSEQUENCES COMPLETED\n",
  "==============================================\n",
  
  "Newly accessible census tracts: ",
  chart6_geographic_coverage$census_tracts,
  "\n",
  
  "Population within newly accessible tracts: ",
  format(
    chart6_geographic_coverage$population,
    big.mark = ","
  ),
  "\n",
  
  "Census tracts with available financial data: ",
  unique(
    chart6_financial_coverage$census_tracts
  ),
  "\n",
  
  "Population represented in financial analysis: ",
  format(
    unique(
      chart6_financial_coverage$population
    ),
    big.mark = ","
  ),
  "\n",
  
  "Housing arrangements: ",
  n_distinct(
    chart6_data$housing
  ),
  "\n",
  
  "Transportation scenarios: ",
  n_distinct(
    chart6_data$scenario_id
  ),
  "\n",
  
  "\n",
  "SOLO HOUSING\n",
  "----------------------------------------------\n",
  
  "Baseline deficit tracts: ",
  chart6_solo_baseline$scenario_deficit_tracts,
  "\n",
  
  "Baseline deficit rate: ",
  round(
    chart6_solo_baseline$total_deficit_rate,
    1
  ),
  "%\n",
  
  "Peak tickets + subway deficit tracts: ",
  chart6_solo_peak_subway$scenario_deficit_tracts,
  "\n",
  
  "Peak tickets + subway deficit rate: ",
  round(
    chart6_solo_peak_subway$total_deficit_rate,
    1
  ),
  "%\n",
  
  "Newly deficit tracts: ",
  chart6_solo_peak_subway$newly_deficit_tracts,
  "\n",
  
  "Deficit rate increase: ",
  round(
    chart6_solo_peak_subway$deficit_increase_pp,
    1
  ),
  " percentage points\n",
  
  "\n",
  "SHARED HOUSING\n",
  "----------------------------------------------\n",
  
  "Baseline deficit tracts: ",
  chart6_shared_baseline$scenario_deficit_tracts,
  "\n",
  
  "Baseline deficit rate: ",
  round(
    chart6_shared_baseline$total_deficit_rate,
    1
  ),
  "%\n",
  
  "Peak tickets + subway deficit tracts: ",
  chart6_shared_peak_subway$scenario_deficit_tracts,
  "\n",
  
  "Peak tickets + subway deficit rate: ",
  round(
    chart6_shared_peak_subway$total_deficit_rate,
    1
  ),
  "%\n",
  
  "Newly deficit tracts: ",
  chart6_shared_peak_subway$newly_deficit_tracts,
  "\n",
  
  "Deficit rate increase: ",
  round(
    chart6_shared_peak_subway$deficit_increase_pp,
    1
  ),
  " percentage points\n",
  
  "\n",
  "EXPORT SUMMARY\n",
  "----------------------------------------------\n",
  
  "Exported files: ",
  length(
    chart6_export_files
  ),
  "\n",
  
  "Chart dimensions: ",
  chart6_export_width,
  " x ",
  chart6_export_height,
  " inches\n",
  
  "Chart resolution: 300 DPI\n",
  
  "Chart location:\n",
  "charts/final/06_commuter_rail_financial_consequences.png\n",
  
  "==============================================\n",
  
  sep = ""
)


message(
  "Final Chart 6 completed and exported."
)


# Open exported publication-ready image

if (interactive()) {
  browseURL(
    normalizePath(
      "charts/final/06_commuter_rail_financial_consequences.png"
    )
  )
}

# 8. Chart 7 - Cumulative Urban Disadvantage Across HVI Levels --------

# 8.1. Import required datasets --------

library(tidyverse)
library(scales)
library(patchwork)

chart7_source <- read_csv(
  "data_processed/nyc_tract_final_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()),
  guess_max = 2325)

chart7_environmental_source <- read_csv(
  "data_processed/nyc_tract_validated_environmental_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()))

# Review source datasets

dim(chart7_source)
dim(chart7_environmental_source)

names(chart7_source)
names(chart7_environmental_source)

# Validate source datasets

stopifnot(
  nrow(chart7_source) == 2325,
  nrow(chart7_environmental_source) == 2325,
  !anyNA(chart7_source$geoid),
  !anyNA(chart7_environmental_source$geoid),
  !anyDuplicated(chart7_source$geoid),
  !anyDuplicated(chart7_environmental_source$geoid),
  setequal(
    chart7_source$geoid,
    chart7_environmental_source$geoid))


# 8.2. Validate required analytical variables --------

chart7_required_variables <- c(
  "geoid",
  "population",
  "hvi_score",
  "hvi_assignment_reliable",
  "affordability_eligible",
  "median_earnings",
  "median_gross_rent",
  "monthly_net_earnings",
  "monthly_housing_solo",
  "after_tax_fare_burden_pct",
  "monthly_residual_after_transit_solo",
  "monthly_residual_after_transit_shared",
  "financial_deficit_solo",
  "financial_deficit_shared",
  "geographic_disadvantage",
  "limited_rail_proximity")

chart7_environmental_variables <- c(
  "geoid",
  "tract_surface_temp_mean_f",
  "tract_air_temp_mean_f",
  "surface_air_temp_difference_f",
  "surface_temp_coverage_pct",
  "air_temp_coverage_pct",
  "surface_temp_coverage_reliable",
  "air_temp_coverage_reliable",
  "environmental_observation_date",
  "environmental_temperature_unit_status")

# Identify missing variables

setdiff(
  chart7_required_variables,
  names(chart7_source))

setdiff(
  chart7_environmental_variables,
  names(chart7_environmental_source))

# Confirm required variables

stopifnot(
  all(chart7_required_variables %in%
        names(chart7_source)),
  
  all(chart7_environmental_variables %in%
        names(chart7_environmental_source)),
  
  all(chart7_source$hvi_score %in% 1:5 |
        is.na(chart7_source$hvi_score)),
  
  identical(
    chart7_source$geographic_disadvantage,
    chart7_source$limited_rail_proximity))

# Validate geographic disadvantage

chart7_geographic_validation <- chart7_source %>%
  summarise(
    total_tracts = n(),
    
    within_rail_coverage = sum(
      geographic_disadvantage == FALSE,
      na.rm = TRUE),
    
    outside_rail_coverage = sum(
      geographic_disadvantage == TRUE,
      na.rm = TRUE),
    
    missing_classification = sum(
      is.na(geographic_disadvantage)))

chart7_geographic_validation %>%
  print(width = Inf)

stopifnot(
  chart7_geographic_validation$total_tracts == 2325,
  chart7_geographic_validation$within_rail_coverage == 1547,
  chart7_geographic_validation$outside_rail_coverage == 778,
  chart7_geographic_validation$missing_classification == 0)


# 8.3. Integrate validated environmental indicators --------

chart7_integrated <- chart7_source %>%
  select(all_of(chart7_required_variables)) %>%
  left_join(
    chart7_environmental_source %>%
      select(all_of(chart7_environmental_variables)),
    by = "geoid",
    relationship = "one-to-one")

# Validate integrated dataset

stopifnot(
  nrow(chart7_integrated) == 2325,
  !anyDuplicated(chart7_integrated$geoid),
  !anyNA(chart7_integrated$geoid),
  setequal(
    chart7_integrated$geoid,
    chart7_source$geoid))

# Review environmental observation date

chart7_integrated %>%
  distinct(
    environmental_observation_date,
    environmental_temperature_unit_status) %>%
  print(width = Inf)

stopifnot(
  !anyNA(
    chart7_integrated$environmental_observation_date),
  
  all(
    as.Date(
      chart7_integrated$environmental_observation_date) ==
      as.Date("2023-09-02")))

# Validate environmental measurements

chart7_environmental_validation <- chart7_integrated %>%
  summarise(
    total_tracts = n(),
    
    missing_surface_temperature = sum(
      is.na(tract_surface_temp_mean_f)),
    
    missing_air_temperature = sum(
      is.na(tract_air_temp_mean_f)),
    
    reliable_surface_temperature = sum(
      surface_temp_coverage_reliable == TRUE,
      na.rm = TRUE),
    
    reliable_air_temperature = sum(
      air_temp_coverage_reliable == TRUE,
      na.rm = TRUE),
    
    mean_surface_temp_f = mean(
      tract_surface_temp_mean_f,
      na.rm = TRUE),
    
    median_surface_temp_f = median(
      tract_surface_temp_mean_f,
      na.rm = TRUE),
    
    minimum_surface_temp_f = min(
      tract_surface_temp_mean_f,
      na.rm = TRUE),
    
    maximum_surface_temp_f = max(
      tract_surface_temp_mean_f,
      na.rm = TRUE),
    
    mean_air_temp_f = mean(
      tract_air_temp_mean_f,
      na.rm = TRUE),
    
    median_air_temp_f = median(
      tract_air_temp_mean_f,
      na.rm = TRUE),
    
    minimum_air_temp_f = min(
      tract_air_temp_mean_f,
      na.rm = TRUE),
    
    maximum_air_temp_f = max(
      tract_air_temp_mean_f,
      na.rm = TRUE),
    
    mean_surface_air_difference_f = mean(
      surface_air_temp_difference_f,
      na.rm = TRUE))

chart7_environmental_validation %>%
  print(width = Inf)

stopifnot(
  chart7_environmental_validation$missing_surface_temperature == 0,
  
  chart7_environmental_validation$missing_air_temperature == 0,
  
  chart7_environmental_validation$reliable_surface_temperature == 2325,
  
  chart7_environmental_validation$reliable_air_temperature == 2325,
  
  all(abs(
    chart7_integrated$surface_air_temp_difference_f -
      (
        chart7_integrated$tract_surface_temp_mean_f -
          chart7_integrated$tract_air_temp_mean_f
      )) < 0.000001))


# 8.4. Define HVI classifications --------

chart7_hvi_lookup <- tibble(
  hvi_score = 1:5,
  
  hvi_group = c(
    "Lowest",
    "Low",
    "Moderate",
    "High",
    "Highest"),
  
  hvi_description = c(
    "Lowest relative heat vulnerability",
    "Low relative heat vulnerability",
    "Moderate relative heat vulnerability",
    "High relative heat vulnerability",
    "Highest relative heat vulnerability"),
  
  hvi_color = c(
    "#FEE8C8",
    "#FDBB84",
    "#FC8D59",
    "#E34A33",
    "#B30000"))

chart7_hvi_components <- tribble(
  ~component, ~description,
  
  "Surface temperature",
  "Exposure to elevated surface temperatures",
  
  "Vegetation",
  "Availability of vegetation and natural cooling",
  
  "Air conditioning",
  "Household access to indoor cooling",
  
  "Income",
  "Economic resources available to cope with extreme heat",
  
  "Racial inequity",
  "Structural inequities associated with heat vulnerability")

chart7_hvi_lookup %>%
  print(width = Inf)

chart7_hvi_components %>%
  print(width = Inf)


# 8.5. Define common analytical sample --------

chart7_complete_variables <- c(
  "population",
  "median_earnings",
  "median_gross_rent",
  "monthly_net_earnings",
  "monthly_housing_solo",
  "after_tax_fare_burden_pct",
  "monthly_residual_after_transit_solo",
  "monthly_residual_after_transit_shared",
  "financial_deficit_solo",
  "financial_deficit_shared",
  "geographic_disadvantage",
  "tract_surface_temp_mean_f",
  "tract_air_temp_mean_f",
  "surface_air_temp_difference_f")

chart7_numeric_variables <- c(
  "population",
  "median_earnings",
  "median_gross_rent",
  "monthly_net_earnings",
  "monthly_housing_solo",
  "after_tax_fare_burden_pct",
  "monthly_residual_after_transit_solo",
  "monthly_residual_after_transit_shared",
  "tract_surface_temp_mean_f",
  "tract_air_temp_mean_f",
  "surface_air_temp_difference_f")

# Define analytical eligibility flags

chart7_integrated <- chart7_integrated %>%
  mutate(
    chart7_reliable_hvi_flag =
      !is.na(hvi_assignment_reliable) &
      hvi_assignment_reliable == TRUE &
      hvi_score %in% 1:5,
    
    chart7_affordability_flag =
      !is.na(affordability_eligible) &
      affordability_eligible == TRUE,
    
    chart7_environmental_flag =
      !is.na(surface_temp_coverage_reliable) &
      surface_temp_coverage_reliable == TRUE &
      !is.na(air_temp_coverage_reliable) &
      air_temp_coverage_reliable == TRUE &
      is.finite(tract_surface_temp_mean_f) &
      is.finite(tract_air_temp_mean_f),
    
    chart7_joint_eligibility_flag =
      chart7_reliable_hvi_flag &
      chart7_affordability_flag &
      chart7_environmental_flag,
    
    chart7_complete_case_flag = if_all(
      all_of(chart7_complete_variables),
      ~ !is.na(.x)),
    
    chart7_finite_values_flag = if_all(
      all_of(chart7_numeric_variables),
      ~ is.finite(.x)),
    
    chart7_valid_financial_flag =
      coalesce(population > 0, FALSE) &
      coalesce(median_earnings > 0, FALSE) &
      coalesce(monthly_net_earnings > 0, FALSE) &
      coalesce(monthly_housing_solo >= 0, FALSE) &
      coalesce(after_tax_fare_burden_pct >= 0, FALSE),
    
    chart7_final_sample_flag =
      chart7_joint_eligibility_flag &
      chart7_complete_case_flag &
      chart7_finite_values_flag &
      chart7_valid_financial_flag)

# Summarize analytical coverage

chart7_coverage_summary <- chart7_integrated %>%
  group_by(hvi_score) %>%
  summarise(
    total_tracts = n(),
    
    total_population = sum(
      population,
      na.rm = TRUE),
    
    reliable_hvi_tracts = sum(
      chart7_reliable_hvi_flag),
    
    affordability_eligible_tracts = sum(
      chart7_affordability_flag),
    
    reliable_environmental_tracts = sum(
      chart7_environmental_flag),
    
    jointly_eligible_tracts = sum(
      chart7_joint_eligibility_flag),
    
    final_analytical_tracts = sum(
      chart7_final_sample_flag),
    
    additional_complete_case_exclusions =
      sum(chart7_joint_eligibility_flag) -
      sum(chart7_final_sample_flag),
    
    final_analytical_population = sum(
      population[chart7_final_sample_flag],
      na.rm = TRUE),
    
    .groups = "drop") %>%
  mutate(
    tract_coverage_pct =
      final_analytical_tracts /
      total_tracts * 100,
    
    population_coverage_pct = if_else(
      total_population > 0,
      final_analytical_population /
        total_population * 100,
      NA_real_)) %>%
  arrange(hvi_score)

chart7_coverage_summary %>%
  print(n = Inf, width = Inf)

# Validate analytical coverage

stopifnot(
  !anyNA(
    chart7_integrated$chart7_final_sample_flag),
  
  sum(
    chart7_coverage_summary$total_tracts) == 2325,
  
  sum(
    chart7_coverage_summary$reliable_hvi_tracts) == 2287,
  
  sum(
    chart7_coverage_summary$affordability_eligible_tracts) == 2175,
  
  sum(
    chart7_coverage_summary$reliable_environmental_tracts) == 2325,
  
  all(
    chart7_coverage_summary$jointly_eligible_tracts <=
      chart7_coverage_summary$reliable_hvi_tracts),
  
  all(
    chart7_coverage_summary$jointly_eligible_tracts <=
      chart7_coverage_summary$affordability_eligible_tracts),
  
  all(
    chart7_coverage_summary$jointly_eligible_tracts >=
      pmax(
        0,
        chart7_coverage_summary$reliable_hvi_tracts +
          chart7_coverage_summary$affordability_eligible_tracts -
          chart7_coverage_summary$total_tracts)),
  
  all(
    chart7_coverage_summary$additional_complete_case_exclusions >= 0))

# Prepare final analytical sample

chart7_data <- chart7_integrated %>%
  filter(chart7_final_sample_flag) %>%
  left_join(
    chart7_hvi_lookup,
    by = "hvi_score",
    relationship = "many-to-one") %>%
  mutate(
    hvi_group = factor(
      hvi_group,
      levels = chart7_hvi_lookup$hvi_group),
    
    solo_housing_burden_pct =
      monthly_housing_solo /
      monthly_net_earnings * 100,
    
    surface_temperature_c =
      (tract_surface_temp_mean_f - 32) * 5 / 9,
    
    air_temperature_c =
      (tract_air_temp_mean_f - 32) * 5 / 9,
    
    surface_air_difference_c =
      surface_air_temp_difference_f * 5 / 9)

# Validate final analytical sample

stopifnot(
  nrow(chart7_data) > 0,
  
  nrow(chart7_data) ==
    sum(
      chart7_coverage_summary$final_analytical_tracts),
  
  !anyDuplicated(chart7_data$geoid),
  
  setequal(
    unique(chart7_data$hvi_score),
    1:5),
  
  all(
    chart7_data$hvi_assignment_reliable == TRUE),
  
  all(
    chart7_data$affordability_eligible == TRUE),
  
  all(
    chart7_data$surface_temp_coverage_reliable == TRUE),
  
  all(
    chart7_data$air_temp_coverage_reliable == TRUE),
  
  all(
    is.finite(chart7_data$solo_housing_burden_pct)),
  
  all(
    chart7_data$financial_deficit_solo ==
      (chart7_data$monthly_residual_after_transit_solo < 0)),
  
  all(
    chart7_data$financial_deficit_shared ==
      (chart7_data$monthly_residual_after_transit_shared < 0)))

dim(chart7_data)

chart7_data %>%
  count(hvi_score, hvi_group) %>%
  print(n = Inf)


# 8.6. Calculate environmental conditions by HVI --------

# Prepare environmental-only analytical sample

chart7_environmental_sample <- chart7_integrated %>%
  filter(
    chart7_reliable_hvi_flag,
    chart7_environmental_flag) %>%
  left_join(
    chart7_hvi_lookup,
    by = "hvi_score",
    relationship = "many-to-one")

stopifnot(
  nrow(chart7_environmental_sample) == 2287,
  !anyDuplicated(chart7_environmental_sample$geoid))

# Calculate environmental indicators by HVI category

chart7_environmental_summary <- chart7_environmental_sample %>%
  group_by(hvi_score, hvi_group) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(
      population,
      na.rm = TRUE),
    
    mean_surface_temp_f = mean(
      tract_surface_temp_mean_f),
    
    median_surface_temp_f = median(
      tract_surface_temp_mean_f),
    
    minimum_surface_temp_f = min(
      tract_surface_temp_mean_f),
    
    maximum_surface_temp_f = max(
      tract_surface_temp_mean_f),
    
    surface_temp_q25_f = quantile(
      tract_surface_temp_mean_f,
      0.25,
      names = FALSE),
    
    surface_temp_q75_f = quantile(
      tract_surface_temp_mean_f,
      0.75,
      names = FALSE),
    
    mean_air_temp_f = mean(
      tract_air_temp_mean_f),
    
    median_air_temp_f = median(
      tract_air_temp_mean_f),
    
    minimum_air_temp_f = min(
      tract_air_temp_mean_f),
    
    maximum_air_temp_f = max(
      tract_air_temp_mean_f),
    
    air_temp_q25_f = quantile(
      tract_air_temp_mean_f,
      0.25,
      names = FALSE),
    
    air_temp_q75_f = quantile(
      tract_air_temp_mean_f,
      0.75,
      names = FALSE),
    
    mean_surface_air_difference_f = mean(
      surface_air_temp_difference_f),
    
    .groups = "drop") %>%
  mutate(
    mean_surface_temp_c =
      (mean_surface_temp_f - 32) * 5 / 9,
    
    mean_air_temp_c =
      (mean_air_temp_f - 32) * 5 / 9,
    
    mean_surface_air_difference_c =
      mean_surface_air_difference_f * 5 / 9) %>%
  arrange(hvi_score)

chart7_environmental_summary %>%
  print(n = Inf, width = Inf)


# 8.7. Calculate cumulative disadvantage by HVI --------

chart7_hvi_summary <- chart7_data %>%
  group_by(hvi_score, hvi_group) %>%
  summarise(
    census_tracts = n(),
    
    population = sum(
      population,
      na.rm = TRUE),
    
    mean_surface_temp_f = mean(
      tract_surface_temp_mean_f),
    
    median_surface_temp_f = median(
      tract_surface_temp_mean_f),
    
    surface_temp_q25_f = quantile(
      tract_surface_temp_mean_f,
      0.25,
      names = FALSE),
    
    surface_temp_q75_f = quantile(
      tract_surface_temp_mean_f,
      0.75,
      names = FALSE),
    
    mean_air_temp_f = mean(
      tract_air_temp_mean_f),
    
    median_air_temp_f = median(
      tract_air_temp_mean_f),
    
    air_temp_q25_f = quantile(
      tract_air_temp_mean_f,
      0.25,
      names = FALSE),
    
    air_temp_q75_f = quantile(
      tract_air_temp_mean_f,
      0.75,
      names = FALSE),
    
    mean_surface_air_difference_f = mean(
      surface_air_temp_difference_f),
    
    median_annual_earnings = median(
      median_earnings),
    
    median_monthly_net_earnings = median(
      monthly_net_earnings),
    
    median_monthly_rent = median(
      median_gross_rent),
    
    median_solo_housing_burden_pct = median(
      solo_housing_burden_pct),
    
    geographic_disadvantage_tracts = sum(
      geographic_disadvantage == TRUE),
    
    geographic_disadvantage_pct = mean(
      geographic_disadvantage == TRUE) * 100,
    
    median_after_tax_fare_burden_pct = median(
      after_tax_fare_burden_pct),
    
    solo_deficit_tracts = sum(
      financial_deficit_solo == TRUE),
    
    solo_deficit_pct = mean(
      financial_deficit_solo == TRUE) * 100,
    
    shared_deficit_tracts = sum(
      financial_deficit_shared == TRUE),
    
    shared_deficit_pct = mean(
      financial_deficit_shared == TRUE) * 100,
    
    median_monthly_balance_solo = median(
      monthly_residual_after_transit_solo),
    
    median_monthly_balance_shared = median(
      monthly_residual_after_transit_shared),
    
    .groups = "drop") %>%
  mutate(
    mean_surface_temp_c =
      (mean_surface_temp_f - 32) * 5 / 9,
    
    mean_air_temp_c =
      (mean_air_temp_f - 32) * 5 / 9,
    
    mean_surface_air_difference_c =
      mean_surface_air_difference_f * 5 / 9) %>%
  arrange(hvi_score)

# Review HVI summary

chart7_hvi_summary %>%
  print(n = Inf, width = Inf)

# Validate HVI summary

stopifnot(
  nrow(chart7_hvi_summary) == 5,
  
  identical(
    as.integer(chart7_hvi_summary$hvi_score),
    1:5),
  
  sum(chart7_hvi_summary$census_tracts) ==
    nrow(chart7_data),
  
  sum(chart7_hvi_summary$population) ==
    sum(chart7_data$population),
  
  all(between(
    chart7_hvi_summary$geographic_disadvantage_pct,
    0, 100)),
  
  all(between(
    chart7_hvi_summary$solo_deficit_pct,
    0, 100)),
  
  all(between(
    chart7_hvi_summary$shared_deficit_pct,
    0, 100)),
  
  all(
    chart7_hvi_summary$solo_deficit_pct >=
      chart7_hvi_summary$shared_deficit_pct))


# 8.8. Prepare publication indicators --------

chart7_indicator_lookup <- tribble(
  ~indicator, ~indicator_label, ~dimension, ~measurement, ~panel,
  
  "mean_surface_temp_f",
  "Mean surface temperature",
  "Environmental exposure",
  "Degrees Fahrenheit", "A",
  
  "mean_air_temp_f",
  "Mean air temperature",
  "Environmental exposure",
  "Degrees Fahrenheit", "B",
  
  "median_annual_earnings",
  "Median annual personal earnings",
  "Economic conditions",
  "US dollars per year", "C",
  
  "geographic_disadvantage_pct",
  "Outside subway / SIR coverage",
  "Geographic accessibility",
  "Percentage of census tracts", "D",
  
  "median_after_tax_fare_burden_pct",
  "After-tax subway fare burden",
  "Transportation affordability",
  "Percentage of net earnings", "E",
  
  "solo_deficit_pct",
  "Modeled budget deficits - solo housing",
  "Financial resilience",
  "Percentage of census tracts", "F",
  
  "shared_deficit_pct",
  "Modeled budget deficits - shared housing",
  "Financial resilience",
  "Percentage of census tracts", "F")

chart7_plot_data <- chart7_hvi_summary %>%
  select(
    hvi_score,
    hvi_group,
    census_tracts,
    population,
    all_of(chart7_indicator_lookup$indicator)) %>%
  pivot_longer(
    cols = all_of(chart7_indicator_lookup$indicator),
    names_to = "indicator",
    values_to = "value") %>%
  left_join(
    chart7_indicator_lookup,
    by = "indicator",
    relationship = "many-to-one") %>%
  arrange(panel, indicator, hvi_score)

# Validate publication indicators

stopifnot(
  nrow(chart7_plot_data) == 35,
  all(is.finite(chart7_plot_data$value)),
  !anyNA(chart7_plot_data$indicator_label))

chart7_plot_data %>%
  print(n = Inf, width = Inf)


# 8.9. Compare HVI categories --------

chart7_endpoint_comparison <- chart7_plot_data %>%
  filter(hvi_score %in% c(1, 5)) %>%
  select(
    indicator,
    indicator_label,
    dimension,
    measurement,
    hvi_score,
    value) %>%
  pivot_wider(
    names_from = hvi_score,
    values_from = value,
    names_prefix = "hvi_") %>%
  mutate(
    absolute_difference = hvi_5 - hvi_1,
    
    difference_unit = case_when(
      measurement == "Degrees Fahrenheit" ~
        "Degrees Fahrenheit",
      
      measurement == "US dollars per year" ~
        "US dollars per year",
      
      str_detect(measurement, "^Percentage") ~
        "Percentage points",
      
      TRUE ~ measurement),
    
    comparison_direction = case_when(
      absolute_difference > 0 ~ "Higher in HVI 5",
      absolute_difference < 0 ~ "Lower in HVI 5",
      TRUE ~ "No difference"))

chart7_endpoint_comparison %>%
  print(n = Inf, width = Inf)

# Identify highest and lowest indicator values

chart7_indicator_extremes <- chart7_plot_data %>%
  group_by(
    indicator,
    indicator_label,
    measurement) %>%
  filter(
    near(value, min(value)) |
      near(value, max(value))) %>%
  mutate(
    extreme_type = case_when(
      near(min(value), max(value)) ~
        "Constant across categories",
      
      near(value, min(value)) ~
        "Lowest observed value",
      
      near(value, max(value)) ~
        "Highest observed value")) %>%
  ungroup() %>%
  select(
    indicator,
    indicator_label,
    measurement,
    hvi_score,
    hvi_group,
    value,
    extreme_type)

chart7_indicator_extremes %>%
  print(n = Inf, width = Inf)

# Compare common and environmental-only samples

chart7_environmental_sample_comparison <-
  chart7_environmental_summary %>%
  select(
    hvi_score,
    environmental_only_tracts = census_tracts,
    environmental_only_surface_temp_f = mean_surface_temp_f,
    environmental_only_air_temp_f = mean_air_temp_f) %>%
  left_join(
    chart7_hvi_summary %>%
      select(
        hvi_score,
        common_sample_tracts = census_tracts,
        common_sample_surface_temp_f = mean_surface_temp_f,
        common_sample_air_temp_f = mean_air_temp_f),
    by = "hvi_score",
    relationship = "one-to-one") %>%
  mutate(
    excluded_tracts =
      environmental_only_tracts -
      common_sample_tracts,
    
    surface_temp_difference_f =
      common_sample_surface_temp_f -
      environmental_only_surface_temp_f,
    
    air_temp_difference_f =
      common_sample_air_temp_f -
      environmental_only_air_temp_f)

chart7_environmental_sample_comparison %>%
  print(n = Inf, width = Inf)

stopifnot(
  all(
    chart7_environmental_sample_comparison$excluded_tracts >= 0))


# 8.10. Define chart formatting --------

chart7_sample_size <- nrow(chart7_data)

chart7_sample_population <- sum(
  chart7_data$population,
  na.rm = TRUE)

chart7_axis_labels <- paste0(
  "HVI ",
  chart7_hvi_lookup$hvi_score,
  "\n",
  chart7_hvi_lookup$hvi_group)

chart7_sample_labels <- paste0(
  "HVI ",
  chart7_hvi_summary$hvi_score,
  ": n = ",
  comma(chart7_hvi_summary$census_tracts),
  collapse = "  |  ")

# Define chart colors

chart7_color_surface <- "#B84D3D"
chart7_color_air <- "#0072B2"
chart7_color_earnings <- "#426B56"
chart7_color_geographic <- "#737373"
chart7_color_fare <- "#D08A35"
chart7_color_solo <- "#B84D3D"
chart7_color_shared <- "#0072B2"

# Define common panel theme

chart7_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      color = "#222222",
      margin = margin(b = 6)),
    
    plot.subtitle = element_text(
      size = 11.5,
      color = "#555555",
      margin = margin(b = 16)),
    
    plot.title.position = "plot",
    
    axis.title = element_blank(),
    
    axis.text.x = element_text(
      size = 11,
      face = "bold",
      color = "#222222",
      lineheight = 1.1,
      margin = margin(t = 10)),
    
    axis.text.y = element_text(
      size = 11,
      color = "#555555"),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.major.y = element_line(
      color = "#E8E8E8",
      linewidth = 0.4),
    
    panel.grid.minor = element_blank(),
    
    axis.ticks = element_blank(),
    
    legend.position = "bottom",
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = 11),
    
    plot.background = element_rect(
      fill = "white",
      color = NA),
    
    plot.margin = margin(
      22, 22, 22, 22))

# Define common HVI axis

chart7_x_scale <- scale_x_continuous(
  breaks = 1:5,
  labels = chart7_axis_labels,
  limits = c(0.5, 5.5),
  expand = expansion(mult = 0))

# Define numerical label formatting

chart7_label_size <- 4

chart7_point_size <- 3.8

chart7_line_width <- 1.2

chart7_label_vjust <- 0

# Define corrected numerical label offsets

chart7_temperature_label_offset <- 1

chart7_geographic_label_offset <- 8

chart7_financial_label_offset <- 8

chart7_relative_label_offset <- 0.07

# Define temperature label positions

chart7_temperature_plot_data <- chart7_hvi_summary %>%
  mutate(
    surface_label_position = pmax(
      mean_surface_temp_f,
      surface_temp_q75_f) +
      chart7_temperature_label_offset,
    
    air_label_position = pmax(
      mean_air_temp_f,
      air_temp_q75_f) +
      chart7_temperature_label_offset)

# Define common temperature scale

chart7_temperature_values <- c(
  chart7_temperature_plot_data$mean_surface_temp_f,
  chart7_temperature_plot_data$mean_air_temp_f,
  chart7_temperature_plot_data$surface_temp_q25_f,
  chart7_temperature_plot_data$surface_temp_q75_f,
  chart7_temperature_plot_data$air_temp_q25_f,
  chart7_temperature_plot_data$air_temp_q75_f,
  chart7_temperature_plot_data$surface_label_position,
  chart7_temperature_plot_data$air_label_position)

chart7_temperature_lower <- floor(
  (min(chart7_temperature_values) - 2) / 5) * 5

chart7_temperature_upper <- ceiling(
  (max(chart7_temperature_values) + 2) / 5) * 5

chart7_temperature_scale <- scale_y_continuous(
  limits = c(
    chart7_temperature_lower,
    chart7_temperature_upper),
  
  breaks = seq(
    chart7_temperature_lower,
    chart7_temperature_upper,
    by = 5),
  
  labels = label_number(
    suffix = "°F"),
  
  expand = expansion(mult = 0))


# 8.11. Create HVI explanatory graphic --------

chart7_hvi_header_data <- chart7_hvi_lookup %>%
  mutate(
    label = paste0(
      "HVI ",
      hvi_score,
      "\n",
      hvi_group),
    
    label_color = if_else(
      hvi_score >= 4,
      "#FFFFFF",
      "#222222"))

chart7_hvi_header <- ggplot(
  chart7_hvi_header_data,
  aes(x = hvi_score, y = 1)) +
  
  geom_tile(
    aes(fill = hvi_color),
    width = 0.97,
    height = 0.85) +
  
  geom_text(
    aes(
      label = label,
      color = label_color),
    size = 5,
    fontface = "bold",
    lineheight = 1.1) +
  
  scale_fill_identity() +
  
  scale_color_identity() +
  
  scale_x_continuous(
    limits = c(0.5, 5.5),
    expand = expansion(mult = 0)) +
  
  scale_y_continuous(
    limits = c(0.5, 1.5),
    expand = expansion(mult = 0)) +
  
  labs(
    title = "Understanding the Heat Vulnerability Index",
    
    subtitle = paste0(
      "The HVI combines surface temperature, vegetation, ",
      "air conditioning access, income and racial inequities.\n",
      "The five categories represent relative heat vulnerability, ",
      "not fixed temperature thresholds.")) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      size = 18,
      face = "bold",
      color = "#222222",
      margin = margin(b = 8)),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#555555",
      lineheight = 1.3,
      margin = margin(b = 14)),
    
    plot.margin = margin(
      15, 22, 15, 22),
    
    plot.background = element_rect(
      fill = "white",
      color = NA))

print(chart7_hvi_header)


# 8.12. Create environmental temperature panels --------

# Panel A - Surface temperature

chart7_panel_a <- ggplot(
  chart7_temperature_plot_data,
  aes(
    x = hvi_score,
    y = mean_surface_temp_f)) +
  
  geom_linerange(
    aes(
      ymin = surface_temp_q25_f,
      ymax = surface_temp_q75_f),
    color = chart7_color_surface,
    linewidth = 3.5,
    alpha = 0.25) +
  
  geom_line(
    color = chart7_color_surface,
    linewidth = chart7_line_width) +
  
  geom_point(
    color = chart7_color_surface,
    size = chart7_point_size) +
  
  geom_text(
    aes(
      y = surface_label_position,
      label = paste0(
        number(
          mean_surface_temp_f,
          accuracy = 0.1),
        "°F")),
    color = chart7_color_surface,
    size = chart7_label_size,
    fontface = "bold",
    vjust = chart7_label_vjust) +
  
  chart7_x_scale +
  
  chart7_temperature_scale +
  
  labs(
    title = "A. Surface temperature",
    
    subtitle =
      "Mean tract surface temperature on September 2, 2023") +
  
  chart7_theme

# Panel B - Air temperature

chart7_panel_b <- ggplot(
  chart7_temperature_plot_data,
  aes(
    x = hvi_score,
    y = mean_air_temp_f)) +
  
  geom_linerange(
    aes(
      ymin = air_temp_q25_f,
      ymax = air_temp_q75_f),
    color = chart7_color_air,
    linewidth = 3.5,
    alpha = 0.25) +
  
  geom_line(
    color = chart7_color_air,
    linewidth = chart7_line_width) +
  
  geom_point(
    color = chart7_color_air,
    size = chart7_point_size) +
  
  geom_text(
    aes(
      y = air_label_position,
      label = paste0(
        number(
          mean_air_temp_f,
          accuracy = 0.1),
        "°F")),
    color = chart7_color_air,
    size = chart7_label_size,
    fontface = "bold",
    vjust = chart7_label_vjust) +
  
  chart7_x_scale +
  
  chart7_temperature_scale +
  
  labs(
    title = "B. Air temperature",
    
    subtitle =
      "Mean tract air temperature on September 2, 2023") +
  
  chart7_theme

print(chart7_panel_a)
print(chart7_panel_b)


# 8.13. Create economic and geographic panels --------

# Panel C - Annual personal earnings

chart7_earnings_upper <- ceiling(
  max(chart7_hvi_summary$median_annual_earnings) *
    1.3 / 10000) * 10000

chart7_earnings_label_offset <-
  chart7_earnings_upper *
  chart7_relative_label_offset

chart7_panel_c <- ggplot(
  chart7_hvi_summary,
  aes(
    x = hvi_score,
    y = median_annual_earnings)) +
  
  geom_line(
    color = chart7_color_earnings,
    linewidth = chart7_line_width) +
  
  geom_point(
    color = chart7_color_earnings,
    size = chart7_point_size) +
  
  geom_text(
    aes(
      label = dollar(
        median_annual_earnings,
        accuracy = 1)),
    color = chart7_color_earnings,
    size = chart7_label_size,
    fontface = "bold",
    nudge_y = chart7_earnings_label_offset,
    vjust = chart7_label_vjust) +
  
  chart7_x_scale +
  
  scale_y_continuous(
    limits = c(
      0,
      chart7_earnings_upper),
    
    breaks = breaks_pretty(n = 5),
    
    labels = label_number(
      prefix = "$",
      scale = 0.001,
      suffix = "k"),
    
    expand = expansion(mult = 0)) +
  
  labs(
    title = "C. Annual personal earnings",
    
    subtitle =
      "Median of census tract median annual earnings") +
  
  chart7_theme

# Panel D - Geographic accessibility

chart7_panel_d <- ggplot(
  chart7_hvi_summary,
  aes(
    x = hvi_score,
    y = geographic_disadvantage_pct)) +
  
  geom_line(
    color = chart7_color_geographic,
    linewidth = chart7_line_width) +
  
  geom_point(
    color = chart7_color_geographic,
    size = chart7_point_size) +
  
  geom_text(
    aes(
      label = percent(
        geographic_disadvantage_pct / 100,
        accuracy = 0.1)),
    color = chart7_color_geographic,
    size = chart7_label_size,
    fontface = "bold",
    nudge_y = chart7_geographic_label_offset,
    vjust = chart7_label_vjust) +
  
  chart7_x_scale +
  
  scale_y_continuous(
    limits = c(0, 115),
    breaks = seq(0, 100, by = 25),
    labels = label_number(suffix = "%"),
    expand = expansion(mult = 0)) +
  
  labs(
    title = "D. Limited subway accessibility",
    
    subtitle =
      "Share of tracts outside half-mile subway / SIR coverage") +
  
  chart7_theme

print(chart7_panel_c)
print(chart7_panel_d)


# 8.14. Create transportation and financial panels --------

# Panel E - Subway fare burden

chart7_fare_upper <- max(
  1,
  ceiling(
    max(
      chart7_hvi_summary$median_after_tax_fare_burden_pct) *
      1.3))

chart7_fare_label_offset <-
  chart7_fare_upper *
  chart7_relative_label_offset

chart7_panel_e <- ggplot(
  chart7_hvi_summary,
  aes(
    x = hvi_score,
    y = median_after_tax_fare_burden_pct)) +
  
  geom_line(
    color = chart7_color_fare,
    linewidth = chart7_line_width) +
  
  geom_point(
    color = chart7_color_fare,
    size = chart7_point_size) +
  
  geom_text(
    aes(
      label = percent(
        median_after_tax_fare_burden_pct / 100,
        accuracy = 0.1)),
    color = chart7_color_fare,
    size = chart7_label_size,
    fontface = "bold",
    nudge_y = chart7_fare_label_offset,
    vjust = chart7_label_vjust) +
  
  chart7_x_scale +
  
  scale_y_continuous(
    limits = c(
      0,
      chart7_fare_upper),
    
    breaks = breaks_pretty(n = 5),
    
    labels = label_number(
      suffix = "%"),
    
    expand = expansion(mult = 0)) +
  
  labs(
    title = "E. Subway fare burden",
    
    subtitle =
      "Median subway expenditure as a share of net earnings") +
  
  chart7_theme

# Prepare financial deficit comparison

chart7_financial_plot_data <- chart7_hvi_summary %>%
  select(
    hvi_score,
    hvi_group,
    solo_deficit_pct,
    shared_deficit_pct) %>%
  pivot_longer(
    cols = c(
      solo_deficit_pct,
      shared_deficit_pct),
    names_to = "housing_scenario",
    values_to = "deficit_pct") %>%
  mutate(
    housing_scenario = recode(
      housing_scenario,
      solo_deficit_pct = "Solo housing",
      shared_deficit_pct = "Shared housing"),
    
    housing_scenario = factor(
      housing_scenario,
      levels = c(
        "Solo housing",
        "Shared housing")),
    
    deficit_label = percent(
      deficit_pct / 100,
      accuracy = 0.1),
    
    label_position =
      deficit_pct +
      chart7_financial_label_offset)

# Validate financial deficit comparison

stopifnot(
  nrow(chart7_financial_plot_data) == 10,
  
  all(between(
    chart7_financial_plot_data$deficit_pct,
    0, 100)),
  
  all(
    chart7_financial_plot_data$label_position >
      chart7_financial_plot_data$deficit_pct))

# Panel F - Modeled budget deficits

chart7_panel_f <- ggplot(
  chart7_financial_plot_data,
  aes(
    x = hvi_score,
    y = deficit_pct,
    color = housing_scenario,
    group = housing_scenario)) +
  
  geom_line(
    linewidth = chart7_line_width) +
  
  geom_point(
    size = chart7_point_size) +
  
  geom_text(
    aes(
      y = label_position,
      label = deficit_label),
    size = chart7_label_size,
    fontface = "bold",
    vjust = chart7_label_vjust,
    show.legend = FALSE) +
  
  chart7_x_scale +
  
  scale_y_continuous(
    limits = c(0, 115),
    breaks = seq(0, 100, by = 25),
    labels = label_number(suffix = "%"),
    expand = expansion(mult = 0)) +
  
  scale_color_manual(
    values = c(
      "Solo housing" = chart7_color_solo,
      "Shared housing" = chart7_color_shared)) +
  
  labs(
    title = "F. Modeled budget deficits",
    
    subtitle =
      "Share of tracts with negative monthly budget balances",
    
    color = NULL) +
  
  chart7_theme +
  
  theme(
    legend.position = "bottom",
    
    legend.margin = margin(t = 8),
    
    legend.spacing.x = grid::unit(
      0.4, "cm"))

print(chart7_panel_e)
print(chart7_panel_f)


# 8.15. Assemble final publication chart --------

chart7_title <-
  "When heat vulnerability meets urban disadvantage"

chart7_subtitle <- paste0(
  "Environmental exposure, economic conditions, subway accessibility ",
  "and financial resilience\n",
  "across five heat vulnerability categories in New York City")

chart7_sample_text <- paste0(
  "Common analytical sample: ",
  comma(chart7_sample_size),
  " census tracts | Population represented: ",
  comma(chart7_sample_population))

chart7_caption <- paste0(
  chart7_sample_text,
  "\n",
  chart7_sample_labels,
  "\n\n",
  
  "Notes: Temperature observations represent September 2, 2023, ",
  "rather than long-term summer averages or official HVI thresholds.\n",
  
  "Panels A and B show unweighted means of tract mean temperatures. ",
  "Vertical ranges show the middle 50% of tract values.\n",
  
  "Panel C shows the median of tract median personal earnings. ",
  "Income is already a component of HVI.\n",
  
  "Panel D uses half-mile straight-line proximity to subway and ",
  "Staten Island Railway entrances.\n",
  
  "Panel E uses modeled subway expenditure relative to monthly net earnings. ",
  "Panel F shows modeled tract-level deficits, not observed household deficits.\n",
  
  "Sources: ACS 2020-2024 five-year estimates; NYC DOHMH Heat Vulnerability Index; ",
  "NYC urban heat raster data; MTA; author's calculations.")

# Define final chart layout

chart7_layout <- "
AA
BC
DE
FG
"

chart7 <- wrap_plots(
  A = chart7_hvi_header,
  B = chart7_panel_a,
  C = chart7_panel_b,
  D = chart7_panel_c,
  E = chart7_panel_d,
  F = chart7_panel_e,
  G = chart7_panel_f,
  
  design = chart7_layout,
  
  heights = c(
    0.85,
    2.3,
    2.3,
    2.5)) +
  
  plot_annotation(
    title = chart7_title,
    subtitle = chart7_subtitle,
    caption = chart7_caption,
    
    theme = theme(
      plot.title = element_text(
        size = 28,
        face = "bold",
        color = "#222222",
        margin = margin(b = 10)),
      
      plot.subtitle = element_text(
        size = 14,
        color = "#555555",
        lineheight = 1.3,
        margin = margin(b = 20)),
      
      plot.caption = element_text(
        size = 10.5,
        color = "#555555",
        hjust = 0,
        lineheight = 1.35,
        margin = margin(t = 20)),
      
      plot.background = element_rect(
        fill = "white",
        color = NA),
      
      plot.margin = margin(
        30, 30, 30, 30)))

print(chart7)


# 8.16. Create supplementary temperature distribution --------

chart7_temperature_distribution <- chart7_environmental_sample %>%
  select(
    geoid,
    hvi_score,
    hvi_group,
    tract_surface_temp_mean_f,
    tract_air_temp_mean_f) %>%
  pivot_longer(
    cols = c(
      tract_surface_temp_mean_f,
      tract_air_temp_mean_f),
    names_to = "temperature_type",
    values_to = "temperature_f") %>%
  mutate(
    temperature_type = recode(
      temperature_type,
      tract_surface_temp_mean_f = "Surface temperature",
      tract_air_temp_mean_f = "Air temperature"),
    
    temperature_type = factor(
      temperature_type,
      levels = c(
        "Surface temperature",
        "Air temperature")))

stopifnot(
  nrow(chart7_temperature_distribution) == 2287 * 2,
  
  all(is.finite(
    chart7_temperature_distribution$temperature_f)))

# Create supplementary temperature boxplots

chart7_temperature_boxplot <- ggplot(
  chart7_temperature_distribution,
  aes(
    x = factor(hvi_score),
    y = temperature_f,
    fill = factor(hvi_score))) +
  
  geom_boxplot(
    width = 0.65,
    linewidth = 0.5,
    outlier.size = 1.1,
    outlier.alpha = 0.35) +
  
  facet_wrap(
    ~ temperature_type,
    nrow = 1,
    scales = "fixed") +
  
  scale_fill_manual(
    values = setNames(
      chart7_hvi_lookup$hvi_color,
      chart7_hvi_lookup$hvi_score)) +
  
  scale_x_discrete(
    labels = chart7_axis_labels) +
  
  scale_y_continuous(
    labels = label_number(suffix = "°F"),
    breaks = breaks_pretty(n = 7)) +
  
  labs(
    title =
      "Observed temperatures across heat vulnerability levels",
    
    subtitle =
      "Distribution of census tract mean temperatures on September 2, 2023",
    
    caption = paste0(
      "Sample: ",
      comma(nrow(chart7_environmental_sample)),
      " census tracts with reliable HVI assignments and temperature measurements.\n",
      
      "Boxes show the middle 50% of tract values; center lines show medians. ",
      "Whiskers extend to observations within 1.5 times the interquartile range.\n",
      
      "Observed temperatures do not define the official HVI categories.\n",
      
      "Sources: NYC DOHMH Heat Vulnerability Index; NYC urban heat raster data; ",
      "author's calculations.")) +
  
  chart7_theme +
  
  theme(
    plot.title = element_text(
      size = 21,
      face = "bold"),
    
    plot.subtitle = element_text(
      size = 12),
    
    strip.text = element_text(
      size = 14,
      face = "bold",
      margin = margin(b = 10)),
    
    panel.spacing = grid::unit(
      1.5, "cm"),
    
    legend.position = "none",
    
    plot.caption = element_text(
      size = 9.5,
      color = "#555555",
      hjust = 0,
      lineheight = 1.25,
      margin = margin(t = 15)),
    
    plot.caption.position = "plot",
    
    plot.margin = margin(
      25, 25, 25, 25))

print(chart7_temperature_boxplot)


# 8.17. Export final charts and supporting datasets --------

# Confirm output directories

dir.create(
  "charts/final",
  recursive = TRUE,
  showWarnings = FALSE)

dir.create(
  "documentation",
  recursive = TRUE,
  showWarnings = FALSE)

# Restore chart export function if required

if (!exists("save_final_chart", mode = "function")) {
  
  save_final_chart <- function(
    plot,
    filename,
    width = 11,
    height = 8) {
    
    ggsave(
      filename = file.path(
        "charts/final",
        filename),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      dpi = 300,
      bg = "white")
  }
}

# Export publication charts

save_final_chart(
  plot = chart7,
  filename = "07_cumulative_urban_disadvantage_hvi.png",
  width = 16,
  height = 17)

save_final_chart(
  plot = chart7_temperature_boxplot,
  filename = "07a_temperature_distribution_by_hvi.png",
  width = 13,
  height = 7.5)

save_final_chart(
  plot = chart7_hvi_header,
  filename = "07b_hvi_classification_guide.png",
  width = 12,
  height = 3)

# Export analytical summaries

write_csv(
  chart7_hvi_summary,
  "data_processed/nyc_final_chart07_hvi_summary.csv",
  na = "")

write_csv(
  chart7_plot_data,
  "data_processed/nyc_final_chart07_plot_data.csv",
  na = "")

write_csv(
  chart7_environmental_summary,
  "data_processed/nyc_final_chart07_environmental_summary.csv",
  na = "")

write_csv(
  chart7_endpoint_comparison,
  "data_processed/nyc_final_chart07_hvi_comparison.csv",
  na = "")

write_csv(
  chart7_indicator_extremes,
  "data_processed/nyc_final_chart07_indicator_extremes.csv",
  na = "")

write_csv(
  chart7_financial_plot_data,
  "data_processed/nyc_final_chart07_financial_comparison.csv",
  na = "")

write_csv(
  chart7_temperature_distribution,
  "data_processed/nyc_final_chart07_temperature_distribution.csv",
  na = "")

# Export analytical samples

write_csv(
  chart7_data,
  "data_processed/nyc_final_chart07_analytical_sample.csv",
  na = "")

write_csv(
  chart7_environmental_sample %>%
    select(
      geoid,
      population,
      hvi_score,
      hvi_group,
      tract_surface_temp_mean_f,
      tract_air_temp_mean_f,
      surface_air_temp_difference_f,
      surface_temp_coverage_reliable,
      air_temp_coverage_reliable,
      environmental_observation_date),
  "data_processed/nyc_final_chart07_environmental_sample.csv",
  na = "")

# Export indicator definitions

write_csv(
  chart7_hvi_lookup,
  "documentation/chart07_hvi_classification.csv",
  na = "")

write_csv(
  chart7_hvi_components,
  "documentation/chart07_hvi_components.csv",
  na = "")

write_csv(
  chart7_indicator_lookup,
  "documentation/chart07_indicator_definitions.csv",
  na = "")

# Export validation documentation

write_csv(
  chart7_geographic_validation,
  "documentation/chart07_geographic_validation.csv",
  na = "")

write_csv(
  chart7_environmental_validation,
  "documentation/chart07_environmental_validation.csv",
  na = "")

write_csv(
  chart7_coverage_summary,
  "documentation/chart07_coverage_validation.csv",
  na = "")

write_csv(
  chart7_environmental_sample_comparison,
  "documentation/chart07_environmental_sample_comparison.csv",
  na = "")


# 8.18. Document Chart 7 methodology --------

chart7_methodology <- c(
  "# Chart 7 - Cumulative Urban Disadvantage Across HVI Levels",
  "",
  "## Purpose",
  "",
  "Compare environmental exposure, economic conditions, geographic accessibility, transportation affordability and financial resilience across five NYC Heat Vulnerability Index categories.",
  "",
  "## Source datasets",
  "",
  "- data_processed/nyc_tract_final_indicators.csv",
  "- data_processed/nyc_tract_validated_environmental_indicators.csv",
  "",
  "## Heat Vulnerability Index",
  "",
  "The HVI combines surface temperature, vegetation, air conditioning access, income and racial inequities.",
  "",
  "- HVI 1: Lowest relative heat vulnerability.",
  "- HVI 2: Low relative heat vulnerability.",
  "- HVI 3: Moderate relative heat vulnerability.",
  "- HVI 4: High relative heat vulnerability.",
  "- HVI 5: Highest relative heat vulnerability.",
  "",
  "HVI categories represent relative vulnerability and are not fixed temperature thresholds.",
  "",
  "## Analytical sample",
  "",
  paste0(
    "- Original census tract universe: ",
    comma(nrow(chart7_integrated)),
    " tracts."),
  
  paste0(
    "- Environmental-only sample: ",
    comma(nrow(chart7_environmental_sample)),
    " tracts."),
  
  paste0(
    "- Common analytical sample: ",
    comma(chart7_sample_size),
    " tracts."),
  
  paste0(
    "- Population represented by the common sample: ",
    comma(chart7_sample_population),
    "."),
  "",
  "The common analytical sample requires reliable HVI assignments, affordability eligibility, reliable temperature measurements and complete finite analytical variables.",
  "",
  "All six main panels use the same analytical sample. The supplementary temperature distribution uses all reliably assigned HVI tracts with reliable environmental observations.",
  "",
  "## Environmental measurements",
  "",
  "- Observation date: September 2, 2023.",
  "- Temperature units: Fahrenheit, as recorded in the validated environmental dataset.",
  "- Surface and air temperature indicators were previously extracted and validated in 08_supplementary_data_integration.R.",
  "- All 2,325 census tracts have reliable surface and air temperature observations.",
  "",
  "Temperature observations represent a single observation date and do not reproduce the official HVI calculation.",
  "",
  "## HVI geographic assignment",
  "",
  "HVI classifications were assigned from ZCTAs to census tracts using the largest geographic overlap. Reliable assignments require at least 50 percent tract area overlap.",
  "",
  "## Indicator aggregation",
  "",
  "- Surface temperature: unweighted mean of census tract mean surface temperatures.",
  "- Air temperature: unweighted mean of census tract mean air temperatures.",
  "- Temperature ranges: 25th to 75th percentiles of tract mean temperatures.",
  "- Annual personal earnings: median of census tract median annual earnings.",
  "- Geographic disadvantage: percentage of tracts outside original half-mile subway and SIR proximity coverage.",
  "- Subway fare burden: median modeled subway expenditure as a percentage of monthly net earnings.",
  "- Financial deficits: percentage of tracts with negative modeled monthly balances under solo and shared housing scenarios.",
  "",
  "## Visualization methodology",
  "",
  "- Six panels present indicators in their original measurement units.",
  "- HVI categories are displayed in ascending order from 1 to 5.",
  "- Surface and air temperature panels use identical vertical scales.",
  "- Temperature ranges represent the middle 50 percent of tract mean temperatures, not confidence intervals.",
  "- Numerical labels use geom_text without background boxes.",
  "- Numerical labels retain the corresponding series colors.",
  "- All numerical labels use bottom-aligned vertical justification.",
  "- Temperature labels are positioned one degree Fahrenheit above the upper quartile or mean, whichever is greater.",
  "- Earnings and fare burden labels are offset by seven percent of their respective vertical axis ranges.",
  "- Geographic accessibility and financial deficit labels are offset by eight percentage points.",
  "- Financial deficit labels are positioned above their respective series to avoid overlap with the horizontal axis.",
  "- Label positions are graphical adjustments and do not modify analytical values.",
  "- The final publication chart is exported at 16 by 17 inches and 300 DPI.",
  "",
  "## Supplementary indicators",
  "",
  "Housing burden, median rent, monthly residual income and surface-air temperature differences are retained in the supporting datasets.",
  "",
  "## Excluded environmental indicators",
  "",
  "- Air heat index: physical interpretation requires further verification.",
  "- Tree canopy: raw raster available, but validated tract-level coverage has not been confirmed.",
  "- Cool roof coverage: raw raster available, but validated tract-level coverage has not been confirmed.",
  "- NTA environmental attributes: withheld because of geographic attribution concerns identified in Script 08.",
  "",
  "## Limitations",
  "",
  "- Temperature observations represent one date rather than long-term summer conditions.",
  "- HVI categories are ordinal classifications. Connecting lines are visual guides rather than continuous vulnerability measurements.",
  "- Income is already an HVI component; earnings comparisons provide socioeconomic context rather than independent validation.",
  "- Census tract statistics are unweighted unless otherwise stated.",
  "- Population totals describe geographic sample coverage and are not analytical weights.",
  "- Geographic accessibility uses straight-line proximity rather than pedestrian network distance.",
  "- Financial deficits represent modeled tract-level outcomes rather than observed individual or household financial hardship.",
  "- Group-level comparisons do not establish causation or demonstrate simultaneous disadvantage within every census tract.",
  "",
  "## Reproducibility",
  "",
  "All results are generated from previously validated datasets using Section 8 of scripts/10_final_visualization.R. No additional raster extraction or data acquisition is required.")

writeLines(
  chart7_methodology,
  "documentation/chart07_hvi_methodology.md")


# 8.19. Validate exported files --------

chart7_export_files <- c(
  "charts/final/07_cumulative_urban_disadvantage_hvi.png",
  "charts/final/07a_temperature_distribution_by_hvi.png",
  "charts/final/07b_hvi_classification_guide.png",
  "data_processed/nyc_final_chart07_hvi_summary.csv",
  "data_processed/nyc_final_chart07_plot_data.csv",
  "data_processed/nyc_final_chart07_environmental_summary.csv",
  "data_processed/nyc_final_chart07_hvi_comparison.csv",
  "data_processed/nyc_final_chart07_indicator_extremes.csv",
  "data_processed/nyc_final_chart07_financial_comparison.csv",
  "data_processed/nyc_final_chart07_temperature_distribution.csv",
  "data_processed/nyc_final_chart07_analytical_sample.csv",
  "data_processed/nyc_final_chart07_environmental_sample.csv",
  "documentation/chart07_hvi_classification.csv",
  "documentation/chart07_hvi_components.csv",
  "documentation/chart07_indicator_definitions.csv",
  "documentation/chart07_geographic_validation.csv",
  "documentation/chart07_environmental_validation.csv",
  "documentation/chart07_coverage_validation.csv",
  "documentation/chart07_environmental_sample_comparison.csv",
  "documentation/chart07_hvi_methodology.md")

chart7_export_validation <- tibble(
  file_path = chart7_export_files,
  
  exists = file.exists(
    chart7_export_files),
  
  file_size_kb = round(
    file.size(chart7_export_files) / 1024,
    2))

chart7_export_validation %>%
  print(n = Inf, width = Inf)

stopifnot(
  all(chart7_export_validation$exists),
  all(file.size(chart7_export_files) > 0))

# Reimport publication datasets

chart7_publication_check <- read_csv(
  "data_processed/nyc_final_chart07_plot_data.csv",
  show_col_types = FALSE)

chart7_summary_check <- read_csv(
  "data_processed/nyc_final_chart07_hvi_summary.csv",
  show_col_types = FALSE)

# Validate exported analytical values

stopifnot(
  nrow(chart7_publication_check) == 35,
  
  nrow(chart7_summary_check) == 5,
  
  isTRUE(all.equal(
    chart7_publication_check$value,
    chart7_plot_data$value,
    tolerance = 0.000001)),
  
  isTRUE(all.equal(
    chart7_summary_check$mean_surface_temp_f,
    chart7_hvi_summary$mean_surface_temp_f,
    tolerance = 0.000001)),
  
  isTRUE(all.equal(
    chart7_summary_check$mean_air_temp_f,
    chart7_hvi_summary$mean_air_temp_f,
    tolerance = 0.000001)))

# Validate corrected graphical label positions

stopifnot(
  chart7_label_vjust == 0,
  
  all(
    chart7_temperature_plot_data$surface_label_position >
      chart7_temperature_plot_data$surface_temp_q75_f),
  
  all(
    chart7_temperature_plot_data$air_label_position >
      chart7_temperature_plot_data$air_temp_q75_f),
  
  all(
    chart7_temperature_plot_data$surface_label_position <
      chart7_temperature_upper),
  
  all(
    chart7_temperature_plot_data$air_label_position <
      chart7_temperature_upper),
  
  all(
    chart7_hvi_summary$median_annual_earnings +
      chart7_earnings_label_offset <
      chart7_earnings_upper),
  
  all(
    chart7_hvi_summary$geographic_disadvantage_pct +
      chart7_geographic_label_offset < 115),
  
  all(
    chart7_hvi_summary$median_after_tax_fare_burden_pct +
      chart7_fare_label_offset <
      chart7_fare_upper),
  
  all(
    chart7_financial_plot_data$label_position >
      chart7_financial_plot_data$deficit_pct),
  
  all(
    chart7_financial_plot_data$label_position < 115))

# Export validation documentation

write_csv(
  chart7_export_validation,
  "documentation/chart07_export_validation.csv",
  na = "")


# 8.20. Review final analytical findings --------

# Review sample coverage

chart7_coverage_summary %>%
  print(n = Inf, width = Inf)

# Review environmental conditions across HVI categories

chart7_environmental_summary %>%
  select(
    hvi_score,
    hvi_group,
    census_tracts,
    mean_surface_temp_f,
    mean_surface_temp_c,
    mean_air_temp_f,
    mean_air_temp_c,
    mean_surface_air_difference_f) %>%
  print(n = Inf, width = Inf)

# Review cumulative disadvantage indicators

chart7_hvi_summary %>%
  select(
    hvi_score,
    hvi_group,
    census_tracts,
    population,
    mean_surface_temp_f,
    mean_air_temp_f,
    median_annual_earnings,
    median_solo_housing_burden_pct,
    geographic_disadvantage_pct,
    median_after_tax_fare_burden_pct,
    solo_deficit_pct,
    shared_deficit_pct,
    median_monthly_balance_solo,
    median_monthly_balance_shared) %>%
  print(n = Inf, width = Inf)

# Review HVI 1 and HVI 5 comparison

chart7_endpoint_comparison %>%
  select(
    indicator_label,
    hvi_1,
    hvi_5,
    absolute_difference,
    difference_unit,
    comparison_direction) %>%
  print(n = Inf, width = Inf)

# Review environmental sample sensitivity

chart7_environmental_sample_comparison %>%
  print(n = Inf, width = Inf)

# Review individual HVI profiles

for (i in 1:5) {
  
  chart7_current_hvi <- chart7_hvi_summary %>%
    filter(hvi_score == i)
  
  cat(
    "\nHVI ",
    i,
    " - ",
    as.character(chart7_current_hvi$hvi_group),
    " relative vulnerability\n",
    sep = "")
  
  cat(
    "Census tracts: ",
    comma(chart7_current_hvi$census_tracts),
    "\n",
    sep = "")
  
  cat(
    "Population: ",
    comma(chart7_current_hvi$population),
    "\n",
    sep = "")
  
  cat(
    "Mean surface temperature: ",
    number(
      chart7_current_hvi$mean_surface_temp_f,
      accuracy = 0.1),
    " F / ",
    number(
      chart7_current_hvi$mean_surface_temp_c,
      accuracy = 0.1),
    " C\n",
    sep = "")
  
  cat(
    "Mean air temperature: ",
    number(
      chart7_current_hvi$mean_air_temp_f,
      accuracy = 0.1),
    " F / ",
    number(
      chart7_current_hvi$mean_air_temp_c,
      accuracy = 0.1),
    " C\n",
    sep = "")
  
  cat(
    "Median annual personal earnings: ",
    dollar(
      chart7_current_hvi$median_annual_earnings,
      accuracy = 1),
    "\n",
    sep = "")
  
  cat(
    "Median solo housing burden: ",
    percent(
      chart7_current_hvi$median_solo_housing_burden_pct / 100,
      accuracy = 0.1),
    "\n",
    sep = "")
  
  cat(
    "Outside subway / SIR coverage: ",
    percent(
      chart7_current_hvi$geographic_disadvantage_pct / 100,
      accuracy = 0.1),
    "\n",
    sep = "")
  
  cat(
    "Median subway fare burden: ",
    percent(
      chart7_current_hvi$median_after_tax_fare_burden_pct / 100,
      accuracy = 0.1),
    "\n",
    sep = "")
  
  cat(
    "Solo housing deficits: ",
    percent(
      chart7_current_hvi$solo_deficit_pct / 100,
      accuracy = 0.1),
    "\n",
    sep = "")
  
  cat(
    "Shared housing deficits: ",
    percent(
      chart7_current_hvi$shared_deficit_pct / 100,
      accuracy = 0.1),
    "\n",
    sep = "")
  
  cat(
    "Median monthly balance - solo housing: ",
    dollar(
      chart7_current_hvi$median_monthly_balance_solo,
      accuracy = 1),
    "\n",
    sep = "")
  
  cat(
    "Median monthly balance - shared housing: ",
    dollar(
      chart7_current_hvi$median_monthly_balance_shared,
      accuracy = 1),
    "\n",
    sep = "")
}

# Confirm final chart exports

chart7_export_validation %>%
  print(n = Inf, width = Inf)

cat(
  "\nFinal analytical sample: ",
  comma(chart7_sample_size),
  " census tracts\n",
  sep = "")

cat(
  "Population represented: ",
  comma(chart7_sample_population),
  "\n",
  sep = "")

message(
  "Chart 7 - Cumulative urban disadvantage across HVI levels completed.")

browseURL(normalizePath(
  "charts/final/07_cumulative_urban_disadvantage_hvi.png"))



# ============================================================
# SECTION 9 - FULL PRECISION CORRECTION
# ============================================================

# 1. Locate existing visualization script ---------------------

chart8_script_path <-
  "scripts/10_final_visualization.R"

stopifnot(
  file.exists(chart8_script_path)
)

chart8_script_original <- readLines(
  chart8_script_path,
  warn = FALSE,
  encoding = "UTF-8"
)


# 2. Locate Section 9.8 and Section 9.9 -----------------------

chart8_start <- grep(
  "^# 9\\.8\\. Prepare transportation indicators",
  chart8_script_original
)

chart8_end <- grep(
  "^# 9\\.9\\. Prepare environmental indicators",
  chart8_script_original
)

stopifnot(
  length(chart8_start) == 1,
  length(chart8_end) == 1,
  chart8_start < chart8_end
)


# 3. Prepare corrected Section 9.8 ---------------------------

chart8_corrected_transportation <- r"{

# 9.8. Prepare transportation indicators ---------------------

# Use original full-precision analytical indicators.
# Rounded values are used only for tooltip presentation.
#
# Original network: NYC Subway and Staten Island Railway.
# Supplementary network: LIRR and Metro-North Railroad.


# 9.8.1. Prepare transportation attributes -------------------

chart8_transportation <- chart8_compact %>%
  select(
    geoid,

    nearest_rail_station,
    nearest_rail_complex,
    nearest_rail_mode_label,
    nearest_rail_routes,

    rail_proximity_category
  )


# 9.8.2. Import full-precision numerical indicators -----------

chart8_transportation_numeric_fields <- c(
  "geoid",
  "nearest_rail_entrance_miles",
  "nearest_subway_entrance_miles",
  "rail_entrances_half_mile",
  "rail_complexes_half_mile",
  "rail_coverage_pct",
  "pct_public_transit",
  "pct_subway",
  "pct_bus",
  "pct_commuter_rail",
  "pct_long_transit",
  "pct_no_vehicle"
)

stopifnot(
  all(
    chart8_transportation_numeric_fields %in%
      names(chart8_source)
  )
)

chart8_transportation_numeric <- chart8_source %>%
  select(
    all_of(
      chart8_transportation_numeric_fields
    )
  )

chart8_transportation <- chart8_transportation %>%
  left_join(
    chart8_transportation_numeric,
    by = "geoid",
    relationship = "one-to-one"
  ) %>%
  mutate(

    subway_sir_coverage_pct =
      rail_coverage_pct,

    subway_sir_distance_miles =
      nearest_rail_entrance_miles
  )


# 9.8.3. Integrate commuter rail indicators -------------------

chart8_transportation <- chart8_transportation %>%
  left_join(
    chart8_supplementary,
    by = "geoid",
    relationship = "one-to-one"
  )


# 9.8.4. Validate original and expanded distances -------------

chart8_transportation <- chart8_transportation %>%
  mutate(

    expected_expanded_distance = pmin(
      subway_sir_distance_miles,
      nearest_commuter_station_miles
    ),

    expanded_distance_difference =
      nearest_expanded_rail_miles -
      expected_expanded_distance
  )

chart8_distance_validation <- chart8_transportation %>%
  summarise(

    total_tracts = n(),

    unique_geoids =
      n_distinct(geoid),

    missing_original_distances =
      sum(is.na(subway_sir_distance_miles)),

    missing_commuter_distances =
      sum(is.na(nearest_commuter_station_miles)),

    missing_expanded_distances =
      sum(is.na(nearest_expanded_rail_miles)),

    negative_original_distances =
      sum(subway_sir_distance_miles < 0),

    negative_commuter_distances =
      sum(nearest_commuter_station_miles < 0),

    negative_expanded_distances =
      sum(nearest_expanded_rail_miles < 0),

    maximum_distance_difference =
      max(
        abs(expanded_distance_difference)
      ),

    distance_consistency = all(
      abs(expanded_distance_difference) < 1e-6
    ),

    no_distance_increase = all(
      nearest_expanded_rail_miles <=
        subway_sir_distance_miles + 1e-6
    )
  )

print(
  chart8_distance_validation,
  width = Inf
)

stopifnot(

  chart8_distance_validation$total_tracts == 2325,

  chart8_distance_validation$unique_geoids == 2325,

  chart8_distance_validation$missing_original_distances == 0,

  chart8_distance_validation$missing_commuter_distances == 0,

  chart8_distance_validation$missing_expanded_distances == 0,

  chart8_distance_validation$negative_original_distances == 0,

  chart8_distance_validation$negative_commuter_distances == 0,

  chart8_distance_validation$negative_expanded_distances == 0,

  chart8_distance_validation$distance_consistency,

  chart8_distance_validation$no_distance_increase
)


# 9.8.5. Calculate expanded accessibility indicators ---------

chart8_transportation <- chart8_transportation %>%
  mutate(

    distance_reduction_miles = pmax(
      subway_sir_distance_miles -
        nearest_expanded_rail_miles,
      0
    ),

    distance_reduction_pct = if_else(

      subway_sir_distance_miles > 0,

      100 * distance_reduction_miles /
        subway_sir_distance_miles,

      NA_real_
    ),

    subway_sir_within_half_mile =
      subway_sir_distance_miles <= 0.5,

    expanded_network_within_half_mile =
      nearest_expanded_rail_miles <= 0.5,

    commuter_rail_within_half_mile =
      nearest_commuter_station_miles <= 0.5,

    reconstructed_newly_covered =
      !subway_sir_within_half_mile &
      commuter_rail_within_half_mile
  )


# 9.8.6. Validate network accessibility -----------------------

chart8_accessibility_validation <-
  chart8_transportation %>%
  summarise(

    total_tracts = n(),

    original_network_covered = sum(
      subway_sir_within_half_mile
    ),

    original_network_uncovered = sum(
      !subway_sir_within_half_mile
    ),

    commuter_rail_covered = sum(
      commuter_rail_within_half_mile
    ),

    expanded_network_covered = sum(
      expanded_network_within_half_mile
    ),

    expanded_network_uncovered = sum(
      !expanded_network_within_half_mile
    ),

    newly_covered_tracts = sum(
      newly_covered_by_commuter_rail
    ),

    reconstructed_newly_covered_tracts = sum(
      reconstructed_newly_covered
    ),

    newly_covered_consistency = all(
      reconstructed_newly_covered ==
        newly_covered_by_commuter_rail
    ),

    expanded_threshold_consistency = all(
      expanded_network_within_half_mile ==
        (
          subway_sir_within_half_mile |
          commuter_rail_within_half_mile
        )
    ),

    expanded_disadvantage_consistency = all(
      expanded_geographic_disadvantage ==
        !expanded_network_within_half_mile
    ),

    coverage_percentage_valid = all(
      between(
        subway_sir_coverage_pct,
        0,
        100 + 1e-6
      ),
      na.rm = TRUE
    ),

    distance_reduction_valid = all(
      between(
        distance_reduction_pct,
        0,
        100 + 1e-6
      ),
      na.rm = TRUE
    )
  )

print(
  chart8_accessibility_validation,
  width = Inf
)

stopifnot(

  chart8_accessibility_validation$total_tracts == 2325,

  chart8_accessibility_validation$original_network_covered == 1547,

  chart8_accessibility_validation$original_network_uncovered == 778,

  chart8_accessibility_validation$commuter_rail_covered == 272,

  chart8_accessibility_validation$expanded_network_covered == 1624,

  chart8_accessibility_validation$expanded_network_uncovered == 701,

  chart8_accessibility_validation$newly_covered_tracts == 77,

  chart8_accessibility_validation$reconstructed_newly_covered_tracts == 77,

  chart8_accessibility_validation$newly_covered_consistency,

  chart8_accessibility_validation$expanded_threshold_consistency,

  chart8_accessibility_validation$expanded_disadvantage_consistency,

  chart8_accessibility_validation$coverage_percentage_valid,

  chart8_accessibility_validation$distance_reduction_valid
)


# 9.8.7. Validate Springfield Gardens case study --------------

chart8_transportation %>%
  filter(
    geoid == "36081029400"
  ) %>%
  select(
    geoid,
    nearest_rail_station,
    subway_sir_distance_miles,
    subway_sir_coverage_pct,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_station_miles,
    nearest_expanded_rail_miles,
    distance_reduction_miles,
    distance_reduction_pct,
    expanded_network_within_half_mile
  ) %>%
  print(width = Inf)


# 9.8.8. Export transportation validation --------------------

dir.create(
  "documentation",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  chart8_distance_validation,
  "documentation/chart08_distance_validation.csv"
)

write_csv(
  chart8_accessibility_validation,
  "documentation/chart08_accessibility_validation.csv"
)

message(
  "Section 9.8 completed using full-precision data."
)


}"


# 4. Replace Section 9.8 -------------------------------------

chart8_script_corrected <- c(
  
  chart8_script_original[
    seq_len(chart8_start - 1)
  ],
  
  strsplit(
    chart8_corrected_transportation,
    "\n",
    fixed = TRUE
  )[[1]],
  
  chart8_script_original[
    chart8_end:length(chart8_script_original)
  ]
)


# 5. Correct population formatting ---------------------------

chart8_script_corrected <- gsub(
  
  '{{FORMAT(population,"0,0")}}',
  
  '{{population_label}}',
  
  chart8_script_corrected,
  
  fixed = TRUE
)


# 6. Validate corrected R syntax -----------------------------

invisible(
  parse(
    text = chart8_script_corrected
  )
)

message(
  "Corrected script syntax validated."
)


# 7. Create backup of existing script ------------------------

chart8_backup_path <- paste0(
  
  "scripts/10_final_visualization_backup_",
  
  format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  ),
  
  ".R"
)

stopifnot(
  file.copy(
    chart8_script_path,
    chart8_backup_path,
    overwrite = FALSE
  )
)

message(
  "Backup created: ",
  chart8_backup_path
)


# 8. Save complete corrected visualization script ------------

writeLines(
  chart8_script_corrected,
  chart8_script_path,
  useBytes = TRUE
)

message(
  "Complete visualization script updated."
)



# ============================================================
# SECTION 9 - FULL PRECISION CORRECTION
# ============================================================

# 1. Locate existing visualization script ---------------------

chart8_script_path <-
  "scripts/10_final_visualization.R"

stopifnot(
  file.exists(chart8_script_path)
)

chart8_script_original <- readLines(
  chart8_script_path,
  warn = FALSE,
  encoding = "UTF-8"
)


# 2. Locate Section 9.8 and Section 9.9 -----------------------

chart8_start <- grep(
  "^# 9\\.8\\. Prepare transportation indicators",
  chart8_script_original
)

chart8_end <- grep(
  "^# 9\\.9\\. Prepare environmental indicators",
  chart8_script_original
)

stopifnot(
  length(chart8_start) == 1,
  length(chart8_end) == 1,
  chart8_start < chart8_end
)


# 3. Prepare corrected Section 9.8 ---------------------------

chart8_corrected_transportation <- r"{

# 9.8. Prepare transportation indicators ---------------------

# Use original full-precision analytical indicators.
# Rounded values are used only for tooltip presentation.
#
# Original network: NYC Subway and Staten Island Railway.
# Supplementary network: LIRR and Metro-North Railroad.


# 9.8.1. Prepare transportation attributes -------------------

chart8_transportation <- chart8_compact %>%
  select(
    geoid,

    nearest_rail_station,
    nearest_rail_complex,
    nearest_rail_mode_label,
    nearest_rail_routes,

    rail_proximity_category
  )


# 9.8.2. Import full-precision numerical indicators -----------

chart8_transportation_numeric_fields <- c(
  "geoid",
  "nearest_rail_entrance_miles",
  "nearest_subway_entrance_miles",
  "rail_entrances_half_mile",
  "rail_complexes_half_mile",
  "rail_coverage_pct",
  "pct_public_transit",
  "pct_subway",
  "pct_bus",
  "pct_commuter_rail",
  "pct_long_transit",
  "pct_no_vehicle"
)

stopifnot(
  all(
    chart8_transportation_numeric_fields %in%
      names(chart8_source)
  )
)

chart8_transportation_numeric <- chart8_source %>%
  select(
    all_of(
      chart8_transportation_numeric_fields
    )
  )

chart8_transportation <- chart8_transportation %>%
  left_join(
    chart8_transportation_numeric,
    by = "geoid",
    relationship = "one-to-one"
  ) %>%
  mutate(

    subway_sir_coverage_pct =
      rail_coverage_pct,

    subway_sir_distance_miles =
      nearest_rail_entrance_miles
  )


# 9.8.3. Integrate commuter rail indicators -------------------

chart8_transportation <- chart8_transportation %>%
  left_join(
    chart8_supplementary,
    by = "geoid",
    relationship = "one-to-one"
  )


# 9.8.4. Validate original and expanded distances -------------

chart8_transportation <- chart8_transportation %>%
  mutate(

    expected_expanded_distance = pmin(
      subway_sir_distance_miles,
      nearest_commuter_station_miles
    ),

    expanded_distance_difference =
      nearest_expanded_rail_miles -
      expected_expanded_distance
  )

chart8_distance_validation <- chart8_transportation %>%
  summarise(

    total_tracts = n(),

    unique_geoids =
      n_distinct(geoid),

    missing_original_distances =
      sum(is.na(subway_sir_distance_miles)),

    missing_commuter_distances =
      sum(is.na(nearest_commuter_station_miles)),

    missing_expanded_distances =
      sum(is.na(nearest_expanded_rail_miles)),

    negative_original_distances =
      sum(subway_sir_distance_miles < 0),

    negative_commuter_distances =
      sum(nearest_commuter_station_miles < 0),

    negative_expanded_distances =
      sum(nearest_expanded_rail_miles < 0),

    maximum_distance_difference =
      max(
        abs(expanded_distance_difference)
      ),

    distance_consistency = all(
      abs(expanded_distance_difference) < 1e-6
    ),

    no_distance_increase = all(
      nearest_expanded_rail_miles <=
        subway_sir_distance_miles + 1e-6
    )
  )

print(
  chart8_distance_validation,
  width = Inf
)

stopifnot(

  chart8_distance_validation$total_tracts == 2325,

  chart8_distance_validation$unique_geoids == 2325,

  chart8_distance_validation$missing_original_distances == 0,

  chart8_distance_validation$missing_commuter_distances == 0,

  chart8_distance_validation$missing_expanded_distances == 0,

  chart8_distance_validation$negative_original_distances == 0,

  chart8_distance_validation$negative_commuter_distances == 0,

  chart8_distance_validation$negative_expanded_distances == 0,

  chart8_distance_validation$distance_consistency,

  chart8_distance_validation$no_distance_increase
)


# 9.8.5. Calculate expanded accessibility indicators ---------

chart8_transportation <- chart8_transportation %>%
  mutate(

    distance_reduction_miles = pmax(
      subway_sir_distance_miles -
        nearest_expanded_rail_miles,
      0
    ),

    distance_reduction_pct = if_else(

      subway_sir_distance_miles > 0,

      100 * distance_reduction_miles /
        subway_sir_distance_miles,

      NA_real_
    ),

    subway_sir_within_half_mile =
      subway_sir_distance_miles <= 0.5,

    expanded_network_within_half_mile =
      nearest_expanded_rail_miles <= 0.5,

    commuter_rail_within_half_mile =
      nearest_commuter_station_miles <= 0.5,

    reconstructed_newly_covered =
      !subway_sir_within_half_mile &
      commuter_rail_within_half_mile
  )


# 9.8.6. Validate network accessibility -----------------------

chart8_accessibility_validation <-
  chart8_transportation %>%
  summarise(

    total_tracts = n(),

    original_network_covered = sum(
      subway_sir_within_half_mile
    ),

    original_network_uncovered = sum(
      !subway_sir_within_half_mile
    ),

    commuter_rail_covered = sum(
      commuter_rail_within_half_mile
    ),

    expanded_network_covered = sum(
      expanded_network_within_half_mile
    ),

    expanded_network_uncovered = sum(
      !expanded_network_within_half_mile
    ),

    newly_covered_tracts = sum(
      newly_covered_by_commuter_rail
    ),

    reconstructed_newly_covered_tracts = sum(
      reconstructed_newly_covered
    ),

    newly_covered_consistency = all(
      reconstructed_newly_covered ==
        newly_covered_by_commuter_rail
    ),

    expanded_threshold_consistency = all(
      expanded_network_within_half_mile ==
        (
          subway_sir_within_half_mile |
          commuter_rail_within_half_mile
        )
    ),

    expanded_disadvantage_consistency = all(
      expanded_geographic_disadvantage ==
        !expanded_network_within_half_mile
    ),

    coverage_percentage_valid = all(
      between(
        subway_sir_coverage_pct,
        0,
        100 + 1e-6
      ),
      na.rm = TRUE
    ),

    distance_reduction_valid = all(
      between(
        distance_reduction_pct,
        0,
        100 + 1e-6
      ),
      na.rm = TRUE
    )
  )

print(
  chart8_accessibility_validation,
  width = Inf
)

stopifnot(

  chart8_accessibility_validation$total_tracts == 2325,

  chart8_accessibility_validation$original_network_covered == 1547,

  chart8_accessibility_validation$original_network_uncovered == 778,

  chart8_accessibility_validation$commuter_rail_covered == 272,

  chart8_accessibility_validation$expanded_network_covered == 1624,

  chart8_accessibility_validation$expanded_network_uncovered == 701,

  chart8_accessibility_validation$newly_covered_tracts == 77,

  chart8_accessibility_validation$reconstructed_newly_covered_tracts == 77,

  chart8_accessibility_validation$newly_covered_consistency,

  chart8_accessibility_validation$expanded_threshold_consistency,

  chart8_accessibility_validation$expanded_disadvantage_consistency,

  chart8_accessibility_validation$coverage_percentage_valid,

  chart8_accessibility_validation$distance_reduction_valid
)


# 9.8.7. Validate Springfield Gardens case study --------------

chart8_transportation %>%
  filter(
    geoid == "36081029400"
  ) %>%
  select(
    geoid,
    nearest_rail_station,
    subway_sir_distance_miles,
    subway_sir_coverage_pct,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_station_miles,
    nearest_expanded_rail_miles,
    distance_reduction_miles,
    distance_reduction_pct,
    expanded_network_within_half_mile
  ) %>%
  print(width = Inf)


# 9.8.8. Export transportation validation --------------------

dir.create(
  "documentation",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  chart8_distance_validation,
  "documentation/chart08_distance_validation.csv"
)

write_csv(
  chart8_accessibility_validation,
  "documentation/chart08_accessibility_validation.csv"
)

message(
  "Section 9.8 completed using full-precision data."
)


}"


# 4. Replace Section 9.8 -------------------------------------

chart8_script_corrected <- c(
  
  chart8_script_original[
    seq_len(chart8_start - 1)
  ],
  
  strsplit(
    chart8_corrected_transportation,
    "\n",
    fixed = TRUE
  )[[1]],
  
  chart8_script_original[
    chart8_end:length(chart8_script_original)
  ]
)


# 5. Correct population formatting ---------------------------

chart8_script_corrected <- gsub(
  
  '{{FORMAT(population,"0,0")}}',
  
  '{{population_label}}',
  
  chart8_script_corrected,
  
  fixed = TRUE
)


# 6. Validate corrected R syntax -----------------------------

invisible(
  parse(
    text = chart8_script_corrected
  )
)

message(
  "Corrected script syntax validated."
)


# 7. Create backup of existing script ------------------------

chart8_backup_path <- paste0(
  
  "scripts/10_final_visualization_backup_",
  
  format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  ),
  
  ".R"
)

stopifnot(
  file.copy(
    chart8_script_path,
    chart8_backup_path,
    overwrite = FALSE
  )
)

message(
  "Backup created: ",
  chart8_backup_path
)


# 8. Save complete corrected visualization script ------------

writeLines(
  chart8_script_corrected,
  chart8_script_path,
  useBytes = TRUE
)

message(
  "Complete visualization script updated."
)

# ============================================================
# 9. CHART 8 - FINAL INTERACTIVE MAP AND DATAWRAPPER PREPARATION
# ============================================================


# 9.1. Import required packages ------------------------------

library(tidyverse)
library(sf)
library(scales)

dir.create("data_processed",
           recursive = TRUE, showWarnings = FALSE)

dir.create("documentation",
           recursive = TRUE, showWarnings = FALSE)

dir.create("charts/final",
           recursive = TRUE, showWarnings = FALSE)


# 9.2. Import required datasets ------------------------------

chart8_source <- read_csv(
  "data_processed/nyc_tract_final_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()),
  guess_max = 2325)

chart8_compact <- read_csv(
  "data_processed/nyc_datawrapper_compact.csv",
  col_types = cols(
    geoid = col_character(),
    datawrapper_id = col_character(),
    census_tract = col_character(),
    .default = col_guess()),
  guess_max = 2325)

chart8_environmental_source <- read_csv(
  "data_processed/nyc_tract_validated_environmental_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()),
  guess_max = 2325)

chart8_supplementary_source <- read_csv(
  "data_processed/nyc_tract_affordability_final.csv",
  col_types = cols(
    geoid = col_character(),
    .default = col_guess()),
  guess_max = 2325)



# 9.3. Validate source datasets ------------------------------

chart8_input_validation <- bind_rows(
  
  tibble(
    dataset = "Analytical",
    census_tracts = nrow(chart8_source),
    unique_geoids = n_distinct(chart8_source$geoid),
    missing_geoids = sum(is.na(chart8_source$geoid)),
    matching_geoids = TRUE
  ),
  
  tibble(
    dataset = "Compact",
    census_tracts = nrow(chart8_compact),
    unique_geoids = n_distinct(chart8_compact$geoid),
    missing_geoids = sum(is.na(chart8_compact$geoid)),
    matching_geoids = setequal(
      chart8_compact$geoid,
      chart8_source$geoid)
  ),
  
  tibble(
    dataset = "Environmental",
    census_tracts = nrow(chart8_environmental_source),
    unique_geoids = n_distinct(
      chart8_environmental_source$geoid),
    missing_geoids = sum(
      is.na(chart8_environmental_source$geoid)),
    matching_geoids = setequal(
      chart8_environmental_source$geoid,
      chart8_source$geoid)
  ),
  
  tibble(
    dataset = "Supplementary",
    census_tracts = nrow(chart8_supplementary_source),
    unique_geoids = n_distinct(
      chart8_supplementary_source$geoid),
    missing_geoids = sum(
      is.na(chart8_supplementary_source$geoid)),
    matching_geoids = setequal(
      chart8_supplementary_source$geoid,
      chart8_source$geoid)
  )
)

print(chart8_input_validation, width = Inf)

stopifnot(
  all(chart8_input_validation$census_tracts == 2325),
  all(chart8_input_validation$unique_geoids == 2325),
  all(chart8_input_validation$missing_geoids == 0),
  all(chart8_input_validation$matching_geoids)
)

message("All four source datasets successfully validated.")

# 9.4. Prepare geographic identifiers ------------------------

chart8_geometry <- st_read(
  "data_raw/nyc_census_tracts_2020.geojson",
  quiet = TRUE
) %>%
  select(
    geoid,
    boroname,
    ctlabel,
    ntaname
  ) %>%
  mutate(
    geoid = as.character(geoid)
  )

stopifnot(
  nrow(chart8_geometry) == 2325,
  !anyDuplicated(chart8_geometry$geoid),
  !any(st_is_empty(chart8_geometry)),
  setequal(
    chart8_geometry$geoid,
    chart8_source$geoid)
)

chart8_geographic_lookup <- chart8_geometry %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  transmute(
    datawrapper_id = str_sub(geoid, 3, 11),
    geoid,
    borough = boroname,
    census_tract = as.character(ctlabel),
    neighborhood = ntaname
  )

stopifnot(
  all(str_detect(
    chart8_geographic_lookup$geoid,
    "^[0-9]{11}$")),
  all(str_detect(
    chart8_geographic_lookup$datawrapper_id,
    "^[0-9]{9}$")),
  !anyDuplicated(
    chart8_geographic_lookup$datawrapper_id)
)


# 9.5. Validate original cumulative disadvantage scores ------

chart8_score_validation <- chart8_source %>%
  transmute(
    geoid,
    
    original_solo_score =
      cumulative_disadvantage_score,
    
    reconstructed_solo_score =
      as.numeric(environmental_disadvantage) +
      as.numeric(geographic_disadvantage) +
      as.numeric(financial_disadvantage_solo),
    
    original_shared_score =
      cumulative_disadvantage_shared,
    
    reconstructed_shared_score =
      as.numeric(environmental_disadvantage) +
      as.numeric(geographic_disadvantage) +
      as.numeric(financial_disadvantage_shared)
  )

stopifnot(
  isTRUE(all.equal(
    chart8_score_validation$original_solo_score,
    chart8_score_validation$reconstructed_solo_score,
    check.attributes = FALSE)),
  
  isTRUE(all.equal(
    chart8_score_validation$original_shared_score,
    chart8_score_validation$reconstructed_shared_score,
    check.attributes = FALSE)),
  
  all(
    is.na(chart8_score_validation$original_solo_score) |
      chart8_score_validation$original_solo_score %in% 0:3
  ),
  
  all(
    is.na(chart8_score_validation$original_shared_score) |
      chart8_score_validation$original_shared_score %in% 0:3
  )
)


# 9.6. Define map classification -----------------------------

chart8_classification <- tribble(
  ~score, ~map_category, ~map_color, ~expected_tracts,
  
  0, "0 - No identified disadvantages", "#F7F7F7", 467,
  1, "1 - One disadvantage", "#FDD49E", 761,
  2, "2 - Two disadvantages", "#FC8D59", 770,
  3, "3 - Three disadvantages", "#B30000", 156,
  NA_real_, "Insufficient data", "#BDBDBD", 171
)

chart8_category <- function(x) {
  
  case_when(
    x == 0 ~ "0 - No identified disadvantages",
    x == 1 ~ "1 - One disadvantage",
    x == 2 ~ "2 - Two disadvantages",
    x == 3 ~ "3 - Three disadvantages",
    TRUE ~ "Insufficient data"
  )
}

chart8_score_color <- function(x) {
  
  case_when(
    x == 0 ~ "#555555",
    x == 1 ~ "#9C6500",
    x == 2 ~ "#B54B20",
    x == 3 ~ "#B30000",
    TRUE ~ "#777777"
  )
}


# 9.7. Prepare analytical indicators -------------------------

chart8_analytical_indicators <- chart8_source %>%
  transmute(
    geoid,
    population,
    
    median_personal_earnings = median_earnings,
    
    monthly_after_tax_earnings =
      monthly_net_earnings,
    
    median_gross_rent,
    
    monthly_housing_solo,
    monthly_housing_shared,
    
    monthly_subway_fare,
    after_tax_fare_burden_pct,
    
    monthly_balance_solo =
      monthly_residual_after_transit_solo,
    
    monthly_balance_shared =
      monthly_residual_after_transit_shared,
    
    monthly_food,
    monthly_healthcare,
    monthly_technology,
    monthly_childcare,
    
    monthly_essential_total_solo,
    monthly_essential_total_shared,
    
    hvi_score,
    hvi_assignment_reliable,
    affordability_eligible,
    
    environmental_disadvantage,
    geographic_disadvantage,
    
    financial_disadvantage_solo,
    financial_disadvantage_shared,
    
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_category
  )


# 9.8. Prepare transportation indicators ---------------------

# 9.8.1. Import descriptive station attributes

chart8_transportation <- chart8_compact %>%
  select(
    geoid,
    nearest_rail_station,
    nearest_rail_complex,
    nearest_rail_mode_label,
    nearest_rail_routes,
    rail_proximity_category
  )


# 9.8.2. Import full-precision numerical indicators

chart8_transportation_numeric <- chart8_source %>%
  transmute(
    geoid,
    
    nearest_rail_entrance_miles,
    nearest_subway_entrance_miles,
    
    subway_sir_distance_miles =
      nearest_rail_entrance_miles,
    
    rail_entrances_half_mile,
    rail_complexes_half_mile,
    
    rail_coverage_pct,
    
    subway_sir_coverage_pct =
      rail_coverage_pct,
    
    pct_public_transit,
    pct_subway,
    pct_bus,
    pct_commuter_rail,
    pct_long_transit,
    pct_no_vehicle,
    
    nearest_rail_departures_am,
    nearest_rail_departures_midday,
    nearest_rail_departures_pm,
    
    nearest_rail_avg_frequency,
    nearest_rail_peak_frequency,
    nearest_rail_midday_reduction_pct,
    nearest_rail_avg_weekday_ridership
  )

chart8_transportation <- chart8_transportation %>%
  left_join(
    chart8_transportation_numeric,
    by = "geoid",
    relationship = "one-to-one"
  )


# 9.8.3. Prepare supplementary commuter rail indicators

chart8_supplementary <- chart8_supplementary_source %>%
  select(
    geoid,
    nearest_commuter_station,
    nearest_commuter_mode,
    nearest_commuter_station_miles,
    nearest_expanded_rail_miles,
    combined_accessibility_category,
    newly_covered_by_commuter_rail,
    expanded_geographic_disadvantage,
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_expanded_shared
  )

chart8_transportation <- chart8_transportation %>%
  left_join(
    chart8_supplementary,
    by = "geoid",
    relationship = "one-to-one"
  )


# 9.8.4. Validate full-precision rail distances

chart8_transportation <- chart8_transportation %>%
  mutate(
    
    expected_expanded_distance = pmin(
      subway_sir_distance_miles,
      nearest_commuter_station_miles
    ),
    
    expanded_distance_difference =
      nearest_expanded_rail_miles -
      expected_expanded_distance
  )

chart8_distance_validation <- chart8_transportation %>%
  summarise(
    total_tracts = n(),
    
    unique_geoids = n_distinct(geoid),
    
    missing_original_distances =
      sum(is.na(subway_sir_distance_miles)),
    
    missing_commuter_distances =
      sum(is.na(nearest_commuter_station_miles)),
    
    missing_expanded_distances =
      sum(is.na(nearest_expanded_rail_miles)),
    
    maximum_distance_difference =
      max(abs(expanded_distance_difference)),
    
    distance_consistency = all(
      abs(expanded_distance_difference) < 1e-6),
    
    no_distance_increase = all(
      nearest_expanded_rail_miles <=
        subway_sir_distance_miles + 1e-6),
    
    nonnegative_distances = all(
      subway_sir_distance_miles >= 0 &
        nearest_commuter_station_miles >= 0 &
        nearest_expanded_rail_miles >= 0)
  )

print(chart8_distance_validation, width = Inf)

stopifnot(
  chart8_distance_validation$total_tracts == 2325,
  chart8_distance_validation$unique_geoids == 2325,
  chart8_distance_validation$missing_original_distances == 0,
  chart8_distance_validation$missing_commuter_distances == 0,
  chart8_distance_validation$missing_expanded_distances == 0,
  chart8_distance_validation$distance_consistency,
  chart8_distance_validation$no_distance_increase,
  chart8_distance_validation$nonnegative_distances
)


# 9.8.5. Calculate expanded rail accessibility

chart8_transportation <- chart8_transportation %>%
  mutate(
    
    distance_reduction_miles = pmax(
      subway_sir_distance_miles -
        nearest_expanded_rail_miles,
      0),
    
    distance_reduction_pct = if_else(
      subway_sir_distance_miles > 0,
      100 * distance_reduction_miles /
        subway_sir_distance_miles,
      NA_real_),
    
    subway_sir_within_half_mile =
      subway_sir_distance_miles <= 0.5,
    
    commuter_rail_within_half_mile =
      nearest_commuter_station_miles <= 0.5,
    
    expanded_network_within_half_mile =
      nearest_expanded_rail_miles <= 0.5,
    
    reconstructed_newly_covered =
      !subway_sir_within_half_mile &
      commuter_rail_within_half_mile
  )


# 9.8.6. Validate expanded rail accessibility

chart8_accessibility_validation <- chart8_transportation %>%
  summarise(
    
    total_tracts = n(),
    
    subway_sir_covered =
      sum(subway_sir_within_half_mile),
    
    subway_sir_uncovered =
      sum(!subway_sir_within_half_mile),
    
    commuter_rail_covered =
      sum(commuter_rail_within_half_mile),
    
    expanded_network_covered =
      sum(expanded_network_within_half_mile),
    
    expanded_network_uncovered =
      sum(!expanded_network_within_half_mile),
    
    newly_covered =
      sum(newly_covered_by_commuter_rail),
    
    newly_covered_consistency = all(
      reconstructed_newly_covered ==
        newly_covered_by_commuter_rail),
    
    expanded_threshold_consistency = all(
      expanded_network_within_half_mile ==
        (
          subway_sir_within_half_mile |
            commuter_rail_within_half_mile
        )),
    
    expanded_disadvantage_consistency = all(
      expanded_geographic_disadvantage ==
        !expanded_network_within_half_mile)
  )

print(chart8_accessibility_validation, width = Inf)

stopifnot(
  chart8_accessibility_validation$total_tracts == 2325,
  chart8_accessibility_validation$subway_sir_covered == 1547,
  chart8_accessibility_validation$subway_sir_uncovered == 778,
  chart8_accessibility_validation$expanded_network_covered == 1624,
  chart8_accessibility_validation$expanded_network_uncovered == 701,
  chart8_accessibility_validation$newly_covered == 77,
  chart8_accessibility_validation$newly_covered_consistency,
  chart8_accessibility_validation$expanded_threshold_consistency,
  chart8_accessibility_validation$expanded_disadvantage_consistency,
  
  all(
    between(
      chart8_transportation$subway_sir_coverage_pct,
      0, 100 + 1e-6),
    na.rm = TRUE),
  
  all(
    between(
      chart8_transportation$distance_reduction_pct,
      0, 100 + 1e-6),
    na.rm = TRUE)
)

message("Full-precision transportation validation passed.")


# 9.9. Prepare environmental indicators ----------------------

chart8_environmental <- chart8_environmental_source %>%
  transmute(
    geoid,
    
    surface_temperature_f = if_else(
      surface_temp_coverage_reliable == TRUE,
      tract_surface_temp_mean_f,
      NA_real_),
    
    air_temperature_f = if_else(
      air_temp_coverage_reliable == TRUE,
      tract_air_temp_mean_f,
      NA_real_),
    
    surface_air_difference_f =
      surface_air_temp_difference_f,
    
    surface_temp_coverage_reliable,
    air_temp_coverage_reliable,
    
    environmental_observation_date
  )

stopifnot(
  nrow(chart8_environmental) == 2325,
  all(is.finite(
    chart8_environmental$surface_temperature_f)),
  all(is.finite(
    chart8_environmental$air_temperature_f))
)


# 9.10. Integrate final interactive map dataset ---------------

chart8_data <- chart8_geographic_lookup %>%
  left_join(
    chart8_analytical_indicators,
    by = "geoid",
    relationship = "one-to-one"
  ) %>%
  left_join(
    chart8_transportation,
    by = "geoid",
    relationship = "one-to-one"
  ) %>%
  left_join(
    chart8_environmental,
    by = "geoid",
    relationship = "one-to-one"
  ) %>%
  arrange(datawrapper_id)

stopifnot(
  nrow(chart8_data) == 2325,
  !anyDuplicated(chart8_data$geoid),
  !anyDuplicated(chart8_data$datawrapper_id),
  
  sum(is.na(
    chart8_data$cumulative_disadvantage_score)) == 171
)


# 9.11. Calculate supplementary financial indicators ---------

chart8_data <- chart8_data %>%
  mutate(
    
    solo_housing_burden_pct = if_else(
      affordability_eligible == TRUE &
        monthly_after_tax_earnings > 0,
      
      100 * monthly_housing_solo /
        monthly_after_tax_earnings,
      
      NA_real_),
    
    shared_housing_burden_pct = if_else(
      affordability_eligible == TRUE &
        monthly_after_tax_earnings > 0,
      
      100 * monthly_housing_shared /
        monthly_after_tax_earnings,
      
      NA_real_),
    
    housing_cost_savings =
      monthly_housing_solo -
      monthly_housing_shared,
    
    monthly_balance_improvement =
      monthly_balance_shared -
      monthly_balance_solo,
    
    annual_balance_improvement =
      monthly_balance_improvement * 12,
    
    map_category = chart8_category(
      cumulative_disadvantage_score),
    
    shared_map_category = chart8_category(
      cumulative_disadvantage_shared),
    
    expanded_solo_map_category = chart8_category(
      cumulative_disadvantage_expanded_solo),
    
    expanded_shared_map_category = chart8_category(
      cumulative_disadvantage_expanded_shared),
    
    map_color = chart8_classification$map_color[
      match(
        map_category,
        chart8_classification$map_category)]
  )


# 9.12. Define publication formatting functions ---------------

# All formatting occurs after analytical calculations.

chart8_text <- function(x) {
  
  if_else(
    is.na(x) | str_trim(as.character(x)) == "",
    "Not available",
    as.character(x)
  )
}

chart8_number <- function(x, accuracy = 1) {
  
  if_else(
    is.finite(x),
    number(
      x,
      accuracy = accuracy,
      big.mark = ",",
      decimal.mark = "."),
    "Not available"
  )
}

chart8_currency <- function(x) {
  
  if_else(
    is.finite(x),
    dollar(
      x,
      accuracy = 1,
      big.mark = ",",
      decimal.mark = "."),
    "Not available"
  )
}

# Preserve small positive and negative financial balances.

chart8_balance <- function(x) {
  
  case_when(
    
    !is.finite(x) ~ "Not available",
    
    x == 0 ~ "$0",
    
    abs(x) < 1 ~ paste0(
      if_else(x < 0, "-", "+"),
      dollar(
        abs(x),
        accuracy = 0.01,
        decimal.mark = ".")),
    
    TRUE ~ paste0(
      if_else(x < 0, "-", "+"),
      dollar(
        abs(x),
        accuracy = 1,
        big.mark = ",",
        decimal.mark = "."))
  )
}

chart8_percentage <- function(x) {
  
  if_else(
    is.finite(x),
    percent(
      x / 100,
      accuracy = 0.1,
      decimal.mark = "."),
    "Not available"
  )
}

chart8_distance <- function(x) {
  
  case_when(
    
    !is.finite(x) ~ "Not available",
    
    x > 0 & x < 0.005 ~ "<0.01 mi",
    
    TRUE ~ paste0(
      number(
        x,
        accuracy = 0.01,
        decimal.mark = "."),
      " mi")
  )
}

chart8_temperature <- function(x) {
  
  if_else(
    is.finite(x),
    paste0(
      number(x, accuracy = 1),
      "\u00B0F"),
    "Not available"
  )
}

chart8_yes_no <- function(x) {
  
  case_when(
    is.na(x) ~ "N/A",
    x == TRUE ~ "Yes",
    TRUE ~ "No"
  )
}

chart8_score_label <- function(x) {
  
  if_else(
    is.na(x),
    "N/A",
    paste0(x, " / 3")
  )
}

chart8_budget_status <- function(x) {
  
  case_when(
    !is.finite(x) ~ "Not available",
    x < 0 ~ "Deficit",
    x == 0 ~ "Break-even",
    TRUE ~ "Surplus"
  )
}

chart8_budget_color <- function(x) {
  
  case_when(
    !is.finite(x) ~ "#777777",
    x < 0 ~ "#B30000",
    x == 0 ~ "#555555",
    TRUE ~ "#286442"
  )
}

chart8_budget_background <- function(x) {
  
  case_when(
    !is.finite(x) ~ "#F4F4F4",
    x < 0 ~ "#FCECE8",
    x == 0 ~ "#F4F4F4",
    TRUE ~ "#EAF3EC"
  )
}

chart8_access_label <- function(x) {
  
  case_when(
    is.na(x) ~ "Not available",
    x == TRUE ~ "Within half a mile",
    TRUE ~ "Beyond half a mile"
  )
}


# 9.13. Create subway route symbols --------------------------

# Route colors follow the familiar NYC subway trunk-line
# color scheme. These are CSS-rendered route symbols.

chart8_route_colors <- c(
  
  "1" = "#EE352E",
  "2" = "#EE352E",
  "3" = "#EE352E",
  
  "4" = "#00933C",
  "5" = "#00933C",
  "6" = "#00933C",
  "6X" = "#00933C",
  
  "7" = "#B933AD",
  "7X" = "#B933AD",
  
  "A" = "#0039A6",
  "C" = "#0039A6",
  "E" = "#0039A6",
  
  "B" = "#FF6319",
  "D" = "#FF6319",
  "F" = "#FF6319",
  "FX" = "#FF6319",
  "M" = "#FF6319",
  
  "G" = "#6CBE45",
  
  "J" = "#996633",
  "Z" = "#996633",
  
  "L" = "#A7A9AC",
  
  "N" = "#FCCC0A",
  "Q" = "#FCCC0A",
  "R" = "#FCCC0A",
  "W" = "#FCCC0A",
  
  "S" = "#808183",
  "GS" = "#808183",
  "FS" = "#808183",
  "H" = "#808183",
  
  "SI" = "#0039A6",
  "SIR" = "#0039A6"
)

chart8_route_symbols <- function(routes) {
  
  if (
    is.na(routes) ||
    str_trim(routes) == ""
  ) {
    return("Not available")
  }
  
  route_vector <- str_split(
    str_to_upper(routes),
    "[[:space:],;/|]+"
  )[[1]]
  
  route_vector <- unique(
    route_vector[nzchar(route_vector)]
  )
  
  route_html <- vapply(
    
    route_vector,
    
    function(route) {
      
      if (!str_detect(route, "^[A-Z0-9]+$")) {
        return("")
      }
      
      route_color <- unname(
        chart8_route_colors[route]
      )
      
      if (is.na(route_color)) {
        route_color <- "#777777"
      }
      
      text_color <- if (
        route %in% c(
          "N", "Q", "R", "W",
          "L", "G", "B", "D", "F", "FX", "M")
      ) {
        "#111111"
      } else {
        "#FFFFFF"
      }
      
      symbol_width <- if (
        nchar(route) > 1
      ) {
        "26px"
      } else {
        "18px"
      }
      
      paste0(
        '<span style="',
        'display:inline-block;',
        'width:', symbol_width, ';',
        'height:18px;',
        'line-height:18px;',
        'border-radius:12px;',
        'background-color:', route_color, ';',
        'color:', text_color, ';',
        'font-size:11px;',
        'font-weight:bold;',
        'text-align:center;',
        'margin-right:3px;',
        'vertical-align:middle;',
        '">',
        route,
        '</span>'
      )
    },
    
    FUN.VALUE = character(1)
  )
  
  result <- paste0(route_html, collapse = "")
  
  if (result == "") {
    return("Not available")
  }
  
  result
}


# Commuter rail symbols

chart8_commuter_symbol <- function(mode) {
  
  if (is.na(mode)) {
    return("Not available")
  }
  
  if (str_detect(
    mode,
    regex("Long Island|LIRR", ignore_case = TRUE)
  )) {
    
    return(paste0(
      '<span style="',
      'background:#006983;',
      'color:#FFFFFF;',
      'padding:2px 5px;',
      'border-radius:3px;',
      'font-size:10px;',
      'font-weight:bold;',
      '">LIRR</span>'
    ))
  }
  
  if (str_detect(
    mode,
    regex("Metro.North|MNR", ignore_case = TRUE)
  )) {
    
    return(paste0(
      '<span style="',
      'background:#0039A6;',
      'color:#FFFFFF;',
      'padding:2px 5px;',
      'border-radius:3px;',
      'font-size:10px;',
      'font-weight:bold;',
      '">MNR</span>'
    ))
  }
  
  "Commuter rail"
}


# 9.14. Prepare all tooltip labels ---------------------------

chart8_data <- chart8_data %>%
  mutate(
    
    tooltip_title =
      paste("Census tract", census_tract),
    
    tooltip_location =
      paste(neighborhood, borough, sep = ", "),
    
    population_label =
      chart8_number(population),
    
    # Original cumulative disadvantage
    
    score_label = chart8_score_label(
      cumulative_disadvantage_score),
    
    shared_score_label = chart8_score_label(
      cumulative_disadvantage_shared),
    
    solo_score_color = chart8_score_color(
      cumulative_disadvantage_score),
    
    shared_score_color = chart8_score_color(
      cumulative_disadvantage_shared),
    
    # Expanded cumulative disadvantage
    
    expanded_solo_score_label = chart8_score_label(
      cumulative_disadvantage_expanded_solo),
    
    expanded_shared_score_label = chart8_score_label(
      cumulative_disadvantage_expanded_shared),
    
    environmental_disadvantage_label =
      chart8_yes_no(environmental_disadvantage),
    
    geographic_disadvantage_label =
      chart8_yes_no(geographic_disadvantage),
    
    expanded_geographic_disadvantage_label =
      chart8_yes_no(expanded_geographic_disadvantage),
    
    financial_disadvantage_solo_label =
      chart8_yes_no(financial_disadvantage_solo),
    
    financial_disadvantage_shared_label =
      chart8_yes_no(financial_disadvantage_shared),
    
    # Environmental conditions
    
    hvi_label = case_when(
      
      is.na(hvi_score) |
        is.na(hvi_assignment_reliable) |
        !hvi_assignment_reliable ~ "Not available",
      
      hvi_score == 1 ~ "1 - Lowest",
      hvi_score == 2 ~ "2 - Low",
      hvi_score == 3 ~ "3 - Moderate",
      hvi_score == 4 ~ "4 - High",
      hvi_score == 5 ~ "5 - Highest",
      
      TRUE ~ "Not available"
    ),
    
    surface_temperature_label =
      chart8_temperature(surface_temperature_f),
    
    air_temperature_label =
      chart8_temperature(air_temperature_f),
    
    # Original rail network
    
    nearest_station_label =
      chart8_text(nearest_rail_station),
    
    nearest_routes_label =
      chart8_text(nearest_rail_routes),
    
    route_symbols_html = map_chr(
      nearest_rail_routes,
      chart8_route_symbols),
    
    nearest_distance_label =
      chart8_distance(subway_sir_distance_miles),
    
    subway_sir_coverage_label =
      chart8_percentage(subway_sir_coverage_pct),
    
    rail_accessibility_label =
      chart8_access_label(subway_sir_within_half_mile),
    
    # Commuter rail network
    
    commuter_station_label =
      chart8_text(nearest_commuter_station),
    
    commuter_mode_label =
      chart8_text(nearest_commuter_mode),
    
    commuter_symbol_html = map_chr(
      nearest_commuter_mode,
      chart8_commuter_symbol),
    
    commuter_distance_label =
      chart8_distance(nearest_commuter_station_miles),
    
    expanded_distance_label =
      chart8_distance(nearest_expanded_rail_miles),
    
    expanded_accessibility_label =
      chart8_access_label(
        expanded_network_within_half_mile),
    
    distance_reduction_label =
      chart8_percentage(distance_reduction_pct),
    
    newly_covered_label =
      chart8_yes_no(newly_covered_by_commuter_rail),
    
    # Transit dependency
    
    no_vehicle_label =
      chart8_percentage(pct_no_vehicle),
    
    public_transit_label =
      chart8_percentage(pct_public_transit),
    
    subway_commuter_label =
      chart8_percentage(pct_subway),
    
    bus_commuter_label =
      chart8_percentage(pct_bus),
    
    commuter_rail_share_label =
      chart8_percentage(pct_commuter_rail),
    
    long_transit_label =
      chart8_percentage(pct_long_transit),
    
    # Service indicators
    
    am_departures_label =
      chart8_number(nearest_rail_departures_am),
    
    midday_departures_label =
      chart8_number(nearest_rail_departures_midday),
    
    pm_departures_label =
      chart8_number(nearest_rail_departures_pm),
    
    weekday_ridership_label =
      chart8_number(nearest_rail_avg_weekday_ridership),
    
    # Transportation affordability
    
    monthly_subway_fare_label =
      chart8_currency(monthly_subway_fare),
    
    fare_burden_label =
      chart8_percentage(after_tax_fare_burden_pct),
    
    # Economic conditions
    
    annual_earnings_label =
      chart8_currency(median_personal_earnings),
    
    monthly_net_earnings_label =
      chart8_currency(monthly_after_tax_earnings),
    
    median_rent_label =
      chart8_currency(median_gross_rent),
    
    solo_housing_burden_label =
      chart8_percentage(solo_housing_burden_pct),
    
    shared_housing_burden_label =
      chart8_percentage(shared_housing_burden_pct),
    
    solo_housing_cost_label =
      chart8_currency(monthly_housing_solo),
    
    shared_housing_cost_label =
      chart8_currency(monthly_housing_shared),
    
    housing_savings_label =
      chart8_currency(housing_cost_savings),
    
    # Monthly financial balances
    
    solo_balance_label =
      chart8_balance(monthly_balance_solo),
    
    shared_balance_label =
      chart8_balance(monthly_balance_shared),
    
    solo_budget_status =
      chart8_budget_status(monthly_balance_solo),
    
    shared_budget_status =
      chart8_budget_status(monthly_balance_shared),
    
    solo_balance_color =
      chart8_budget_color(monthly_balance_solo),
    
    shared_balance_color =
      chart8_budget_color(monthly_balance_shared),
    
    solo_balance_background =
      chart8_budget_background(monthly_balance_solo),
    
    shared_balance_background =
      chart8_budget_background(monthly_balance_shared),
    
    monthly_improvement_label =
      chart8_balance(monthly_balance_improvement),
    
    annual_improvement_label =
      chart8_balance(annual_balance_improvement)
  )


# 9.15. Prepare final Datawrapper publication dataset ---------

# Preserve datawrapper_id in Column A.
# Preserve map_category in Column I.

chart8_publication <- chart8_data %>%
  select(
    
    datawrapper_id,
    geoid,
    borough,
    census_tract,
    neighborhood,
    
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared,
    cumulative_disadvantage_category,
    
    map_category,
    shared_map_category,
    map_color,
    
    # Tooltip identification
    
    tooltip_title,
    tooltip_location,
    population_label,
    
    # Cumulative disadvantage
    
    score_label,
    shared_score_label,
    solo_score_color,
    shared_score_color,
    
    expanded_solo_score_label,
    expanded_shared_score_label,
    
    environmental_disadvantage_label,
    geographic_disadvantage_label,
    expanded_geographic_disadvantage_label,
    
    financial_disadvantage_solo_label,
    financial_disadvantage_shared_label,
    
    # Environmental conditions
    
    hvi_label,
    surface_temperature_label,
    air_temperature_label,
    environmental_observation_date,
    
    # Transportation
    
    nearest_station_label,
    nearest_rail_mode_label,
    nearest_routes_label,
    route_symbols_html,
    nearest_distance_label,
    
    subway_sir_coverage_label,
    rail_accessibility_label,
    
    commuter_station_label,
    commuter_mode_label,
    commuter_symbol_html,
    commuter_distance_label,
    
    expanded_distance_label,
    expanded_accessibility_label,
    distance_reduction_label,
    newly_covered_label,
    
    # Transit dependency
    
    no_vehicle_label,
    public_transit_label,
    subway_commuter_label,
    bus_commuter_label,
    commuter_rail_share_label,
    long_transit_label,
    
    # Service indicators
    
    am_departures_label,
    midday_departures_label,
    pm_departures_label,
    weekday_ridership_label,
    
    # Transportation affordability
    
    monthly_subway_fare_label,
    fare_burden_label,
    
    # Economic conditions
    
    annual_earnings_label,
    monthly_net_earnings_label,
    median_rent_label,
    
    solo_housing_burden_label,
    shared_housing_burden_label,
    
    solo_housing_cost_label,
    shared_housing_cost_label,
    housing_savings_label,
    
    # Financial balances
    
    solo_balance_label,
    shared_balance_label,
    
    solo_budget_status,
    shared_budget_status,
    
    solo_balance_color,
    shared_balance_color,
    
    solo_balance_background,
    shared_balance_background,
    
    monthly_improvement_label,
    annual_improvement_label,
    
    # Expanded classification
    
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_expanded_shared,
    
    expanded_solo_map_category,
    expanded_shared_map_category,
    
    # Original numerical indicators
    
    population,
    hvi_score,
    
    surface_temperature_f,
    air_temperature_f,
    
    median_personal_earnings,
    monthly_after_tax_earnings,
    median_gross_rent,
    
    monthly_housing_solo,
    monthly_housing_shared,
    
    solo_housing_burden_pct,
    shared_housing_burden_pct,
    
    monthly_subway_fare,
    after_tax_fare_burden_pct,
    
    monthly_balance_solo,
    monthly_balance_shared,
    
    monthly_balance_improvement,
    annual_balance_improvement,
    
    subway_sir_distance_miles,
    subway_sir_coverage_pct,
    
    nearest_commuter_station_miles,
    nearest_expanded_rail_miles,
    
    distance_reduction_miles,
    distance_reduction_pct,
    
    subway_sir_within_half_mile,
    commuter_rail_within_half_mile,
    expanded_network_within_half_mile,
    
    newly_covered_by_commuter_rail,
    
    rail_entrances_half_mile,
    rail_complexes_half_mile,
    
    pct_public_transit,
    pct_subway,
    pct_bus,
    pct_commuter_rail,
    pct_long_transit,
    pct_no_vehicle
  )

stopifnot(
  nrow(chart8_publication) == 2325,
  !anyDuplicated(chart8_publication$datawrapper_id),
  !anyNA(chart8_publication$map_category),
  
  names(chart8_publication)[1] ==
    "datawrapper_id",
  
  names(chart8_publication)[9] ==
    "map_category",
  
  sum(
    chart8_publication$map_category ==
      "Insufficient data"
  ) == 171
)


# 9.16. Create analytical summaries --------------------------

# 9.16.1. Citywide disadvantage summary

chart8_score_summary <- chart8_data %>%
  group_by(
    cumulative_disadvantage_score,
    map_category
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    tract_pct =
      100 * census_tracts / sum(census_tracts),
    
    population_pct =
      100 * population / sum(population)
  ) %>%
  arrange(cumulative_disadvantage_score)

print(chart8_score_summary, width = Inf)

stopifnot(
  sum(chart8_score_summary$census_tracts) == 2325,
  
  identical(
    as.integer(chart8_score_summary$census_tracts),
    as.integer(chart8_classification$expected_tracts)),
  
  abs(sum(chart8_score_summary$tract_pct) - 100) <
    1e-6
)


# 9.16.2. Individual disadvantage combinations

chart8_dimension_summary <- chart8_data %>%
  group_by(
    environmental_disadvantage,
    geographic_disadvantage,
    financial_disadvantage_solo
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    tract_pct =
      100 * census_tracts / sum(census_tracts)
  ) %>%
  arrange(desc(census_tracts))


# 9.16.3. Corrected borough summary

chart8_borough_summary <- chart8_data %>%
  group_by(
    borough,
    cumulative_disadvantage_score,
    map_category
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(borough) %>%
  mutate(
    
    borough_total_tracts =
      sum(census_tracts),
    
    borough_total_population =
      sum(population),
    
    tract_pct =
      100 * census_tracts /
      borough_total_tracts,
    
    population_pct =
      100 * population /
      borough_total_population
    
  ) %>%
  ungroup() %>%
  arrange(
    borough,
    cumulative_disadvantage_score
  )

chart8_borough_validation <- chart8_borough_summary %>%
  group_by(borough) %>%
  summarise(
    census_tracts = sum(census_tracts),
    tract_pct_total = sum(tract_pct),
    population_pct_total = sum(population_pct),
    .groups = "drop"
  )

print(chart8_borough_validation, width = Inf)

stopifnot(
  sum(chart8_borough_validation$census_tracts) == 2325,
  
  all(
    abs(
      chart8_borough_validation$tract_pct_total - 100
    ) < 1e-6),
  
  all(
    abs(
      chart8_borough_validation$population_pct_total - 100
    ) < 1e-6)
)


# 9.16.4. Solo and shared housing comparison

chart8_housing_comparison <- chart8_data %>%
  select(
    geoid,
    population,
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared
  ) %>%
  pivot_longer(
    cols = c(
      cumulative_disadvantage_score,
      cumulative_disadvantage_shared
    ),
    names_to = "housing_scenario",
    values_to = "score"
  ) %>%
  mutate(
    housing_scenario = recode(
      housing_scenario,
      
      cumulative_disadvantage_score =
        "Solo housing",
      
      cumulative_disadvantage_shared =
        "Shared housing"
    ),
    
    map_category = chart8_category(score)
  ) %>%
  group_by(
    housing_scenario,
    score,
    map_category
  ) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(housing_scenario) %>%
  mutate(
    tract_pct =
      100 * census_tracts / sum(census_tracts),
    
    population_pct =
      100 * population / sum(population)
  ) %>%
  ungroup() %>%
  arrange(housing_scenario, score)

print(chart8_housing_comparison, width = Inf)


# 9.16.5. Change in disadvantage under shared housing

chart8_housing_change <- chart8_data %>%
  mutate(
    
    score_reduction =
      cumulative_disadvantage_score -
      cumulative_disadvantage_shared,
    
    change_category = case_when(
      
      is.na(score_reduction) ~
        "Insufficient data",
      
      score_reduction > 0 ~
        "Reduced disadvantage",
      
      score_reduction == 0 ~
        "No change",
      
      TRUE ~
        "Increased disadvantage"
    )
  ) %>%
  group_by(change_category) %>%
  summarise(
    census_tracts = n(),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    tract_pct =
      100 * census_tracts / sum(census_tracts)
  )

print(chart8_housing_change, width = Inf)


# 9.16.6. Compare original and expanded rail networks

chart8_network_comparison <- chart8_data %>%
  select(
    geoid,
    population,
    subway_sir_within_half_mile,
    expanded_network_within_half_mile
  ) %>%
  pivot_longer(
    cols = c(
      subway_sir_within_half_mile,
      expanded_network_within_half_mile
    ),
    names_to = "rail_network",
    values_to = "within_half_mile"
  ) %>%
  mutate(
    rail_network = recode(
      rail_network,
      
      subway_sir_within_half_mile =
        "Subway and Staten Island Railway",
      
      expanded_network_within_half_mile =
        "Subway, SIR and commuter rail"
    )
  ) %>%
  group_by(rail_network) %>%
  summarise(
    
    total_tracts = n(),
    
    accessible_tracts =
      sum(within_half_mile),
    
    inaccessible_tracts =
      sum(!within_half_mile),
    
    accessible_tract_pct =
      100 * mean(within_half_mile),
    
    accessible_population =
      sum(
        population[within_half_mile],
        na.rm = TRUE),
    
    .groups = "drop"
  )

print(chart8_network_comparison, width = Inf)


# 9.16.7. Compare original and expanded disadvantage scores

chart8_expanded_score_summary <- chart8_data %>%
  select(
    geoid,
    population,
    
    cumulative_disadvantage_score,
    cumulative_disadvantage_shared,
    
    cumulative_disadvantage_expanded_solo,
    cumulative_disadvantage_expanded_shared
  ) %>%
  pivot_longer(
    cols = -c(geoid, population),
    names_to = "scenario",
    values_to = "score"
  ) %>%
  mutate(
    scenario = recode(
      scenario,
      
      cumulative_disadvantage_score =
        "Subway/SIR - Solo housing",
      
      cumulative_disadvantage_shared =
        "Subway/SIR - Shared housing",
      
      cumulative_disadvantage_expanded_solo =
        "Expanded rail - Solo housing",
      
      cumulative_disadvantage_expanded_shared =
        "Expanded rail - Shared housing"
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
      100 * census_tracts / sum(census_tracts)
  ) %>%
  ungroup() %>%
  arrange(scenario, score)

print(chart8_expanded_score_summary, width = Inf)


# Validate expanded scores using original financial assumptions

chart8_expanded_score_validation <- chart8_data %>%
  transmute(
    geoid,
    
    expanded_solo =
      cumulative_disadvantage_expanded_solo,
    
    expected_expanded_solo =
      as.numeric(environmental_disadvantage) +
      as.numeric(expanded_geographic_disadvantage) +
      as.numeric(financial_disadvantage_solo),
    
    expanded_shared =
      cumulative_disadvantage_expanded_shared,
    
    expected_expanded_shared =
      as.numeric(environmental_disadvantage) +
      as.numeric(expanded_geographic_disadvantage) +
      as.numeric(financial_disadvantage_shared)
  )

stopifnot(
  
  isTRUE(all.equal(
    chart8_expanded_score_validation$expanded_solo,
    chart8_expanded_score_validation$expected_expanded_solo,
    check.attributes = FALSE)),
  
  isTRUE(all.equal(
    chart8_expanded_score_validation$expanded_shared,
    chart8_expanded_score_validation$expected_expanded_shared,
    check.attributes = FALSE))
)

# 9.17. Create compact Datawrapper tooltip --------------------

chart8_tooltip_html <- r"{

<div style="font-family:Arial,sans-serif;font-size:11px;line-height:1.3;color:#252525;">

<strong style="font-size:13px;">
{{tooltip_location}}
</strong>

<div style="color:#666;font-size:10px;">
Population: {{population_label}}
</div>

<div style="background:#F4F4F4;padding:6px;margin-top:5px;border-radius:4px;">

<strong style="font-size:10px;color:#555;">
&#9672; CUMULATIVE DISADVANTAGE
</strong>

<table style="width:100%;border-collapse:collapse;margin:3px 0;">
<tr>
<td style="width:50%;">
Solo housing<br>
<strong style="font-size:20px;color:{{solo_score_color}};">
{{score_label}}
</strong>
</td>
<td style="width:50%;">
Shared housing<br>
<strong style="font-size:20px;color:{{shared_score_color}};">
{{shared_score_label}}
</strong>
</td>
</tr>
</table>

<div style="font-size:10px;">
Heat: <b>{{environmental_disadvantage_label}}</b>
&middot;
Limited access: <b>{{geographic_disadvantage_label}}</b>
</div>

<div style="font-size:10px;">
Deficit: Solo <b>{{financial_disadvantage_solo_label}}</b>
/ Shared <b>{{financial_disadvantage_shared_label}}</b>
</div>

<div style="font-size:10px;color:#666;margin-top:3px;">
Expanded rail scores:
<b>{{expanded_solo_score_label}}</b> solo /
<b>{{expanded_shared_score_label}}</b> shared
</div>

</div>


<div style="background:#F9EEEA;padding:6px;margin-top:4px;border-radius:4px;">

<strong style="font-size:10px;color:#A84230;">
&#127777;&#65039; ENVIRONMENT
</strong>

<span style="float:right;font-size:10px;">
HVI <b>{{hvi_label}}</b>
</span>

<table style="width:100%;border-collapse:collapse;margin-top:3px;">
<tr>
<td style="width:50%;">
<span style="font-size:10px;">Surface temp.</span><br>
<strong style="font-size:18px;color:#B84D3D;">
{{surface_temperature_label}}
</strong>
</td>
<td style="width:50%;">
<span style="font-size:10px;">Air temp.</span><br>
<strong style="font-size:18px;color:#0072B2;">
{{air_temperature_label}}
</strong>
</td>
</tr>
</table>

</div>


<div style="background:#EDF4F9;padding:6px;margin-top:4px;border-radius:4px;">

<strong style="font-size:10px;color:#00669D;">
&#128647; TRANSPORTATION
</strong>

<table style="width:100%;border-collapse:collapse;margin-top:4px;">
<tr>
<td>
<b>{{nearest_station_label}}</b><br>
<span style="font-size:10px;color:#555;">
{{nearest_rail_mode_label}}
</span><br>
{{route_symbols_html}}
</td>
<td style="text-align:right;white-space:nowrap;">
<strong style="font-size:15px;color:#0072B2;">
{{nearest_distance_label}}
</strong>
</td>
</tr>

<tr>
<td style="padding-top:5px;">
{{commuter_symbol_html}}
<b>{{commuter_station_label}}</b>
</td>
<td style="text-align:right;padding-top:5px;white-space:nowrap;">
<strong>{{commuter_distance_label}}</strong>
</td>
</tr>
</table>

<div style="border-top:1px solid #CCDCE8;margin:5px 0;"></div>

<table style="width:100%;border-collapse:collapse;font-size:10px;">

<tr>
<td>Subway/SIR area coverage</td>
<td style="text-align:right;">
<b>{{subway_sir_coverage_label}}</b>
</td>
</tr>

<tr>
<td>Expanded rail proximity</td>
<td style="text-align:right;">
{{expanded_accessibility_label}}
</td>
</tr>

<tr>
<td>Distance reduction</td>
<td style="text-align:right;color:#286442;">
<b>{{distance_reduction_label}}</b>
</td>
</tr>

<tr>
<td>Households without vehicles</td>
<td style="text-align:right;">
{{no_vehicle_label}}
</td>
</tr>

<tr>
<td>Public transit / Bus commuters</td>
<td style="text-align:right;">
{{public_transit_label}} / {{bus_commuter_label}}
</td>
</tr>

<tr>
<td>Long transit commutes</td>
<td style="text-align:right;">
{{long_transit_label}}
</td>
</tr>

<tr>
<td>Subway fare / Fare burden</td>
<td style="text-align:right;">
<b>{{monthly_subway_fare_label}} / {{fare_burden_label}}</b>
</td>
</tr>

</table>

</div>


<div style="background:#EEF4EF;padding:6px;margin-top:4px;border-radius:4px;">

<strong style="font-size:10px;color:#426B56;">
&#128181; ECONOMICS
</strong>

<table style="width:100%;border-collapse:collapse;font-size:10px;margin-top:3px;">

<tr>
<td>Annual personal earnings</td>
<td style="text-align:right;">
<b>{{annual_earnings_label}}</b>
</td>
</tr>

<tr>
<td>Monthly net earnings</td>
<td style="text-align:right;">
{{monthly_net_earnings_label}}
</td>
</tr>

<tr>
<td>Median gross rent</td>
<td style="text-align:right;">
{{median_rent_label}}
</td>
</tr>

<tr>
<td>Housing burden (solo / shared)</td>
<td style="text-align:right;">
<b>{{solo_housing_burden_label}} / {{shared_housing_burden_label}}</b>
</td>
</tr>

</table>

</div>


<div style="margin-top:5px;">

<strong style="font-size:10px;color:#555;">
&#127968; MONTHLY BUDGET BALANCE
</strong>

<table style="width:100%;border-spacing:3px;margin-top:2px;">

<tr>

<td style="width:50%;background:{{solo_balance_background}};padding:5px;border-radius:4px;">
<span style="font-size:10px;">Solo housing</span><br>
<strong style="font-size:19px;color:{{solo_balance_color}};">
{{solo_balance_label}}
</strong><br>
<span style="font-size:10px;color:{{solo_balance_color}};">
{{solo_budget_status}}
</span><br>
<span style="font-size:10px;color:#555;">
Rent: {{solo_housing_cost_label}}
</span>
</td>

<td style="width:50%;background:{{shared_balance_background}};padding:5px;border-radius:4px;">
<span style="font-size:10px;">Shared housing</span><br>
<strong style="font-size:19px;color:{{shared_balance_color}};">
{{shared_balance_label}}
</strong><br>
<span style="font-size:10px;color:{{shared_balance_color}};">
{{shared_budget_status}}
</span><br>
<span style="font-size:10px;color:#555;">
Rent: {{shared_housing_cost_label}}
</span>
</td>

</tr>

</table>

<table style="width:100%;border-collapse:collapse;font-size:10px;">
<tr>
<td>Improvement from sharing</td>
<td style="text-align:right;color:#286442;">
<strong>{{monthly_improvement_label}}/mo</strong>
</td>
</tr>
</table>

</div>


<div style="border-top:1px solid #DDD;margin-top:5px;padding-top:4px;font-size:9px;color:#666;">
Modeled subway-based budgets &middot; Straight-line rail distances
&middot; Heat: Sep. 2, 2023
</div>

</div>

}"


# 9.17.1. Create compatibility fallback tooltip

# Some Datawrapper configurations may sanitize HTML stored
# inside CSV fields or dynamic inline style attributes.
# Retain a text-based route fallback.

chart8_tooltip_fallback <- chart8_tooltip_html %>%
  
  str_replace_all(
    fixed("{{route_symbols_html}}"),
    "{{nearest_routes_label}}"
  ) %>%
  
  str_replace_all(
    fixed("{{commuter_symbol_html}}"),
    "{{commuter_mode_label}}"
  ) %>%
  
  str_replace_all(
    fixed("{{solo_score_color}}"),
    "#555555"
  ) %>%
  
  str_replace_all(
    fixed("{{shared_score_color}}"),
    "#555555"
  ) %>%
  
  str_replace_all(
    fixed("{{solo_balance_color}}"),
    "#333333"
  ) %>%
  
  str_replace_all(
    fixed("{{shared_balance_color}}"),
    "#333333"
  ) %>%
  
  str_replace_all(
    fixed("{{solo_balance_background}}"),
    "#F4F4F4"
  ) %>%
  
  str_replace_all(
    fixed("{{shared_balance_background}}"),
    "#F4F4F4"
  )


# 9.17.2. Validate tooltip field references

chart8_tooltip_fields <- unique(
  str_extract_all(
    chart8_tooltip_html,
    "\\{\\{[A-Za-z0-9_]+\\}\\}"
  )[[1]]
)

chart8_tooltip_fields <- str_remove_all(
  chart8_tooltip_fields,
  "[{}]"
)

chart8_tooltip_validation <- tibble(
  tooltip_field = chart8_tooltip_fields,
  
  exists_in_publication =
    chart8_tooltip_fields %in%
    names(chart8_publication)
)

print(chart8_tooltip_validation, n = Inf)

stopifnot(
  all(
    chart8_tooltip_validation$exists_in_publication
  )
)


# 9.18. Create static map preview ----------------------------

chart8_preview_geometry <- chart8_geometry %>%
  left_join(
    chart8_data %>%
      select(
        geoid,
        map_category,
        cumulative_disadvantage_score
      ),
    by = "geoid",
    relationship = "one-to-one"
  ) %>%
  mutate(
    map_category = factor(
      map_category,
      levels = chart8_classification$map_category
    )
  )

chart8_map_palette <- setNames(
  chart8_classification$map_color,
  chart8_classification$map_category
)

chart8_map_preview <- ggplot(
  chart8_preview_geometry
) +
  
  geom_sf(
    aes(fill = map_category),
    color = "#888888",
    linewidth = 0.08
  ) +
  
  scale_fill_manual(
    values = chart8_map_palette,
    drop = FALSE,
    name = NULL
  ) +
  
  coord_sf(datum = NA) +
  
  labs(
    
    title =
      "Mapping cumulative urban disadvantage in New York City",
    
    subtitle = paste0(
      "Overlapping environmental, geographic and financial ",
      "disadvantages across 2,325 census tracts"
    ),
    
    caption = paste0(
      "Each identified disadvantage contributes one point.\n",
      "Geographic disadvantage: beyond half a mile from ",
      "a subway or Staten Island Railway entrance.\n",
      "Financial disadvantage: negative modeled monthly ",
      "budget balance under solo housing.\n",
      "Gray indicates insufficient data.\n\n",
      "Sources: ACS 2020-2024; NYC DOHMH; MTA; ",
      "NYC urban heat raster data; author's calculations."
    )
  ) +
  
  theme_void() +
  
  theme(
    
    plot.title = element_text(
      size = 22,
      face = "bold",
      color = "#222222",
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#555555",
      margin = margin(b = 15)
    ),
    
    plot.caption = element_text(
      size = 9,
      color = "#555555",
      hjust = 0,
      lineheight = 1.3,
      margin = margin(t = 15)
    ),
    
    legend.position = "bottom",
    
    legend.direction = "vertical",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.margin = margin(25, 25, 25, 25)
  )

print(chart8_map_preview)


# 9.19. Prepare alternative screen reader description ---------

chart8_total_tracts <- nrow(chart8_data)

chart8_multiple_tracts <- sum(
  chart8_data$cumulative_disadvantage_score >= 2,
  na.rm = TRUE
)

chart8_multiple_population <- chart8_data %>%
  filter(cumulative_disadvantage_score >= 2) %>%
  summarise(
    population = sum(population, na.rm = TRUE)
  ) %>%
  pull(population)

chart8_all_three_solo <- sum(
  chart8_data$cumulative_disadvantage_score == 3,
  na.rm = TRUE
)

chart8_all_three_shared <- sum(
  chart8_data$cumulative_disadvantage_shared == 3,
  na.rm = TRUE
)

chart8_accessibility_description <- paste0(
  
  "Interactive choropleth map of cumulative urban ",
  "disadvantage across ",
  comma(chart8_total_tracts),
  " New York City census tracts. ",
  
  "Each tract receives a score from zero to three ",
  "based on high heat vulnerability, limited proximity ",
  "to subway or Staten Island Railway entrances, ",
  "and a negative modeled monthly budget balance ",
  "under solo housing. ",
  
  "Colors progress from off-white for zero disadvantages ",
  "to light orange for one, orange for two, and dark red ",
  "for three. Gray represents insufficient data. ",
  
  "There are 467 tracts with no identified disadvantages, ",
  "761 with one, 770 with two, 156 with three, ",
  "and 171 with insufficient data. ",
  
  comma(chart8_multiple_tracts),
  " tracts, representing ",
  percent(
    chart8_multiple_tracts / chart8_total_tracts,
    accuracy = 0.1
  ),
  
  " of all census tracts, experience multiple overlapping ",
  "disadvantages. Approximately ",
  number(
    chart8_multiple_population / 1000000,
    accuracy = 0.01
  ),
  
  " million people live in these tracts. ",
  
  "Under shared housing, the number of tracts with ",
  "all three disadvantages decreases from ",
  chart8_all_three_solo,
  " to ",
  chart8_all_three_shared,
  ". ",
  
  "Individual tract profiles provide population, ",
  "heat vulnerability, observed temperatures, ",
  "subway and commuter rail proximity, transit dependency, ",
  "earnings, housing costs and modeled financial balances. ",
  
  "Commuter rail information is supplementary and ",
  "does not change the primary map classification. ",
  
  "Distances are straight-line measurements, ",
  "not walking distances. Financial indicators represent ",
  "modeled tract-level scenarios rather than the ",
  "circumstances of every individual resident."
)


# 9.20. Document Chart 8 methodology -------------------------

chart8_methodology <- c(
  
  "# Chart 8 - Mapping Cumulative Urban Disadvantage",
  "",
  
  "## Purpose",
  "",
  
  paste(
    "Identify where environmental, geographic and",
    "financial disadvantages overlap across New York City."
  ),
  
  "",
  "## Source datasets",
  "",
  
  "- data_processed/nyc_tract_final_indicators.csv",
  "- data_processed/nyc_datawrapper_compact.csv",
  "- data_processed/nyc_tract_validated_environmental_indicators.csv",
  "- data_processed/nyc_tract_affordability_final.csv",
  "- data_raw/nyc_census_tracts_2020.geojson",
  
  "",
  "## Primary cumulative disadvantage classification",
  "",
  
  paste(
    "Each identified disadvantage contributes one point.",
    "The primary map preserves the original classification."
  ),
  
  "",
  
  "- Environmental: high heat vulnerability.",
  "- Geographic: beyond half a mile from a subway or SIR entrance.",
  "- Financial: negative modeled monthly budget balance.",
  
  "",
  
  "The primary map uses the solo-housing scenario.",
  "Missing analytical components are not treated as zero.",
  
  "",
  "## Geographic accessibility",
  "",
  
  paste(
    "Subway/SIR area coverage measures the percentage",
    "of census tract area covered by the original",
    "half-mile rail entrance buffers."
  ),
  
  "",
  
  paste(
    "Representative-point proximity is a separate",
    "indicator based on straight-line distance",
    "to the nearest eligible rail access point."
  ),
  
  "",
  
  paste(
    "The expanded network additionally includes",
    "Long Island Rail Road and Metro-North Railroad",
    "station proximity."
  ),
  
  "",
  
  paste(
    "Expanded proximity is not an expanded tract-area",
    "coverage percentage. No expanded area coverage",
    "percentage is claimed."
  ),
  
  "",
  
  paste(
    "The expanded cumulative disadvantage scores",
    "retain the original financial assumptions and",
    "replace only the geographic component."
  ),
  
  "",
  
  paste(
    "Commuter rail fares are not incorporated into",
    "the primary tooltip financial balances."
  ),
  
  "",
  "## Numerical precision",
  "",
  
  paste(
    "Analytical calculations use full-precision values",
    "from the original analytical and supplementary datasets."
  ),
  
  "",
  
  paste(
    "The compact dataset is used for descriptive",
    "station attributes rather than rounded numerical inputs."
  ),
  
  "",
  
  "Formatting occurs only after analytical validation.",
  
  "",
  "## Environmental observations",
  "",
  
  "- Observation date: September 2, 2023.",
  "- Temperature units: Fahrenheit.",
  "- HVI categories represent relative heat vulnerability.",
  "- Observed temperatures do not define HVI categories.",
  
  "",
  "## Financial modeling",
  "",
  
  paste(
    "Monthly balances represent modeled net earnings",
    "after essential expenses and standardized subway fares."
  ),
  
  "",
  
  paste(
    "Housing burden is modeled monthly housing expenditure",
    "as a percentage of monthly net earnings."
  ),
  
  "",
  
  paste(
    "The difference between shared and solo balances",
    "includes all modeled expense differences,",
    "not solely rent savings."
  ),
  
  "",
  "## Tooltip design",
  "",
  
  "- Population and currency labels use comma separators.",
  "- Temperatures are rounded to whole degrees Fahrenheit.",
  "- Percentages use one decimal place.",
  "- Rail distances use two decimal places.",
  "- Small nonzero budget balances retain cents.",
  "- Financial status is explicitly identified in text.",
  "- CSS route symbols follow NYC subway route colors.",
  "- Plain-text route labels provide a compatibility fallback.",
  
  "",
  "## Limitations",
  "",
  
  "- Straight-line distances do not represent walking routes.",
  "- Area coverage is not equivalent to population coverage.",
  "- Rail proximity does not establish service affordability.",
  "- Financial balances are modeled rather than observed.",
  "- Temperature observations represent a single date.",
  "- Tract-level indicators do not describe every resident.",
  "- Expanded scores do not account for commuter rail fares.",
  "- HTML styling must be tested in the Datawrapper editor.",
  
  "",
  "## Reproducibility",
  "",
  
  paste(
    "All Chart 8 outputs are generated by Section 9",
    "of scripts/10_final_visualization.R."
  )
)


# 9.21. Export final datasets and documentation ---------------

# Publication and analytical datasets

write_csv(
  chart8_publication,
  "data_processed/nyc_final_chart08_datawrapper.csv",
  na = ""
)

write_csv(
  chart8_data,
  "data_processed/nyc_final_chart08_analytical_data.csv",
  na = ""
)

write_csv(
  chart8_score_summary,
  "data_processed/nyc_final_chart08_score_summary.csv",
  na = ""
)

write_csv(
  chart8_dimension_summary,
  "data_processed/nyc_final_chart08_dimension_summary.csv",
  na = ""
)

write_csv(
  chart8_borough_summary,
  "data_processed/nyc_final_chart08_borough_summary.csv",
  na = ""
)

write_csv(
  chart8_housing_comparison,
  "data_processed/nyc_final_chart08_housing_comparison.csv",
  na = ""
)

write_csv(
  chart8_housing_change,
  "data_processed/nyc_final_chart08_housing_change.csv",
  na = ""
)

write_csv(
  chart8_network_comparison,
  "data_processed/nyc_final_chart08_network_comparison.csv",
  na = ""
)

write_csv(
  chart8_expanded_score_summary,
  "data_processed/nyc_final_chart08_expanded_score_summary.csv",
  na = ""
)


# Geographic and validation documentation

write_csv(
  chart8_geographic_lookup,
  "documentation/chart08_geographic_lookup.csv",
  na = ""
)

write_csv(
  chart8_classification,
  "documentation/chart08_classification.csv",
  na = ""
)

write_csv(
  chart8_input_validation,
  "documentation/chart08_input_validation.csv",
  na = ""
)

write_csv(
  chart8_score_validation,
  "documentation/chart08_score_validation.csv",
  na = ""
)

write_csv(
  chart8_expanded_score_validation,
  "documentation/chart08_expanded_score_validation.csv",
  na = ""
)

write_csv(
  chart8_distance_validation,
  "documentation/chart08_distance_validation.csv",
  na = ""
)

write_csv(
  chart8_accessibility_validation,
  "documentation/chart08_accessibility_validation.csv",
  na = ""
)

write_csv(
  chart8_borough_validation,
  "documentation/chart08_borough_validation.csv",
  na = ""
)

write_csv(
  chart8_tooltip_validation,
  "documentation/chart08_tooltip_validation.csv",
  na = ""
)


# Export HTML tooltips

writeLines(
  enc2utf8(chart8_tooltip_html),
  "documentation/chart08_datawrapper_tooltip.html",
  useBytes = TRUE
)

writeLines(
  enc2utf8(chart8_tooltip_fallback),
  "documentation/chart08_datawrapper_tooltip_fallback.html",
  useBytes = TRUE
)


# Export alternative screen reader description

writeLines(
  enc2utf8(chart8_accessibility_description),
  "documentation/chart08_screen_reader_description.txt",
  useBytes = TRUE
)


# Export methodology

writeLines(
  enc2utf8(chart8_methodology),
  "documentation/chart08_datawrapper_methodology.md",
  useBytes = TRUE
)


# Export static map preview

ggsave(
  filename =
    "charts/final/08_cumulative_disadvantage_map_preview.png",
  
  plot = chart8_map_preview,
  
  width = 12,
  height = 13,
  units = "in",
  dpi = 300,
  bg = "white"
)


# 9.22. Validate final exported files -------------------------

chart8_export_files <- c(
  
  "data_processed/nyc_final_chart08_datawrapper.csv",
  "data_processed/nyc_final_chart08_analytical_data.csv",
  "data_processed/nyc_final_chart08_score_summary.csv",
  "data_processed/nyc_final_chart08_dimension_summary.csv",
  "data_processed/nyc_final_chart08_borough_summary.csv",
  "data_processed/nyc_final_chart08_housing_comparison.csv",
  "data_processed/nyc_final_chart08_housing_change.csv",
  "data_processed/nyc_final_chart08_network_comparison.csv",
  "data_processed/nyc_final_chart08_expanded_score_summary.csv",
  
  "documentation/chart08_geographic_lookup.csv",
  "documentation/chart08_classification.csv",
  "documentation/chart08_input_validation.csv",
  "documentation/chart08_score_validation.csv",
  "documentation/chart08_expanded_score_validation.csv",
  "documentation/chart08_distance_validation.csv",
  "documentation/chart08_accessibility_validation.csv",
  "documentation/chart08_borough_validation.csv",
  "documentation/chart08_tooltip_validation.csv",
  
  "documentation/chart08_datawrapper_tooltip.html",
  "documentation/chart08_datawrapper_tooltip_fallback.html",
  "documentation/chart08_screen_reader_description.txt",
  "documentation/chart08_datawrapper_methodology.md",
  
  "charts/final/08_cumulative_disadvantage_map_preview.png"
)

chart8_export_validation <- tibble(
  file_path = chart8_export_files,
  
  exists = file.exists(chart8_export_files),
  
  file_size_kb = round(
    file.size(chart8_export_files) / 1024,
    2
  )
)

print(
  chart8_export_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(chart8_export_validation$exists),
  all(file.size(chart8_export_files) > 0)
)


# Reimport final publication dataset

chart8_publication_check <- read_csv(
  
  "data_processed/nyc_final_chart08_datawrapper.csv",
  
  col_types = cols(
    datawrapper_id = col_character(),
    geoid = col_character(),
    census_tract = col_character(),
    .default = col_guess()
  ),
  
  guess_max = 2325,
  
  show_col_types = FALSE
)

stopifnot(
  
  nrow(chart8_publication_check) == 2325,
  
  identical(
    chart8_publication_check$datawrapper_id,
    chart8_publication$datawrapper_id),
  
  identical(
    chart8_publication_check$map_category,
    chart8_publication$map_category),
  
  isTRUE(all.equal(
    chart8_publication_check$cumulative_disadvantage_score,
    chart8_publication$cumulative_disadvantage_score,
    check.attributes = FALSE)),
  
  isTRUE(all.equal(
    chart8_publication_check$subway_sir_distance_miles,
    chart8_publication$subway_sir_distance_miles)),
  
  isTRUE(all.equal(
    chart8_publication_check$nearest_expanded_rail_miles,
    chart8_publication$nearest_expanded_rail_miles)),
  
  isTRUE(all.equal(
    chart8_publication_check$monthly_balance_solo,
    chart8_publication$monthly_balance_solo)),
  
  nrow(problems(chart8_publication_check)) == 0
)

write_csv(
  chart8_export_validation,
  "documentation/chart08_export_validation.csv",
  na = ""
)


# 9.23. Compress Datawrapper publication dataset --------

library(tidyverse)


# 9.23.1. Import publication datasets --------

chart8_compressed <- read_csv(
  "data_processed/nyc_final_chart08_datawrapper_lightweight.csv",
  col_types = cols(.default = col_character()),
  show_col_types = FALSE)

chart8_full_publication <- read_csv(
  "data_processed/nyc_final_chart08_datawrapper.csv",
  col_types = cols(.default = col_character()),
  show_col_types = FALSE)


# 9.23.2. Restore missing transportation fields --------

chart8_required_commuter_fields <- c(
  "commuter_station_label",
  "commuter_mode_label",
  "commuter_distance_label",
  "subway_sir_coverage_label",
  "expanded_distance_label",
  "expanded_accessibility_label",
  "distance_reduction_label"
)

chart8_missing_fields <- setdiff(
  chart8_required_commuter_fields,
  names(chart8_compressed))

print(chart8_missing_fields)

stopifnot(
  all(chart8_missing_fields %in%
        names(chart8_full_publication)),
  !anyDuplicated(
    chart8_full_publication$datawrapper_id)
)

if (length(chart8_missing_fields) > 0) {
  
  chart8_compressed <- chart8_compressed %>%
    left_join(
      chart8_full_publication %>%
        select(
          datawrapper_id,
          all_of(chart8_missing_fields)),
      by = "datawrapper_id",
      relationship = "one-to-one")
}


# 9.23.3. Define subway route colors --------

chart8_route_colors <- c(
  "1" = "#EE352E",
  "2" = "#EE352E",
  "3" = "#EE352E",
  "4" = "#00933C",
  "5" = "#00933C",
  "6" = "#00933C",
  "7" = "#B933AD",
  "A" = "#0039A6",
  "C" = "#0039A6",
  "E" = "#0039A6",
  "B" = "#FF6319",
  "D" = "#FF6319",
  "F" = "#FF6319",
  "M" = "#FF6319",
  "G" = "#6CBE45",
  "J" = "#996633",
  "Z" = "#996633",
  "L" = "#A7A9AC",
  "N" = "#FCCC0A",
  "Q" = "#FCCC0A",
  "R" = "#FCCC0A",
  "W" = "#FCCC0A",
  "S" = "#808183",
  "SIR" = "#0039A6"
)


# 9.23.4. Define compact subway route symbols --------

chart8_compact_route_symbols <- function(routes) {
  
  if (is.na(routes) || routes == "") {
    return("Not available")
  }
  
  route_list <- str_split(
    str_to_upper(routes),
    "[[:space:],;/|]+"
  )[[1]]
  
  route_list <- unique(
    route_list[route_list != ""])
  
  if (!all(route_list %in%
           names(chart8_route_colors))) {
    return(routes)
  }
  
  symbols <- vapply(
    route_list,
    function(route) {
      
      bg <- unname(
        chart8_route_colors[route])
      
      fg <- ifelse(
        route %in% c(
          "N", "Q", "R", "W", "G", "L"),
        "#000",
        "#fff")
      
      paste0(
        '<b style="background:', bg,
        ';color:', fg,
        ';border-radius:50%;padding:2px 5px">',
        route,
        '</b>')
    },
    character(1))
  
  paste(symbols, collapse = " ")
}


# 9.23.5. Define compact commuter rail symbols --------

chart8_compact_commuter_symbol <- function(mode) {
  
  if (is.na(mode) || mode == "") {
    return("Not available")
  }
  
  if (str_detect(
    mode,
    regex("Long Island|LIRR",
          ignore_case = TRUE))) {
    
    return(
      '<b style="background:#006983;color:#fff;padding:2px 4px">LIRR</b>'
    )
  }
  
  if (str_detect(
    mode,
    regex("Metro.North|MNR",
          ignore_case = TRUE))) {
    
    return(
      '<b style="background:#0039A6;color:#fff;padding:2px 4px">MNR</b>'
    )
  }
  
  mode
}


# 9.23.6. Compress both symbol columns --------

chart8_compressed <- chart8_compressed %>%
  mutate(
    route_symbols_html = map_chr(
      nearest_routes_label,
      chart8_compact_route_symbols),
    
    commuter_symbol_html = map_chr(
      commuter_mode_label,
      chart8_compact_commuter_symbol)
  )


# 9.23.7. Validate publication fields --------

stopifnot(
  nrow(chart8_compressed) == 2325,
  
  !anyDuplicated(
    chart8_compressed$datawrapper_id),
  
  !anyNA(
    chart8_compressed$datawrapper_id),
  
  all(chart8_required_commuter_fields %in%
        names(chart8_compressed))
)

message(
  "All required transportation fields are present.")


# 9.23.8. Export compressed dataset --------

chart8_compressed_path <-
  "data_processed/nyc_final_chart08_datawrapper_compressed.csv"

write_csv(
  chart8_compressed,
  chart8_compressed_path,
  na = ""
)

chart8_compressed_bytes <-
  file.info(chart8_compressed_path)$size


# 9.23.9. Apply additional compression if necessary --------

chart8_symbol_format <- "Colored HTML symbols"

if (chart8_compressed_bytes >= 1900000) {
  
  chart8_compressed <- chart8_compressed %>%
    mutate(
      route_symbols_html = nearest_routes_label
    )
  
  chart8_symbol_format <-
    "Plain subway routes and colored commuter rail symbols"
  
  write_csv(
    chart8_compressed,
    chart8_compressed_path,
    na = ""
  )
  
  chart8_compressed_bytes <-
    file.info(chart8_compressed_path)$size
}

if (chart8_compressed_bytes >= 1900000) {
  
  chart8_compressed <- chart8_compressed %>%
    mutate(
      commuter_symbol_html = case_when(
        str_detect(
          commuter_mode_label,
          regex("Long Island|LIRR",
                ignore_case = TRUE)) ~ "LIRR",
        
        str_detect(
          commuter_mode_label,
          regex("Metro.North|MNR",
                ignore_case = TRUE)) ~ "MNR",
        
        TRUE ~ commuter_mode_label)
    )
  
  chart8_symbol_format <- "Plain text symbols"
  
  write_csv(
    chart8_compressed,
    chart8_compressed_path,
    na = ""
  )
  
  chart8_compressed_bytes <-
    file.info(chart8_compressed_path)$size
}


# 9.23.10. Validate exported dataset --------

chart8_compressed_reimport <- read_csv(
  chart8_compressed_path,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE)

chart8_original_comparison <-
  chart8_full_publication %>%
  arrange(datawrapper_id)

chart8_compressed_comparison <-
  chart8_compressed_reimport %>%
  arrange(datawrapper_id)

stopifnot(
  nrow(chart8_compressed_reimport) == 2325,
  
  nrow(problems(
    chart8_compressed_reimport)) == 0,
  
  identical(
    chart8_compressed_comparison$datawrapper_id,
    chart8_original_comparison$datawrapper_id),
  
  identical(
    chart8_compressed_comparison$
      cumulative_disadvantage_score,
    chart8_original_comparison$
      cumulative_disadvantage_score),
  
  identical(
    chart8_compressed_comparison$
      cumulative_disadvantage_shared,
    chart8_original_comparison$
      cumulative_disadvantage_shared),
  
  identical(
    chart8_compressed_comparison$map_category,
    chart8_original_comparison$map_category),
  
  all(chart8_required_commuter_fields %in%
        names(chart8_compressed_reimport))
)

# Confirm transportation values remain unchanged

for (field in chart8_required_commuter_fields) {
  
  stopifnot(
    identical(
      chart8_compressed_comparison[[field]],
      chart8_original_comparison[[field]])
  )
}


# 9.23.11. Validate tooltip variables --------

chart8_tooltip_files <- c(
  "documentation/chart08_datawrapper_tooltip.html",
  "documentation/chart08_datawrapper_tooltip_fallback.html"
)

chart8_tooltip_text <- paste(
  unlist(
    lapply(
      chart8_tooltip_files,
      readLines,
      warn = FALSE)),
  collapse = "\n")

chart8_tooltip_matches <- str_extract_all(
  chart8_tooltip_text,
  "\\{\\{\\s*[A-Za-z0-9_]+\\s*\\}\\}"
)[[1]]

chart8_required_tooltip_fields <- unique(
  str_trim(
    str_remove_all(
      chart8_tooltip_matches,
      "[{}]"))
)

chart8_missing_tooltip_fields <- setdiff(
  chart8_required_tooltip_fields,
  names(chart8_compressed_reimport))

print(chart8_missing_tooltip_fields)

stopifnot(
  length(chart8_missing_tooltip_fields) == 0
)


# 9.23.12. Validate South Richmond Hill --------

chart8_south_richmond_hill <-
  chart8_compressed_reimport %>%
  filter(
    borough == "Queens",
    census_tract == "110"
  ) %>%
  select(
    neighborhood,
    nearest_station_label,
    nearest_routes_label,
    nearest_distance_label,
    all_of(chart8_required_commuter_fields)
  )

print(
  chart8_south_richmond_hill,
  width = Inf)


# 9.23.13. Validate Springfield Gardens --------

chart8_springfield_gardens <-
  chart8_compressed_reimport %>%
  filter(
    geoid == "36081029400"
  ) %>%
  select(
    neighborhood,
    score_label,
    shared_score_label,
    nearest_station_label,
    nearest_routes_label,
    nearest_distance_label,
    all_of(chart8_required_commuter_fields),
    solo_balance_label,
    shared_balance_label
  )

print(
  chart8_springfield_gardens,
  width = Inf)


# 9.23.14. Calculate final compression results --------

chart8_original_bytes <- file.info(
  "data_processed/nyc_final_chart08_datawrapper.csv"
)$size

chart8_lightweight_bytes <- file.info(
  "data_processed/nyc_final_chart08_datawrapper_lightweight.csv"
)$size

chart8_compression_summary <- tibble(
  dataset = c(
    "Original",
    "Lightweight",
    "Compressed"),
  
  file_size_bytes = c(
    chart8_original_bytes,
    chart8_lightweight_bytes,
    chart8_compressed_bytes)
) %>%
  mutate(
    file_size_mb =
      round(file_size_bytes / 1000000, 3),
    
    reduction_pct =
      round(
        (1 - file_size_bytes /
           chart8_original_bytes) * 100,
        1),
    
    upload_ready =
      file_size_bytes < 2000000
  )

print(
  chart8_compression_summary,
  width = Inf)


# 9.23.15. Export validation documentation --------

write_csv(
  chart8_compression_summary,
  "documentation/chart08_compression_summary.csv"
)

write_csv(
  chart8_south_richmond_hill,
  "documentation/chart08_south_richmond_hill_validation.csv"
)

write_csv(
  chart8_springfield_gardens,
  "documentation/chart08_springfield_gardens_validation.csv"
)


# 9.23.16. Final publication readiness --------

cat("\n")
cat("========================================\n")
cat("CHART 8 - COMPRESSED DATAWRAPPER EXPORT\n")
cat("========================================\n")

cat(
  "Census tracts:",
  nrow(chart8_compressed_reimport),
  "\n")

cat(
  "Publication columns:",
  ncol(chart8_compressed_reimport),
  "\n")

cat(
  "Original file size:",
  round(chart8_original_bytes / 1000000, 3),
  "MB\n")

cat(
  "Compressed file size:",
  round(chart8_compressed_bytes / 1000000, 3),
  "MB\n")

cat(
  "Symbol format:",
  chart8_symbol_format,
  "\n")

cat("Original disadvantage scores preserved: YES\n")
cat("Shared housing scores preserved: YES\n")
cat("Map categories preserved: YES\n")
cat("Commuter rail indicators preserved: YES\n")
cat("Tooltip variables preserved: YES\n")
cat("All census tracts preserved: YES\n")

cat(
  "Output file:",
  chart8_compressed_path,
  "\n")

if (chart8_compressed_bytes < 2000000) {
  
  message(
    "SUCCESS: Dataset ready for Datawrapper upload.")
  
} else {
  
  stop(
    "Compressed dataset still exceeds the upload limit.")
}

cat("========================================\n")

# ============================================================
# END OF SECTION 9
# ============================================================
