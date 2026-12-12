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