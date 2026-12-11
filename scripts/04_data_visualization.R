# ============================================================
# Mind the Gap:
# A Multidimensional Analysis of Transportation Equity
# in New York City's Subway Network
#
# Author: Manfred Yuen
# Institution: NYU Wagner
# Course: URPL 1620
# Semester: Fall 2026
# Date: December 10, 2026
#
# Script: 04_data_visualization.R
#
# Purpose:
# Conduct descriptive and comparative analysis and create
# reproducible visualizations of transportation equity.
# ============================================================


# 1. Load required packages ----------------------------------

# Load packages for data manipulation and visualization.

library(tidyverse)


# 2. Verify project directory --------------------------------

# Confirm the current working directory.

getwd()

# Confirm the availability of processed datasets.

list.files("data_processed")

# Confirm that the charts folder exists.

dir.exists("charts")

# 3. Import processed datasets -------------------------------

# A. Import census tract socioeconomic indicators.

acs_indicators <- read_csv(
  "data_processed/nyc_tract_socioeconomic_indicators.csv",
  col_types = cols(geoid = col_character(),
    tract_name = col_character(),
    income_quartile = col_character(),
    income_group = col_character(),
    .default = col_double()))


# B. Import station complex indicators.

complexes_equity <- read_csv(
  "data_processed/nyc_station_complex_indicators.csv",
  col_types = cols(complex_id = col_character(),
    borough = col_character(),
    transit_mode = col_character(),
    complex_name = col_character(),
    .default = col_double()))


# C. Import scheduled service frequency in long format.

frequency_long <- read_csv(
  "data_processed/nyc_service_frequency_long.csv",
  col_types = cols(complex_id = col_character(),
    transit_mode = col_character(),
    service_period = col_character(),
    .default = col_double()))


# D. Import average weekday ridership.

ridership_indicators <- read_csv(
  "data_processed/nyc_weekday_ridership.csv",
  col_types = cols(complex_id = col_character(),
    transit_mode = col_character(),
    .default = col_double()))

# 4. Verify imported datasets --------------------------------

# A. Check the dimensions of each dataset.

dim(acs_indicators)

dim(complexes_equity)

dim(frequency_long)

dim(ridership_indicators)


# B. Inspect variable names and data types.

glimpse(acs_indicators)

glimpse(complexes_equity)

glimpse(frequency_long)

glimpse(ridership_indicators)


# C. Check for parsing problems during import.

problems(acs_indicators)

problems(complexes_equity)

problems(frequency_long)

problems(ridership_indicators)

# 5. Financial accessibility analysis ------------------------

# A. Prepare fare burden data by income quartile.

fare_burden_summary <- acs_indicators %>%
  
  # Exclude census tracts without valid income or fare data.
  filter(
    !is.na(income_quartile),
    !is.na(fare_burden_pct)
  ) %>%
  
  # Group census tracts by income quartile.
  group_by(income_quartile, income_group) %>%
  
  # Calculate socioeconomic and financial indicators.
  summarize(
    number_of_tracts = n(),
    
    # Total estimated population and households.
    total_population = sum(population),
    total_households = sum(households),
    
    # Income statistics.
    min_income = min(median_income),
    max_income = max(median_income),
    mean_income = mean(median_income),
    
    # Fare burden statistics.
    mean_fare_burden = mean(fare_burden_pct),
    median_fare_burden = median(fare_burden_pct),
    min_fare_burden = min(fare_burden_pct),
    max_fare_burden = max(fare_burden_pct),
    
    .groups = "drop"
  ) %>%
  
  # Arrange income quartiles from lowest to highest.
  arrange(income_quartile)


# B. Calculate the original income quartile thresholds.

income_thresholds <- quantile(
  acs_indicators$median_income,
  probs = c(0, 0.25, 0.50, 0.75, 1),
  na.rm = TRUE)


# C. Inspect the summarized dataset.

print(fare_burden_summary, width = Inf)

print(income_thresholds)


# D. Verify the total number of included census tracts.

sum(fare_burden_summary$number_of_tracts)


# E. Verify the total population and households represented.

sum(fare_burden_summary$total_population)

sum(fare_burden_summary$total_households)


# F. Calculate population coverage as a percentage.

population_coverage <- 
  sum(fare_burden_summary$total_population) /
  sum(acs_indicators$population) * 100

print(population_coverage)

# 6. Chart 1: Subway fare burden by income quartile ----------

# A. Prepare descriptive labels for each income quartile.

fare_burden_summary <- fare_burden_summary %>%
  mutate(
    # Define the annual median household income brackets.
    income_range = case_when(
      income_quartile == "Q1" ~ "Up to $60.6k",
      income_quartile == "Q2" ~ "$60.6k-$82.7k",
      income_quartile == "Q3" ~ "$82.7k-$108.3k",
      income_quartile == "Q4" ~ "Above $108.3k"),
    
    # Convert population counts into millions.
    population_millions = total_population / 1000000,
    
    # Combine income group, income range, tract count
    # and estimated resident population into one label.
    chart_label = paste0(income_quartile, " - ", income_group,
      "\n", income_range,
      "\n", number_of_tracts, " tracts",
      "\n", sprintf("%.2f", population_millions),
      "M residents"))

# B. Create a named vector of axis labels.

income_axis_labels <- setNames(fare_burden_summary$chart_label,
  fare_burden_summary$income_quartile)


# C. Construct the financial accessibility chart.

chart_fare_burden <- ggplot(
  data = fare_burden_summary,
  aes(x = income_quartile,
    y = mean_fare_burden,
    fill = income_quartile)
) +
  
  # Create bars using the calculated mean fare burden.
  geom_col(width = 0.65) +
  
  # Display percentage labels above each bar.
  geom_text(aes(label = sprintf("%.2f%%", mean_fare_burden)),
    vjust = -0.6,
    size = 4.5,
    fontface = "bold"
  ) +
  
  # Assign consistent colors to income quartiles.
  scale_fill_manual(
    values = c("Q1" = "#9E2A2B",
      "Q2" = "#D97757",
      "Q3" = "#E9B872",
      "Q4" = "#527C91")
  ) +
  
  # Display income brackets and population information.
  scale_x_discrete(labels = income_axis_labels
  ) +
  
  # Format the vertical axis as percentages.
  scale_y_continuous(breaks = seq(0, 5, by = 1),
    labels = scales::label_number(suffix = "%"),
    limits = c(0, 5),
    expand = expansion(mult = c(0, 0))
  ) +
  
  # Add descriptive titles and methodological information.
  labs(title = "Same fare, unequal financial burden",
    
    subtitle = paste0("Mean modeled subway fare burden by neighborhood income",
      "\nNew York City | 2024 fare scenario"),
    
    x = "Annual census tract median household income",
    
    y = "Mean modeled fare burden (%)",
    
    caption = paste0("Scenario: One full-fare commuter per household, ",
      "two trips per day, 22 working days per month.",
      "\n44 monthly trips at $2.90 = $127.60, ",
      "before discounts or fare capping.",
      "\nCoverage: 2,199 census tracts containing ",
      "8.43 million residents (99.42% of NYC population).",
      "\nUnweighted tract-level averages; ",
      "modeled burden, not actual expenditure.",
      "\nIncome thresholds rounded for readability.",
      "\nSource: ACS 2020-2024 five-year estimates; ",
      "MTA 2024 base fare.")
  ) +
  
  # Apply a clean visual theme.
  theme_minimal(base_size = 12) +
  
  # Customize chart appearance.
  theme(legend.position = "none",
    
    plot.title = element_text(face = "bold",
      size = 19),
    
    plot.subtitle = element_text(size = 11,
      color = "#555555",
      lineheight = 1.2),
    
    axis.title = element_text(size = 11),
    
    axis.title.x = element_text(margin = margin(t = 12)),
    
    axis.text.x = element_text(size = 9,
      color = "#333333",
      lineheight = 1.15),
    
    axis.text.y = element_text(color = "#333333"),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(hjust = 0,
      size = 9,
      color = "#555555",
      lineheight = 1.2,
      margin = margin(t = 15)),
    
    plot.background = element_rect(fill = "white",
      color = NA),
    
    plot.margin = margin(20, 20, 20, 20))

# D. Display the reconstructed chart.

print(chart_fare_burden)