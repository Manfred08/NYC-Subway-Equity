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

# 7. Gross and after-tax personal fare burden --------

# Import financial affordability indicators

affordability_indicators <- read_csv(
  "data_processed/nyc_tract_affordability_indicators.csv",
  col_types = cols(
    geoid = col_character(),
    tract_name = col_character(),
    income_quartile = col_character(),
    income_group = col_character(),
    earnings_quartile = col_character(),
    earnings_group = col_character(),
    budget_status_solo = col_character(),
    budget_status_shared = col_character(),
    rent_missing = col_logical(),
    rent_upper_censored = col_logical(),
    no_residential_households = col_logical(),
    affordability_eligible = col_logical(),
    nys_recapture_flag = col_logical(),
    .default = col_double()))

# Summarize personal fare burden by earnings quartile

personal_fare_summary <- affordability_indicators %>%
  filter(!is.na(earnings_quartile),
         !is.na(individual_fare_burden_pct),
         !is.na(after_tax_fare_burden_pct)) %>%
  group_by(earnings_quartile, earnings_group) %>%
  summarize(
    number_of_tracts = n(),
    mean_gross_burden = mean(individual_fare_burden_pct),
    mean_after_tax_burden = mean(after_tax_fare_burden_pct),
    .groups = "drop"
  ) %>%
  mutate(
    burden_increase = mean_after_tax_burden -
      mean_gross_burden
  ) %>%
  arrange(earnings_quartile)

personal_fare_summary

# Calculate relative after-tax fare burden

relative_fare_burden <-
  personal_fare_summary$mean_after_tax_burden[
    personal_fare_summary$earnings_quartile == "Q1"] /
  personal_fare_summary$mean_after_tax_burden[
    personal_fare_summary$earnings_quartile == "Q4"]

# Define earnings group labels

earnings_labels <- c(
  "Lowest earnings" = "Lowest earnings\n$38.2k or below",
  "Lower-middle earnings" = "Lower-middle earnings\n$38.2k–$48.1k",
  "Upper-middle earnings" = "Upper-middle earnings\n$48.1k–$64.3k",
  "Highest earnings" = "Highest earnings\nAbove $64.3k"
)

# Create dumbbell plot

chart_personal_fare <- ggplot(
  personal_fare_summary,
  aes(y = reorder(earnings_group, desc(earnings_quartile)))) +
  
  geom_segment(
    aes(x = mean_gross_burden,
        xend = mean_after_tax_burden,
        yend = earnings_group),
    color = "grey65",
    linewidth = 2,
    lineend = "round") +
  
  geom_point(
    aes(x = mean_gross_burden,
        color = "Before tax"),
    size = 5) +
  
  geom_point(
    aes(x = mean_after_tax_burden,
        color = "After tax"),
    size = 5) +
  
  geom_text(
    aes(x = mean_gross_burden,
        label = sprintf("%.2f%%", mean_gross_burden)),
    color = "#527C91",
    nudge_y = 0.28,
    hjust = 0.75,
    fontface = "bold",
    size = 4.2) +
  
  geom_text(
    aes(x = mean_after_tax_burden,
        label = sprintf("%.2f%%", mean_after_tax_burden)),
    color = "#9E2A2B",
    nudge_y = 0.28,
    hjust = 0.25,
    fontface = "bold",
    size = 4.2) +
  
  scale_color_manual(
    values = c(
      "Before tax" = "#527C91",
      "After tax" = "#9E2A2B"),
    breaks = c("Before tax", "After tax")) +
  
  scale_x_continuous(
    breaks = seq(0, 6, 2),
    labels = scales::label_number(suffix = "%"),
    limits = c(0, 7)) +
  
  scale_y_discrete(
    labels = earnings_labels,
    expand = expansion(add = c(0.6, 0.7))) +
  
  labs(
    title = "The same subway fare hits lower earners harder",
    
    subtitle = paste0(
      "After estimated taxes, the mean modeled fare burden in the lowest\n",
      "earnings group is ",
      sprintf("%.1f", relative_fare_burden),
      " times that in the highest."),
    
    x = "Share of gross or after-tax earnings (%)",
    y = NULL,
    color = NULL,
    
    caption = paste0(
      "NYC, 2024 | 2,220 census tracts grouped by median annual personal earnings.\n",
      "Earnings ranges are rounded for display.\n",
      "Scenario: 44 paid subway trips per month at $2.90 per trip.\n",
      "Unweighted tract averages; modeled, not observed expenditures.\n",
      "Sources: ACS 2024 5-year estimates, MTA, IRS and NYS tax schedules.")
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 19,
      color = "#202020",
      margin = margin(b = 8)),
    
    plot.subtitle = element_text(
      size = 12,
      color = "grey30",
      lineheight = 1.15,
      margin = margin(b = 12)),
    
    plot.caption = element_text(
      size = 10,
      color = "grey35",
      hjust = 0,
      lineheight = 1.25,
      margin = margin(t = 15)),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.major.x = element_line(
      color = "grey88",
      linetype = "dashed",
      linewidth = 0.4),
    
    panel.grid.minor = element_blank(),
    
    axis.text.y = element_text(
      face = "bold",
      size = 11,
      color = "#333333",
      lineheight = 1.15,
      margin = margin(r = 10)),
    
    axis.text.x = element_text(
      size = 11,
      color = "grey30"),
    
    axis.title.x = element_text(
      size = 12,
      margin = margin(t = 10)),
    
    legend.position = "top",
    legend.justification = "left",
    legend.location = "plot",
    legend.text = element_text(size = 11),
    legend.box.margin = margin(b = 5),
    legend.spacing.x = grid::unit(5, "pt"),
    
    plot.title.position = "plot",
    plot.caption.position = "plot",
    
    plot.margin = margin(20, 25, 20, 20),
    
    plot.background = element_rect(
      fill = "white",
      color = NA))

# Display chart

chart_personal_fare

# Export personal fare burden chart

ggsave("charts/Subway fares take a greater toll on lower earners.png",
  plot = chart_personal_fare,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white")

# Verify exported chart

file.exists("charts/Subway fares take a greater toll on lower earners.png")

# 8. Monthly taxes and essential expenditures --------

# Summarize monthly taxes and essential expenditures

expenditure_chart_summary <- affordability_indicators %>%
  filter(affordability_eligible == TRUE) %>%
  group_by(earnings_quartile, earnings_group) %>%
  summarize(
    number_of_tracts = n(),
    gross_monthly_earnings = mean(monthly_personal_earnings),
    Taxes = mean(monthly_tax),
    Housing = mean(monthly_housing_solo),
    Food = mean(monthly_food),
    Healthcare = mean(monthly_healthcare),
    Technology = mean(monthly_technology),
    Miscellaneous = mean(monthly_miscellaneous_solo),
    Subway = mean(monthly_subway_fare),
    total_expenditure = mean(monthly_essential_total_solo +
                               monthly_tax),
    .groups = "drop"
  ) %>%
  mutate(remaining_income = gross_monthly_earnings -
      total_expenditure,
    
    group_position = (5 - match(
      earnings_quartile, c("Q1", "Q2", "Q3", "Q4"))) * 1.15,
    
    balance_status = if_else(
      remaining_income < 0,
      "Deficit",
      "Surplus"),
    
    balance_label = paste0(
      if_else(remaining_income < 0, "-", "+"),
      scales::dollar(abs(remaining_income), accuracy = 1))
  ) %>%
  arrange(earnings_quartile)

expenditure_chart_summary

# Calculate monthly shortfall in the lowest earnings group

lowest_monthly_shortfall <- expenditure_chart_summary %>%
  filter(earnings_quartile == "Q1") %>%
  pull(remaining_income) %>%
  abs()

# Reshape expenditure data

expenditure_chart_long <- expenditure_chart_summary %>%
  pivot_longer(
    cols = c(Taxes, Housing, Food, Healthcare,
             Technology, Miscellaneous, Subway),
    names_to = "expenditure_category",
    values_to = "monthly_cost"
  ) %>%
  mutate(expenditure_category = factor(
      expenditure_category,
      levels = c(
        "Taxes",
        "Housing",
        "Food",
        "Healthcare",
        "Technology",
        "Miscellaneous",
        "Subway"
      )
    )
  )

# Create paired horizontal bar chart

chart_expenditure <- ggplot() +
  
  # Gross monthly earnings bars
  
  geom_col(
    data = expenditure_chart_summary,
    aes(x = gross_monthly_earnings,
      y = group_position + 0.25,
      fill = "Gross earnings"
    ),
    orientation = "y",
    width = 0.34) +
  
  # Stacked expenditure bars
  
  geom_col(
    data = expenditure_chart_long,
    aes(x = monthly_cost,
      y = group_position - 0.23,
      fill = expenditure_category
    ),
    orientation = "y",
    position = position_stack(reverse = TRUE),
    width = 0.48,
    color = "white",
    linewidth = 0.3) +
  
  # Label gross monthly earnings
  
  geom_text(
    data = expenditure_chart_summary,
    aes(x = gross_monthly_earnings,
      y = group_position + 0.25,
      label = scales::dollar(
        gross_monthly_earnings, accuracy = 1)
    ),
    color = "#555555",
    fontface = "bold",
    hjust = -0.15,
    size = 4) +
  
  # Label estimated taxes
  
  geom_text(
    data = expenditure_chart_summary,
    aes(x = Taxes / 2,
      y = group_position - 0.23,
      label = scales::dollar(Taxes, accuracy = 1)
    ),
    color = "white",
    fontface = "bold",
    size = 3.5) +
  
  # Label housing expenditures
  
  geom_text(
    data = expenditure_chart_summary,
    aes(x = Taxes + Housing / 2,
      y = group_position - 0.23,
      label = scales::dollar(Housing, accuracy = 1)
    ),
    color = "white",
    fontface = "bold",
    size = 4) +
  
  # Label total taxes and essential expenditures
  
  geom_text(
    data = expenditure_chart_summary,
    aes(x = total_expenditure,
      y = group_position - 0.23,
      label = scales::dollar(
        total_expenditure, accuracy = 1)
    ),
    color = "#202020",
    fontface = "bold",
    hjust = -0.15,
    size = 4) +
  
  # Separate monthly balance column
  
  annotate(
    "segment",
    x = 8700,
    xend = 8700,
    y = min(expenditure_chart_summary$group_position) - 0.5,
    yend = max(expenditure_chart_summary$group_position) + 0.5,
    color = "grey85",
    linewidth = 0.5) +
  
  # Monthly balance column heading
  
  annotate(
    "text",
    x = 9550,
    y = max(expenditure_chart_summary$group_position) + 0.8,
    label = "Monthly\nbalance",
    color = "#333333",
    fontface = "bold",
    size = 3.8,
    lineheight = 1.05) +
  
  # Label monthly deficits and surpluses
  
  geom_text(
    data = expenditure_chart_summary,
    aes(x = 9550,
      y = group_position + 0.08,
      label = balance_label,
      color = balance_status
    ),
    fontface = "bold",
    size = 4.5,
    show.legend = FALSE) +
  
  geom_text(data = expenditure_chart_summary,
    aes(
      x = 9550,
      y = group_position - 0.20,
      label = balance_status,
      color = balance_status
    ),
    size = 3.2,
    show.legend = FALSE) +
  
  scale_color_manual(
    values = c(
      "Deficit" = "#9E2A2B",
      "Surplus" = "#36765B"
    )) +
  
  scale_fill_manual(
    values = c(
      "Gross earnings" = "#C9CDD1",
      "Taxes" = "#606060",
      "Housing" = "#527C91",
      "Food" = "#D9A441",
      "Healthcare" = "#82A69A",
      "Technology" = "#A5A0B8",
      "Miscellaneous" = "#D97757",
      "Subway" = "#9E2A2B"
    ),
    breaks = c(
      "Gross earnings",
      "Taxes",
      "Housing",
      "Food",
      "Healthcare",
      "Technology",
      "Miscellaneous",
      "Subway"
    )) +
  
  scale_x_continuous(
    breaks = seq(0, 8000, 2000),
    labels = scales::label_dollar(),
    limits = c(0, 10400),
    expand = expansion(mult = c(0, 0))) +
  
  scale_y_continuous(
    breaks = expenditure_chart_summary$group_position,
    labels = unname(
      earnings_labels[
        expenditure_chart_summary$earnings_group]),
    expand = expansion(add = c(0.08, 0.30))) +
  
  guides(
      fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )) +
  
  labs(title = "Taxes and essential expenses squeeze lower earners",
    
    subtitle = paste0("In the living-alone scenario, the lowest earnings group faces a modeled\n",
      "average monthly shortfall of ",
      scales::dollar(lowest_monthly_shortfall, accuracy = 1),
      " after taxes and essential expenses."
    ),
    
    x = "Mean monthly earnings and expenses (USD)",
    y = NULL,
    fill = NULL,
    color = NULL,
    
    caption = paste0("NYC, 2024 | 2,175 eligible census tracts; unweighted averages. Annual earnings ranges rounded.\n",
      "Estimated federal, state, city and payroll taxes; tract median rent and adapted ALICE benchmarks.\n",
      "Scenario: single adult living alone, with 44 paid subway trips per month at $2.90 per trip.\n",
      "Sources: ACS 2024 5-year estimates, ALICE Household Survival Budget, MTA, IRS and NYS.")
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 19,
      color = "#202020",
      margin = margin(b = 6)),
    
    plot.subtitle = element_text(
      size = 12,
      color = "grey30",
      lineheight = 1.1,
      margin = margin(b = 8)),
    
    plot.caption = element_text(
      size = 9,
      color = "grey35",
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 10)),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.major.x = element_line(
      color = "grey88",
      linetype = "dashed",
      linewidth = 0.4),
    
    panel.grid.minor = element_blank(),
    
    axis.text.y = element_text(
      face = "bold",
      size = 11,
      color = "#333333",
      lineheight = 1.1,
      margin = margin(r = 8)),
    
    axis.text.x = element_text(
      size = 11,
      color = "grey30"),
    
    axis.title.x = element_text(
      size = 12,
      margin = margin(t = 8)),
    
    legend.position = "top",
    legend.justification = "left",
    legend.location = "plot",
    legend.text = element_text(size = 10),
    legend.key.size = grid::unit(0.4, "cm"),
    legend.box.margin = margin(b = 4),
    legend.spacing.x = grid::unit(5, "pt"),
    
    plot.title.position = "plot",
    plot.caption.position = "plot",
    
    plot.margin = margin(15, 20, 15, 15),
    
    plot.background = element_rect(
      fill = "white",
      color = NA))

# Display chart

chart_expenditure

# Export expenditure chart

ggsave("charts/Taxes and essential expenses squeeze lower earners.png",
  plot = chart_expenditure,
  width = 12,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white")

# Verify exported chart

file.exists("charts/Taxes and essential expenses squeeze lower earners.png")

# Open exported chart in Windows

shell.exec(
  normalizePath("charts/Taxes and essential expenses squeeze lower earners.png"))

# 9. Residual income distribution --------

# Prepare residual income data

residual_chart_data <- affordability_indicators %>%
  filter(affordability_eligible == TRUE) %>%
  select(geoid,
    earnings_quartile,
    earnings_group,
    monthly_residual_after_transit_solo,
    monthly_residual_after_transit_shared
  ) %>%
  pivot_longer(
    cols = c(monthly_residual_after_transit_solo,
      monthly_residual_after_transit_shared
    ),
    names_to = "housing_scenario",
    values_to = "monthly_residual_income"
  ) %>%
  mutate(housing_scenario = case_when(housing_scenario ==
        "monthly_residual_after_transit_solo" ~ "Living alone",
      housing_scenario ==
        "monthly_residual_after_transit_shared" ~ "Shared housing"),
    
    housing_scenario = factor(housing_scenario,
      levels = c("Living alone", "Shared housing")),
    
    group_position = (5 - match(earnings_quartile,
      c("Q1", "Q2", "Q3", "Q4"))) * 2.2,
    
    scenario_position = if_else(housing_scenario == "Living alone",
      group_position + 0.48,
      group_position - 0.48))

# Summarize residual income distributions

residual_chart_summary <- residual_chart_data %>%
  group_by(earnings_quartile,
    earnings_group,
    housing_scenario,
    group_position,
    scenario_position
  ) %>%
  summarize(number_of_tracts = n(),
    minimum_residual = min(monthly_residual_income),
    lower_quartile = quantile(monthly_residual_income, 0.25),
    median_residual = median(monthly_residual_income),
    upper_quartile = quantile(monthly_residual_income, 0.75),
    maximum_residual = max(monthly_residual_income),
    .groups = "drop"
  ) %>%
  mutate(median_label = paste0(
      if_else(median_residual < 0, "-", "+"),
      scales::dollar(abs(median_residual), accuracy = 1))
  ) %>%
  arrange(earnings_quartile, housing_scenario)

residual_chart_summary

# Prepare earnings group axis labels

residual_axis_labels <- residual_chart_data %>%
  distinct(earnings_quartile,
    earnings_group,
    group_position
  ) %>%
  arrange(earnings_quartile)

# Define earnings group labels

earnings_labels <- c("Lowest earnings" = "Lowest earnings\n$38.2k or below",
  "Lower-middle earnings" = "Lower-middle earnings\n$38.2k–$48.1k",
  "Upper-middle earnings" = "Upper-middle earnings\n$48.1k–$64.3k",
  "Highest earnings" = "Highest earnings\nAbove $64.3k")

# Extract median balances for the lowest earnings group

lowest_solo_median <- residual_chart_summary %>%
  filter(earnings_quartile == "Q1",
    housing_scenario == "Living alone"
  ) %>%
  pull(median_label)

lowest_shared_median <- residual_chart_summary %>%
  filter(earnings_quartile == "Q1",
    housing_scenario == "Shared housing"
  ) %>%
  pull(median_label)

# Create comparative box-and-whisker plot

chart_residual_base <- ggplot(
  residual_chart_data,
  aes(x = monthly_residual_income,
    y = scenario_position,
    fill = housing_scenario,
    group = interaction(
      earnings_quartile,
      housing_scenario)
  )) +
  
  # Shade financial deficit region
  
  annotate(
    "rect",
    xmin = -Inf,
    xmax = 0,
    ymin = -Inf,
    ymax = Inf,
    fill = "#9E2A2B",
    alpha = 0.065) +
  
  # Shade financial surplus region
  
  annotate(
    "rect",
    xmin = 0,
    xmax = Inf,
    ymin = -Inf,
    ymax = Inf,
    fill = "#527C91",
    alpha = 0.025) +
  
  # Add zero-dollar reference line
  
  geom_vline(
    xintercept = 0,
    color = "#555555",
    linewidth = 0.9) +
  
  # Create thicker comparative box plots
  
  geom_boxplot(
    orientation = "y",
    position = "identity",
    width = 0.72,
    linewidth = 0.6,
    median.linewidth = 1.3,
    color = "#404040",
    alpha = 1,
    outlier.shape = 16,
    outlier.size = 1.2,
    outlier.alpha = 0.18,
    outlier.color = "#777777",
    key_glyph = "rect") +
  
  # Label median monthly balances
  
  geom_text(
    data = residual_chart_summary,
    aes(x = median_residual,
      y = scenario_position + 0.43,
      label = median_label,
      color = housing_scenario),
    inherit.aes = FALSE,
    fontface = "bold",
    size = 4.5,
    vjust = 0,
    show.legend = FALSE) +
  
  # Housing scenario colors
  
  scale_fill_manual(
    values = c(
      "Living alone" = "#D97757",
      "Shared housing" = "#527C91"),
    breaks = c(
      "Living alone",
      "Shared housing"
    )) +
  
  scale_color_manual(
    values = c(
      "Living alone" = "#A94D32",
      "Shared housing" = "#416779"
    )) +
  
  # Format earnings group labels
  
  scale_y_continuous(
    breaks = residual_axis_labels$group_position,
    labels = unname(
      earnings_labels[
        residual_axis_labels$earnings_group]),
    expand = expansion(add = c(0.25, 0.45))) +
  
  # Format legend
  
  guides(fill = guide_legend(
      override.aes = list(
        alpha = 1,
        color = NA
      )
    )) +
  
  # Chart title and subtitle
  
  labs(title = "Sharing housing can turn monthly deficits into surpluses",
    
    subtitle = paste0(
      "In the lowest earnings group, the modeled median monthly balance rises\n",
      "from ", lowest_solo_median,
      " when living alone to ",
      lowest_shared_median,
      " when sharing housing."
    ),
    
    x = "Monthly remaining income after taxes and expenses (USD)",
    y = NULL,
    fill = NULL,
    color = NULL
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(plot.title = element_text(
      face = "bold",
      size = 19,
      color = "#202020",
      margin = margin(b = 8)),
    
    plot.subtitle = element_text(
      size = 12,
      color = "grey30",
      lineheight = 1.15,
      margin = margin(b = 10)),
    
    plot.caption = element_text(
      size = 10,
      color = "grey35",
      hjust = 0,
      lineheight = 1.2,
      margin = margin(t = 15)),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.major.x = element_line(
      color = "grey88",
      linetype = "dashed",
      linewidth = 0.35),
    
    panel.grid.minor = element_blank(),
    
    axis.text.y = element_text(
      face = "bold",
      size = 12,
      color = "#333333",
      lineheight = 1.15,
      margin = margin(r = 12)),
    
    axis.text.x = element_text(
      size = 11,
      color = "grey30"),
    
    axis.title.x = element_text(
      size = 12,
      margin = margin(t = 12)),
    
    legend.position = "top",
    legend.justification = "left",
    legend.location = "plot",
    legend.text = element_text(size = 12),
    legend.key.size = grid::unit(0.5, "cm"),
    legend.box.margin = margin(b = 8),
    legend.spacing.x = grid::unit(10, "pt"),
    
    plot.title.position = "plot",
    plot.caption.position = "plot",
    
    plot.margin = margin(20, 25, 20, 20),
    
    plot.background = element_rect(
      fill = "white",
      color = NA))

# Create focused publication chart

chart_residual_income <- chart_residual_base +
  
  # Label financial deficit region
  
  annotate("text",
    x = -1000,
    y = max(residual_chart_data$scenario_position) + 1.1,
    label = "DEFICIT",
    color = "#9E2A2B",
    fontface = "bold",
    size = 4.5) +
  
  # Label financial surplus region
  
  annotate("text",
    x = 2000,
    y = max(residual_chart_data$scenario_position) + 1.1,
    label = "SURPLUS",
    color = "#36765B",
    fontface = "bold",
    size = 4.5) +
  
  # Format horizontal axis
  
  scale_x_continuous(breaks = seq(-2000, 4000, 1000),
    labels = scales::label_dollar(),
    expand = expansion(mult = c(0, 0))) +
  
  # Focus on central distributions without removing data
  
  coord_cartesian(xlim = c(-2000, 4000)) +
  
  # Add condensed methodology notes
  
  labs(
    caption = paste0(
      "NYC, 2024 | 2,175 eligible census tracts; modeled balances, not observed personal finances.\n",
      "Shared housing assumes half the tract median gross rent; balances include subway fares.\n",
      "Boxes show the middle 50%; lines show medians; whiskers follow the 1.5 IQR rule; dots are outliers.\n",
      "View limited to -$2,000 to $4,000; some whiskers and outliers extend beyond the displayed range.\n",
      "Sources: ACS 2024 5-year estimates, ALICE Household Survival Budget, MTA, IRS and NYS."
    ))

# Create full-range reference chart

chart_residual_income_full <- chart_residual_base +
  
  annotate("text",
    x = -2000,
    y = max(residual_chart_data$scenario_position) + 1.1,
    label = "DEFICIT",
    color = "#9E2A2B",
    fontface = "bold",
    size = 4.5) +
  
  annotate("text",
    x = 4500,
    y = max(residual_chart_data$scenario_position) + 1.1,
    label = "SURPLUS",
    color = "#36765B",
    fontface = "bold",
    size = 4.5) +
  
  scale_x_continuous(breaks = seq(-4000, 10000, 2000),
    labels = scales::label_dollar(),
    expand = expansion(mult = c(0.03, 0.04))) +
  
  labs(
    caption = paste0(
      "NYC, 2024 | 2,175 eligible census tracts; modeled balances, not observed personal finances.\n",
      "Shared housing assumes half the tract median gross rent; balances include subway fares.\n",
      "Boxes show the middle 50%; lines show medians; whiskers follow the 1.5 IQR rule; dots are outliers.\n",
      "Full-range reference chart: all observations are retained and displayed.\n",
      "Sources: ACS 2024 5-year estimates, ALICE Household Survival Budget, MTA, IRS and NYS."))

# Display focused publication chart

chart_residual_income

# Export focused publication chart

ggsave("charts/Sharing housing changes the affordability equation.png",
  plot = chart_residual_income,
  width = 12,
  height = 10,
  units = "in",
  dpi = 300,
  bg = "white")

# Export full-range reference chart

ggsave("charts/Residual income distribution - Full range.png",
  plot = chart_residual_income_full,
  width = 12,
  height = 10,
  units = "in",
  dpi = 300,
  bg = "white")

# Verify exported charts

file.exists("charts/Sharing housing changes the affordability equation.png")

file.exists("charts/Residual income distribution - Full range.png")

# Open focused publication chart in Windows

shell.exec(
  normalizePath("charts/Sharing housing changes the affordability equation.png"))

# 10. Subway service frequency by borough --------

# Import subway service frequency data

frequency_long <- read_csv(
  "data_processed/nyc_service_frequency_long.csv",
  col_types = cols(complex_id = col_character(),
    transit_mode = col_character(),
    service_period = col_character(),
    .default = col_double()))

# Import station complex indicators

complexes_equity <- read_csv(
  "data_processed/nyc_station_complex_indicators.csv",
  col_types = cols(complex_id = col_character(),
    borough = col_character(),
    transit_mode = col_character(),
    complex_name = col_character(),
    .default = col_double()))

# Prepare station complex lookup

complex_borough_lookup <- complexes_equity %>%
  select(complex_id,
    transit_mode,
    borough
  ) %>%
  mutate(transit_mode = str_to_lower(str_trim(transit_mode)))

# Integrate service frequency and borough information

frequency_borough <- frequency_long %>%
  mutate(transit_mode = str_to_lower(str_trim(transit_mode))
  ) %>%
  left_join(complex_borough_lookup,
    by = c("complex_id", "transit_mode"),
    relationship = "many-to-one"
  ) %>%
  filter(transit_mode == "subway") %>%
  mutate(
    service_period = str_to_title(
      str_trim(service_period)),
    
    service_period = case_when(service_period == "Am Peak" ~ "AM Peak",
      service_period == "Pm Peak" ~ "PM Peak",
      TRUE ~ service_period))

# Validate integrated service frequency data

dim(frequency_borough)

table(frequency_borough$borough)

table(frequency_borough$service_period)

stopifnot(nrow(frequency_borough) == 1272,
  n_distinct(frequency_borough$complex_id) == 424,
  sum(is.na(frequency_borough$borough)) == 0,
  all(frequency_borough$service_period %in%
        c("AM Peak", "Midday", "PM Peak")))

# Summarize subway service frequency by borough

frequency_borough_summary <- frequency_borough %>%
  group_by(borough, service_period) %>%
  summarize(
    number_of_complexes = n_distinct(complex_id),
    
    mean_departures_per_hour = mean(
      departures_per_hour),
    
    median_departures_per_hour = median(
      departures_per_hour),
    
    total_scheduled_departures = sum(
      scheduled_departures),
    
    .groups = "drop"
  ) %>%
  mutate(service_period = factor(
      service_period,
      levels = c("AM Peak",
        "Midday",
        "PM Peak"))
  ) %>%
  arrange(borough, service_period)

frequency_borough_summary

# Calculate average service frequency by borough

frequency_borough_comparison <- frequency_borough %>%
  group_by(borough) %>%
  summarize(mean_service_frequency = mean(
      departures_per_hour),
    .groups = "drop")

frequency_borough_comparison

# Calculate Manhattan-to-Bronx frequency ratio

manhattan_frequency <- frequency_borough_comparison %>%
  filter(borough == "Manhattan") %>%
  pull(mean_service_frequency)

bronx_frequency <- frequency_borough_comparison %>%
  filter(borough == "Bronx") %>%
  pull(mean_service_frequency)

frequency_ratio <- manhattan_frequency /
  bronx_frequency

frequency_ratio

# Prepare chart data

frequency_chart_data <- frequency_borough_summary %>%
  mutate(period_position = as.numeric(service_period),
    
    borough = factor(borough,
      levels = c("Manhattan",
        "Brooklyn",
        "Queens",
        "Bronx")),
    
    frequency_label = sprintf(
      "%.1f",
      mean_departures_per_hour))

# Define borough colors

borough_colors <- c("Manhattan" = "#527C91",
  "Brooklyn" = "#36765B",
  "Queens" = "#B58227",
  "Bronx" = "#9E2A2B")

# Prepare morning peak and midday labels

frequency_point_labels <- frequency_chart_data %>%
  filter(service_period != "PM Peak",
    !(borough == "Queens" &
        service_period == "Midday")
  ) %>%
  mutate(
    label_position = case_when(borough == "Manhattan" ~
        mean_departures_per_hour + 1.3,
      
      borough == "Queens" &
        service_period == "AM Peak" ~
        mean_departures_per_hour + 1.5,
      
      borough == "Brooklyn" &
        service_period == "AM Peak" ~
        mean_departures_per_hour - 1.5,
      
      borough == "Brooklyn" &
        service_period == "Midday" ~
        mean_departures_per_hour + 1.4,
      
      borough == "Bronx" ~
        mean_departures_per_hour - 1.5))

# Prepare separate Queens midday label

frequency_queens_midday <- frequency_chart_data %>%
  filter(borough == "Queens",
    service_period == "Midday"
  ) %>%
  mutate(label_x = 2.18,
    label_y = mean_departures_per_hour + 0.65)

# Prepare direct borough labels

frequency_end_labels <- frequency_chart_data %>%
  filter(service_period == "PM Peak") %>%
  mutate(
    label_position = case_when(borough == "Manhattan" ~
        mean_departures_per_hour,
      
      borough == "Queens" ~
        mean_departures_per_hour + 2.5,
      
      borough == "Brooklyn" ~
        mean_departures_per_hour - 0.5,
      
      borough == "Bronx" ~
        mean_departures_per_hour - 1.5),
    
    borough_label = paste0(
      borough,
      "  ",
      frequency_label))

# Create subway service frequency line chart

chart_service_frequency <- ggplot(frequency_chart_data,
  aes(x = period_position,
    y = mean_departures_per_hour,
    color = borough,
    group = borough)) +
  
  # Highlight midday service period
  
  annotate("rect",
    xmin = 1.72,
    xmax = 2.28,
    ymin = -Inf,
    ymax = Inf,
    fill = "#F3F4F5",
    alpha = 0.65) +
  
  # Label midday service decline
  
  annotate("text",
    x = 2,
    y = 48.5,
    label = "MIDDAY DECLINE",
    color = "#808080",
    fontface = "bold",
    size = 3.5) +
  
  # Connect scheduled service frequencies
  
  geom_line(linewidth = 1.2,
    lineend = "round") +
  
  # Display service frequency observations
  
  geom_point(
    aes(fill = borough),
    shape = 21,
    color = "white",
    stroke = 0.8,
    size = 4.2) +
  
  # Label morning peak and midday frequencies
  
  geom_text(data = frequency_point_labels,
    aes(y = label_position,
      label = frequency_label),
    fontface = "bold",
    size = 4.2,
    show.legend = FALSE) +
  
  # Connect Queens midday observation to its label
  
  geom_segment(data = frequency_queens_midday,
    aes(x = period_position + 0.025,
      xend = label_x - 0.025,
      y = mean_departures_per_hour + 0.1,
      yend = label_y),
    linewidth = 0.5,
    show.legend = FALSE) +
  
  # Label Queens midday frequency
  
  geom_label(data = frequency_queens_midday,
    aes(x = label_x,
      y = label_y,
      label = frequency_label),
    hjust = 0,
    fontface = "bold",
    size = 4.2,
    fill = "#F7F8F9",
    linewidth = 0,
    label.padding = grid::unit(0.08, "lines"),
    show.legend = FALSE) +
  
  # Connect borough labels to evening peak values
  
  geom_segment(data = frequency_end_labels,
    aes(x = 3.035,
      xend = 3.17,
      y = mean_departures_per_hour,
      yend = label_position),
    linewidth = 0.6,
    show.legend = FALSE) +
  
  # Directly label boroughs
  
  geom_text(data = frequency_end_labels,
    aes(x = 3.20,
      y = label_position,
      label = borough_label),
    hjust = 0,
    fontface = "bold",
    size = 4.5,
    show.legend = FALSE) +
  
  # Apply consistent borough colors
  
  scale_color_manual(values = borough_colors) +
  
  scale_fill_manual(values = borough_colors) +
  
  # Format service period axis
  
  scale_x_continuous(
    breaks = c(1, 2, 3),
    
    labels = c("Morning peak\n7–10 AM",
      "Midday\n12–3 PM",
      "Evening peak\n4–7 PM"),
    
    expand = expansion(mult = c(0, 0))) +
  
  # Format service frequency axis
  
  scale_y_continuous(breaks = seq(15, 50, 5),
    
    expand = expansion(mult = c(0, 0))) +
  
  # Focus on observed service frequency range
  
  coord_cartesian(xlim = c(0.75, 3.95),
    ylim = c(15, 50)) +
  
  # Chart title, subtitle and sources
  
  labs(title = paste0("Manhattan averages nearly twice the subway ",
      "departures per complex as the Bronx"),
    
    subtitle = paste0("Manhattan leads across all three selected service periods, while every\n",
      "borough experiences a midday decline in scheduled departures."),
    
    x = NULL,
    
    y = paste0("Mean scheduled departures per hour\n",
      "per station complex"),
    
    color = NULL,
    fill = NULL,
    
    caption = paste0("NYC | October 15, 2024 | 424 subway station complexes across four boroughs.\n",
      "Unweighted complex averages for three selected three-hour periods; Staten Island Railway excluded.\n",
      "Scheduled departures combine routes and directions, not actual reliability or individual route headways.\n",
      "Lines connect selected service periods, not continuous hourly observations.\n",
      "Sources: MTA Subway Stations and Subway Train Departures, 2024.")) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 18,
      color = "#202020",
      lineheight = 1.05,
      margin = margin(b = 10)),
    
    plot.subtitle = element_text(
      size = 12,
      color = "grey30",
      lineheight = 1.15,
      margin = margin(b = 18)),
    
    plot.caption = element_text(
      size = 10,
      color = "grey35",
      hjust = 0,
      lineheight = 1.2,
      margin = margin(t = 18)),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.major.y = element_line(
      color = "grey87",
      linetype = "dashed",
      linewidth = 0.35),
    
    panel.grid.minor = element_blank(),
    
    axis.text.x = element_text(
      face = "bold",
      size = 12,
      color = "#333333",
      lineheight = 1.2,
      margin = margin(t = 12)),
    
    axis.text.y = element_text(
      size = 11,
      color = "grey30"),
    
    axis.title.y = element_text(
      size = 12,
      lineheight = 1.15,
      margin = margin(r = 15)),
    
    axis.line.y = element_line(
      color = "grey65",
      linewidth = 0.4),
    
    axis.line.x = element_line(
      color = "grey65",
      linewidth = 0.4),
    
    legend.position = "none",
    
    plot.title.position = "plot",
    plot.caption.position = "plot",
    
    plot.margin = margin(20, 25, 20, 20),
    
    plot.background = element_rect(
      fill = "white",
      color = NA))

# Display chart

chart_service_frequency

# Export subway service frequency chart

ggsave("charts/Manhattan receives more frequent subway service.png",
  plot = chart_service_frequency,
  width = 12,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white")

# Verify exported chart

file.exists("charts/Manhattan receives more frequent subway service.png")

# Open exported chart in Windows

shell.exec(
  normalizePath("charts/Manhattan receives more frequent subway service.png"))

# 11. Heat vulnerability and financial affordability --------

library(tidyverse)
library(sf)

# Import integrated environmental and financial data

tracts_cumulative <- sf::st_read("data_processed/nyc_subway_equity.gpkg",
  layer = "census_tracts_cumulative",
  quiet = TRUE
) %>%
  sf::st_drop_geometry()

# Prepare heat vulnerability and affordability data

hvi_affordability <- tracts_cumulative %>%
  filter(hvi_assignment_reliable == TRUE,
    affordability_eligible == TRUE,
    !is.na(hvi_score),
    !is.na(monthly_residual_after_transit_solo)
  ) %>%
  mutate(hvi_score = as.integer(hvi_score),
    hvi_group = factor(
      hvi_score,
      levels = 1:5,
      labels = c(
        "Lowest",
        "Low",
        "Moderate",
        "High",
        "Highest"))
  )

# Validate analytical sample

stopifnot(nrow(hvi_affordability) > 0,
  n_distinct(hvi_affordability$geoid) ==
    nrow(hvi_affordability),
  all(hvi_affordability$hvi_score %in% 1:5))

# Summarize financial affordability by HVI ranking

hvi_affordability_summary <- hvi_affordability %>%
  group_by(hvi_score, hvi_group) %>%
  summarize(
    number_of_tracts = n(),
    
    total_population = sum(population, na.rm = TRUE),
    
    median_annual_earnings = median(median_earnings),
    
    median_monthly_tax = median(monthly_tax),
    
    median_monthly_net_earnings = median(
      monthly_net_earnings),
    
    median_monthly_rent = median(
      median_gross_rent),
    
    median_monthly_expenses = median(
      monthly_essential_total_solo),
    
    median_monthly_balance = median(
      monthly_residual_after_transit_solo),
    
    mean_monthly_balance = mean(
      monthly_residual_after_transit_solo),
    
    deficit_tracts = sum(
      monthly_residual_after_transit_solo < 0),
    
    deficit_pct = deficit_tracts /
      number_of_tracts * 100,
    
    .groups = "drop"
  ) %>%
  arrange(hvi_score)

print(hvi_affordability_summary, width = Inf)

# Calculate analytical sample size

hvi_sample_size <- nrow(hvi_affordability)

# Extract HVI 4 and HVI 5 financial indicators

hvi_high <- hvi_affordability_summary %>%
  filter(hvi_score == 4)

hvi_highest <- hvi_affordability_summary %>%
  filter(hvi_score == 5)

# Calculate median housing cost difference

hvi_rent_difference <-
  hvi_high$median_monthly_rent -
  hvi_highest$median_monthly_rent

# Calculate median financial balance difference

hvi_balance_difference <-
  hvi_highest$median_monthly_balance -
  hvi_high$median_monthly_balance

# Define heat vulnerability point colors

hvi_colors <- c(
  "Lowest" = "#527C91",
  "Low" = "#83A79D",
  "Moderate" = "#D5A345",
  "High" = "#D97757",
  "Highest" = "#9E2A2B"
)

# Define darker colors for median labels

hvi_label_colors <- c(
  "Lowest" = "#365F73",
  "Low" = "#416D60",
  "Moderate" = "#946812",
  "High" = "#A7472C",
  "Highest" = "#8C2021"
)

# Prepare median labels and label positions

hvi_median_labels <- hvi_affordability_summary %>%
  mutate(balance_label = case_when(
      median_monthly_balance < 0 ~
        paste0("-$",
          scales::comma(
            abs(median_monthly_balance),
            accuracy = 1)),
      
      median_monthly_balance > 0 ~
        paste0("+$",
          scales::comma(median_monthly_balance,
            accuracy = 1)),
      
      TRUE ~ "$0"),
    
    label_position = case_when(
      median_monthly_balance < 0 ~
        median_monthly_balance - 260,
      
      TRUE ~ median_monthly_balance + 260),
    
    label_color = unname(
      hvi_label_colors[as.character(hvi_group)]))

# Prepare HVI axis labels with sample sizes

hvi_axis_labels <- hvi_affordability_summary %>%
  mutate(
    axis_label = paste0(hvi_score,
      " | ",
      hvi_group,
      "\n",
      "n = ",
      scales::comma(number_of_tracts)))

# Define focused viewing range

hvi_view_min <- -2000
hvi_view_max <- 3000

# Count observations outside displayed range

hvi_outside_view <- hvi_affordability %>%
  filter(monthly_residual_after_transit_solo < hvi_view_min |
      monthly_residual_after_transit_solo > hvi_view_max
  ) %>%
  nrow()

hvi_outside_view

# Create heat vulnerability and affordability chart

chart_hvi_affordability <- ggplot(
  hvi_affordability,
  aes(x = hvi_score,
    y = monthly_residual_after_transit_solo
  )) +
  
  # Highlight financial deficit area
  
  annotate("rect",
    xmin = -Inf,
    xmax = Inf,
    ymin = -Inf,
    ymax = 0,
    fill = "#F8EEEE",
    alpha = 0.65) +
  
  # Highlight financial surplus area
  
  annotate("rect",
    xmin = -Inf,
    xmax = Inf,
    ymin = 0,
    ymax = Inf,
    fill = "#F5F7F7",
    alpha = 0.45) +
  
  # Display individual census tract estimates
  
  geom_point(
    aes(color = hvi_group),
    position = position_jitter(
      width = 0.28,
      height = 0,
      seed = 1620),
    shape = 16,
    size = 1.5,
    alpha = 0.25) +
  
  # Financial break-even reference line
  
  geom_hline(yintercept = 0,
    color = "#555555",
    linewidth = 0.8) +
  
  # Display median monthly financial balances
  
  geom_point(data = hvi_median_labels,
    aes(x = hvi_score,
      y = median_monthly_balance,
      fill = hvi_group),
    inherit.aes = FALSE,
    shape = 23,
    color = "#333333",
    stroke = 0.9,
    size = 5) +
  
  # Label median financial balances
  
  geom_label(data = hvi_median_labels,
    aes(x = hvi_score,
      y = label_position,
      label = balance_label),
    inherit.aes = FALSE,
    color = hvi_median_labels$label_color,
    fontface = "bold",
    size = 4.5,
    fill = "white",
    linewidth = 0,
    label.padding = grid::unit(0.12, "lines")) +
  
  # Label financial surplus area
  
  annotate("text",
    x = 5.43,
    y = 2800,
    label = "SURPLUS",
    color = "#36765B",
    fontface = "bold",
    size = 4,
    hjust = 1) +
  
  # Label financial deficit area
  
  annotate("text",
    x = 5.43,
    y = -1800,
    label = "DEFICIT",
    color = "#9E2A2B",
    fontface = "bold",
    size = 4,
    hjust = 1) +
  
  # Apply heat vulnerability colors
  
  scale_color_manual(
    values = hvi_colors) +
  
  scale_fill_manual(
    values = hvi_colors) +
  
  # Format heat vulnerability axis
  
  scale_x_continuous(breaks = hvi_axis_labels$hvi_score,
    labels = hvi_axis_labels$axis_label,
    limits = c(0.5, 5.5),
    expand = expansion(mult = c(0, 0))) +
  
  # Format monthly financial balance axis
  
  scale_y_continuous(
    breaks = seq(hvi_view_min,
      hvi_view_max,
      by = 1000),
    labels = scales::label_dollar(
      accuracy = 1),
    expand = expansion(mult = c(0, 0))) +
  
  # Focus on the main distribution without removing data
  
  coord_cartesian(
    ylim = c(hvi_view_min,
      hvi_view_max
    )) +
  
  # Chart title, subtitle and methodology
  
  labs(title = paste0(
      "Heat vulnerability and financial disadvantage ",
      "overlap, but unevenly"),
    
    subtitle = paste0(
      "HVI 4 has the largest median modeled monthly deficit (",
      scales::dollar(
        abs(hvi_high$median_monthly_balance),
        accuracy = 1),
      "). HVI 5 has a smaller deficit (",
      scales::dollar(
        abs(hvi_highest$median_monthly_balance),
        accuracy = 1),
      "),\n",
      "alongside ",
      scales::dollar(
        hvi_rent_difference,
        accuracy = 1),
      " lower median monthly rent and slightly higher median earnings."),
    
    x = "Heat Vulnerability Index (HVI)",
    
    y = "Monthly remaining income (USD)",
    
    color = NULL,
    fill = NULL,
    
    caption = paste0(
      "NYC | ",
      scales::comma(hvi_sample_size),
      " eligible census tracts | Financial estimates in 2024 dollars.\n",
      
      "Scenario: single adult living alone, after estimated taxes, essential expenses and subway fares.\n",
      
      "Dots represent census tracts; diamonds indicate group medians. Horizontal jitter improves visibility.\n",
      
      "HVI assigned from the ZIP Code Tabulation Area (ZCTA) with the largest overlap, covering at least 50% of tract area.\n",
      
      "View limited to -$2,000 to $3,000; ",
      scales::comma(hvi_outside_view),
      " observations outside view remain in all calculations.\n",
      
      "Modeled balances, not observed personal finances or individual heat exposure. Associations are descriptive, not causal.\n",
      
      "Sources: NYC DOHMH, ACS 2024 5-year estimates, ALICE Household Survival Budget, MTA, IRS and NYS.")
    ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 19,
      color = "#202020",
      lineheight = 1.05,
      margin = margin(b = 8)),
    
    plot.subtitle = element_text(
      size = 12,
      color = "grey30",
      lineheight = 1.2,
      margin = margin(b = 16)),
    
    plot.caption = element_text(
      size = 9.5,
      color = "grey35",
      hjust = 0,
      lineheight = 1.2,
      margin = margin(t = 15)),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.major.y = element_line(
      color = "grey85",
      linetype = "dashed",
      linewidth = 0.35),
    
    panel.grid.minor = element_blank(),
    
    axis.text.x = element_text(
      face = "bold",
      size = 11,
      color = "#333333",
      lineheight = 1.25,
      margin = margin(t = 10)),
    
    axis.text.y = element_text(
      size = 11,
      color = "grey30"),
    
    axis.title.x = element_text(
      size = 12,
      margin = margin(t = 12)),
    
    axis.title.y = element_text(
      size = 12,
      margin = margin(r = 12)),
    
    legend.position = "none",
    
    plot.title.position = "plot",
    plot.caption.position = "plot",
    
    plot.margin = margin(20, 25, 20, 20),
    
    plot.background = element_rect(
      fill = "white",
      color = NA))

# Display chart

chart_hvi_affordability

# Export heat vulnerability and affordability chart

ggsave("charts/Heat vulnerability and financial affordability.png",
  plot = chart_hvi_affordability,
  width = 13,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white")

# Verify exported chart

file.exists("charts/Heat vulnerability and financial affordability.png")

# Open exported chart in Windows

shell.exec(
  normalizePath("charts/Heat vulnerability and financial affordability.png"))