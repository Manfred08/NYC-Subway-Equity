# ============================================================
# Project: Mind the Gap
# A Multidimensional Analysis of Transportation Equity
# in New York City's Subway Network
#
# Author: Manfred Yuen
# Course: URPL 1620 - Data Analysis, Mapping, and Storytelling
# Institution: NYU Wagner
# Date: December 2, 2026
#
# Script: 01_data_collection.R
# Purpose: Retrieve and store original research datasets.
# ============================================================

# 1. Load required packages ----------------------------------

library(tidyverse)
library(janitor)
library(tidycensus)
library(sf)

# 2. MTA Subway Stations -------------------------------------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Stations/39hk-dx4f

# Retrieve station records through the NY State Open Data API.
# Set the record limit to 5,000 to retrieve the station inventory.
# Import columns as characters to preserve station identifiers.

stations <- read_csv("https://data.ny.gov/resource/39hk-dx4f.csv?$limit=5000",
  col_types = cols(.default = col_character()))

# 3. Preliminary dataset inspection -------------------------

# Examine the number of rows and columns.
dim(stations)

# Examine variable names.
names(stations)

# Examine the dataset structure.
glimpse(stations)

# Open the dataset in the RStudio data viewer.
View(stations)

# 4. Save MTA Subway Stations data --------------------------

# Save the imported dataset without modifying its values.
# Preliminary inspection identified 496 rows and 19 columns.
# Data cleaning and validation will be conducted separately.

write_csv(stations, "data_raw/mta_subway_stations.csv")

# Verify that the CSV file was successfully created.

file.exists("data_raw/mta_subway_stations.csv")

# 5. MTA Subway Entrances and Exits -------------------------

# Source: Metropolitan Transportation Authority (MTA)
# https://data.ny.gov/Transportation/MTA-Subway-Entrances-and-Exits-2024/i9wp-a4ja

# Retrieve subway entrance and exit records through the API.
# Set the record limit to 10,000 to retrieve the inventory.
# Preserve identifiers by importing columns as characters.

entrances <- read_csv("https://data.ny.gov/resource/i9wp-a4ja.csv?$limit=10000",
  col_types = cols(.default = col_character()))


# 6. Preliminary inspection of entrance data ----------------

# Examine the number of rows and columns.
dim(entrances)

# Examine variable names.
names(entrances)

# Examine the dataset structure.
glimpse(entrances)

# Open the dataset in the RStudio data viewer.
View(entrances)