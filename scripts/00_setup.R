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
# Script: 00_setup.R
# Purpose: Establish the project directory structure
#          for reproducible research.
# ============================================================

# 1. Define project folders -----------------------------------

folders <- c("data_raw",
  "data_processed",
  "scripts",
  "qgis",
  "maps",
  "charts",
  "references",
  "documentation")

# 2. Create project folders -----------------------------------

# Create directories if they do not already exist.

for (folder in folders) {dir.create(folder, showWarnings = FALSE)}

# 3. Initialize Git placeholders -----------------------------

# Git does not track empty directories.
# Create placeholder files so folders appear on GitHub.

for (folder in folders) {
  placeholder <- file.path(folder, ".gitkeep")
  
  if (!file.exists(placeholder)) {file.create(placeholder)}}


# 4. Verify project structure --------------------------------

# Display the current working directory.

getwd()

# Display all files and folders in the project.

list.files(all.files = TRUE)

# Verify that the project folders exist
all(dir.exists(folders))

# Verify that the setup script has been saved
file.exists("scripts/00_setup.R")

# Verify that the project is inside a Git repository
dir.exists(".git")

# 5. Configure required R packages ---------------------------

# Install packages required for data collection,
# data cleaning, visualization, and spatial analysis.
# Only needs to be executed once.

# install.packages(c("tidyverse", "janitor", "tidycensus", "sf", "tigris"))

# 6. Load required R packages --------------------------------

# Data manipulation and visualization
library(tidyverse)

# Data cleaning and duplicate detection
library(janitor)

# Census and American Community Survey data collection
library(tidycensus)

# Spatial data processing and analysis
library(sf)

# Official Census TIGER/Line geographic and land-area data
library(tigris)
