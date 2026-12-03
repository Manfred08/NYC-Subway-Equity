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