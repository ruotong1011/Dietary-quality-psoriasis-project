# 00_setup.R
# Open the RStudio project before running this script.

# Packages ----
library(psych)
library(reshape2)
library(tableone)
library(lubridate)
library(stringr)
library(tidyr)
library(purrr)
library(tibble)
library(survival)
library(dplyr)

# Folders ----
raw_dir <- "data/raw"
derived_dir <- "data/derived"
table_dir <- "results/tables"
figure_dir <- "results/figures"

for (folder in c("basic files", "24hr", "diet indices")) {
  dir.create(file.path(derived_dir, folder), recursive = TRUE, showWarnings = FALSE)
}
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

# Main cohort ----
analysis_name <- "main"
excluded_ids <- character(0)
