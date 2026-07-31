############################################################
# PROJECT CONFIGURATION
# File : config.R
############################################################

# ==========================================================
# PROJECT INFORMATION
# ==========================================================

PROJECT_NAME <- "School Remedial Multilevel Analysis"
PROJECT_VERSION <- "0.1.0"

# ==========================================================
# DIRECTORY
# ==========================================================

DIR_RAW <- "data/raw"
DIR_INTERIM <- "data/interim"
DIR_PROCESSED <- "data/processed"
DIR_OUTPUT <- "data/output"

DIR_TABLES <- "results/tables"
DIR_FIGURES <- "results/figures"
DIR_MODELS <- "results/models"

# ==========================================================
# DATA FILES
# ==========================================================

DIAGNOSTIC_FILE <- file.path(
  DIR_RAW,
  "Test Diagnostik_Pecahan.xlsx"
)

REMEDIAL_FILE <- file.path(
  DIR_RAW,
  "Remedial_Pecahan.xlsx"
)

# ==========================================================
# IMPORT SETTINGS
# ==========================================================

DIAGNOSTIC_SHEET <- 1

DIAGNOSTIC_SKIP <- 4

DIAGNOSTIC_CLEAN_NAMES <- TRUE

# ==========================================================
# REMEDIAL SETTINGS
# ==========================================================

REMEDIAL_SHEET <- 1
REMEDIAL_CLEAN_NAMES <- FALSE
REMEDIAL_HEADER_ROWS <- 3

REMEDIAL_SKIP <- 8
REMEDIAL_N_SOAL <- 10
# ==========================================================
# OUTPUT FILES
# ==========================================================

DIAGNOSTIC_RDS <- file.path(
  DIR_PROCESSED,
  "diagnostic_data.rds"
)

REMEDIAL_RDS <- file.path(
  DIR_PROCESSED,
  "remedial_data.rds"
)

# ==========================================================
# RANDOM SEED
# ==========================================================

RANDOM_SEED <- 12345

# ==========================================================
# EXPORT SETTINGS
# ==========================================================

FIGURE_WIDTH <- 8
FIGURE_HEIGHT <- 6
FIGURE_DPI <- 300

# ==========================================================
# MODEL SETTINGS
# ==========================================================

REML <- TRUE
ALPHA <- 0.05

# ==========================================================
# PACKAGES
# ==========================================================

REQUIRED_PACKAGES <- c(
  # "tidyverse",
  "dplyr",
  "tidyr",
  "readr",
  "readxl",
  "tibble",
  "stringr",
  "forcats",
  "purrr",
  "janitor",
  "skimr",
  "naniar",
  "psych",
  "lme4",
  "lmerTest",
  "performance",
  "parameters",
  "effectsize",
  "emmeans",
  "broom.mixed",
  "writexl"
)

# ==========================================================
# GLOBAL OPTIONS
# ==========================================================

options(
  scipen = 999,
  stringsAsFactors = FALSE,
  dplyr.summarise.inform = FALSE
)

# ==========================================================
# GGPlot Theme
# ==========================================================

THEME_DEFAULT <- ggplot2::theme_minimal()

# ==========================================================
# INITIALIZATION
# ==========================================================

set.seed(RANDOM_SEED)
