############################################################
# PROJECT CONFIGURATION
# File : config.R
############################################################

# ==========================================================
# PROJECT INFORMATION
# ==========================================================

PROJECT_NAME <- "Bilangan Bulat Remedial Learning Analysis"
PROJECT_VERSION <- "0.2.0"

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
# DATA DISCOVERY SETTINGS
# ==========================================================

# Root directory for recursive Excel discovery.
DATA_DISCOVERY_ROOT <- DIR_RAW

# Supported input file extension.
EXCEL_FILE_PATTERN <- "\\.xlsx$"

# Ignore temporary Excel files.
EXCEL_TEMP_PATTERN <- "^~\\$"

# Search files recursively.
RECURSIVE_DISCOVERY <- TRUE

# ==========================================================
# ANALYSIS SCOPE
# ==========================================================

# Only this topic will be included in the analysis.
ANALYSIS_TOPIC <- "Bilangan Bulat"

# Alternative topic labels that may appear in paths
# or filenames.
TOPIC_ALIASES <- c(
  "Bilangan Bulat",
  "Bilbul"
)

# Regular expression for identifying the target topic.
TOPIC_PATTERN <- "(bilangan[ _-]*bulat|bilbul)"

# ==========================================================
# ATTEMPT SETTINGS
# ==========================================================

ATTEMPT_LEVELS <- c(
  "Diagnostic",
  "Remedial"
)

# Patterns used to classify Excel files.
DIAGNOSTIC_FILE_PATTERN <- "(diagnostik|diagnostic)"

REMEDIAL_FILE_PATTERN <- "remedial"

# ==========================================================
# SOURCE METADATA
# ==========================================================

SOURCE_TYPE_LEVELS <- c(
  "school",
  "pilot"
)

# Metadata fields to be maintained throughout the pipeline.
METADATA_COLUMNS <- c(
  "source_type",
  "source_name",
  "school",
  "analysis_group",
  "topic"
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

INVENTORY_RDS <- file.path(
  DIR_INTERIM,
  "file_inventory.rds"
)

DIAGNOSTIC_RDS <- file.path(
  DIR_PROCESSED,
  "diagnostic_data.rds"
)

REMEDIAL_RDS <- file.path(
  DIR_PROCESSED,
  "remedial_data.rds"
)

MASTER_RDS <- file.path(
  DIR_PROCESSED,
  "master_data.rds"
)

LONG_RDS <- file.path(
  DIR_PROCESSED,
  "long_data.rds"
)

ANALYSIS_RDS <- file.path(
  DIR_PROCESSED,
  "analysis_data.rds"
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

ALPHA <- 0.05

# Binary outcome model.
GLMM_FAMILY <- stats::binomial(link = "logit")

DIAGNOSTIC_LONG_RDS <- file.path(
  DIR_PROCESSED,
  "diagnostic_long.rds"
)

REMEDIAL_LONG_RDS <- file.path(
  DIR_PROCESSED,
  "remedial_long.rds"
)

STUDENT_PAIRED_RDS <- file.path(
  DIR_PROCESSED,
  "student_paired.rds"
)

# ==========================================================
# PACKAGES
# ==========================================================

REQUIRED_PACKAGES <- c(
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
  "ggplot2",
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
# GGPLOT THEME
# ==========================================================

THEME_DEFAULT <- ggplot2::theme_minimal()

# ==========================================================
# INITIALIZATION
# ==========================================================

set.seed(RANDOM_SEED)
