############################################################
# PROJECT CONFIGURATION
############################################################

# ==========================================================
# 1. PROJECT IDENTITY AND ROOT
# ==========================================================

PROJECT_NAME <- "Bilangan Bulat Remedial Learning Analysis"
PROJECT_VERSION <- "0.2.0"

# PROJECT_ROOT is initialized by main.R.
# When config.R is sourced independently, the current
# working directory is used as a fallback.

if (!exists("PROJECT_ROOT", inherits = FALSE)) {
  PROJECT_ROOT <- normalizePath(
    getwd(),
    winslash = "/",
    mustWork = TRUE
  )
}

PROJECT_ROOT <- normalizePath(
  PROJECT_ROOT,
  winslash = "/",
  mustWork = TRUE
)

REQUIRED_PROJECT_ENTRIES <- c(
  "main.R",
  "R",
  "data"
)

missing_project_entries <- REQUIRED_PROJECT_ENTRIES[
  !file.exists(
    file.path(PROJECT_ROOT, REQUIRED_PROJECT_ENTRIES)
  )
]

if (length(missing_project_entries) > 0L) {
  stop(
    "Invalid project root: missing required project entries: ",
    paste(missing_project_entries, collapse = ", "),
    "\nProject root: ",
    PROJECT_ROOT,
    call. = FALSE
  )
}

# ==========================================================
# 2. DIRECTORY STRUCTURE
# ==========================================================

# ----------------------------------------------------------
# Data directories
# ----------------------------------------------------------

DIR_DATA <- file.path(
  PROJECT_ROOT,
  "data"
)

DIR_RAW <- file.path(
  DIR_DATA,
  "raw"
)

DIR_INTERIM <- file.path(
  DIR_DATA,
  "interim"
)

DIR_PROCESSED <- file.path(
  DIR_DATA,
  "processed"
)

# ----------------------------------------------------------
# Results directories
# ----------------------------------------------------------

DIR_RESULTS <- file.path(
  PROJECT_ROOT,
  "results"
)

DIR_TABLES <- file.path(
  DIR_RESULTS,
  "tables"
)

DIR_TABLES_DESCRIPTIVE <- file.path(
  DIR_TABLES,
  "descriptive"
)

DIR_TABLES_RQ1 <- file.path(
  DIR_TABLES,
  "rq1"
)

DIR_TABLES_RQ2 <- file.path(
  DIR_TABLES,
  "rq2"
)

DIR_TABLES_RQ3 <- file.path(
  DIR_TABLES,
  "rq3"
)


DIR_FIGURES <- file.path(
  DIR_RESULTS,
  "figures"
)

DIR_FIGURES_RQ1 <- file.path(
  DIR_FIGURES,
  "rq1"
)

DIR_FIGURES_RQ2 <- file.path(
  DIR_FIGURES,
  "rq2"
)

DIR_FIGURES_RQ3 <- file.path(
  DIR_FIGURES,
  "rq3"
)


DIR_MODELS <- file.path(
  DIR_RESULTS,
  "models"
)

DIR_MODELS_RQ2 <- file.path(
  DIR_MODELS,
  "rq2"
)

DIR_MODELS_RQ3 <- file.path(
  DIR_MODELS,
  "rq3"
)

DIR_DIAGNOSTICS <- file.path(
  DIR_RESULTS,
  "diagnostics"
)


# ----------------------------------------------------------
# Report directories
# ----------------------------------------------------------

DIR_REPORTS <- file.path(
  PROJECT_ROOT,
  "reports"
)

DIR_REPORTS_METHODS <- file.path(
  DIR_REPORTS,
  "methods"
)

DIR_REPORTS_INTERMEDIATE <- file.path(
  DIR_REPORTS,
  "intermediate"
)

DIR_REPORTS_FINAL <- file.path(
  DIR_REPORTS,
  "final"
)


# ----------------------------------------------------------
# Data discovery
# ----------------------------------------------------------

DATA_DISCOVERY_ROOT <- DIR_RAW


# ----------------------------------------------------------
# Project directory initialization
# ----------------------------------------------------------

PROJECT_DIRECTORIES <- c(
  DIR_RAW,
  DIR_INTERIM,
  DIR_PROCESSED,

  DIR_TABLES_DESCRIPTIVE,
  DIR_TABLES_RQ1,
  DIR_TABLES_RQ2,
  DIR_TABLES_RQ3,

  DIR_FIGURES_RQ1,
  DIR_FIGURES_RQ2,
  DIR_FIGURES_RQ3,

  DIR_MODELS_RQ2,
  DIR_MODELS_RQ3,
  DIR_DIAGNOSTICS,

  DIR_REPORTS_METHODS,
  DIR_REPORTS_INTERMEDIATE,
  DIR_REPORTS_FINAL
)

initialize_project_directories <- function() {
  missing_directories <- PROJECT_DIRECTORIES[
    !dir.exists(PROJECT_DIRECTORIES)
  ]

  if (length(missing_directories) > 0L) {
    invisible(
      lapply(
        missing_directories,
        function(directory) {
          dir.create(
            directory,
            recursive = TRUE,
            showWarnings = FALSE
          )
        }
      )
    )
  }

  failed_directories <- PROJECT_DIRECTORIES[
    !dir.exists(PROJECT_DIRECTORIES)
  ]

  if (length(failed_directories) > 0L) {
    stop(
      "Failed to initialize project directories: ",
      paste(failed_directories, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(PROJECT_DIRECTORIES)
}

# ==========================================================
# 3. FILE DISCOVERY
# ==========================================================

EXCEL_FILE_PATTERN <- "\\.xlsx$"
EXCEL_TEMP_PATTERN <- "^~\\$"
RECURSIVE_DISCOVERY <- TRUE


# ==========================================================
# 4. TOPIC CLASSIFICATION
# ==========================================================

ANALYSIS_TOPIC <- "Bilangan Bulat"

TOPIC_ALIASES <- c(
  "Bilangan Bulat",
  "Bilbul"
)

TOPIC_PATTERN <- "(bilangan[ _-]*bulat|bilbul)"


# ==========================================================
# 5. ASSESSMENT CLASSIFICATION
# ==========================================================

ATTEMPT_LEVELS <- c(
  "Diagnostic",
  "Remedial"
)

DIAGNOSTIC_FILE_PATTERN <- "(diagnostik|diagnostic)"
REMEDIAL_FILE_PATTERN <- "remedial"


# ==========================================================
# 6. SOURCE METADATA
# ==========================================================

SOURCE_TYPE_LEVELS <- c(
  "school",
  "pilot"
)

METADATA_COLUMNS <- c(
  "source_type",
  "source_name",
  "school",
  "analysis_group",
  "topic"
)


# ==========================================================
# 7. DIAGNOSTIC IMPORT
# ==========================================================

DIAGNOSTIC_SHEET <- 1
DIAGNOSTIC_SKIP <- 4
DIAGNOSTIC_CLEAN_NAMES <- TRUE

DIAGNOSTIC_N_ITEMS <- 15L


# ==========================================================
# 8. REMEDIAL IMPORT
# ==========================================================

REMEDIAL_SHEET <- 1
REMEDIAL_CLEAN_NAMES <- FALSE
REMEDIAL_HEADER_ROWS <- 3
REMEDIAL_SKIP <- 8

REMEDIAL_N_SOAL <- 10L

REMEDIAL_PACKAGES <- c(
  "a",
  "b",
  "c"
)


# ==========================================================
# 9. ASSESSMENT RULES
# ==========================================================

KKM <- 75

EXPECTED_N_STUDENTS <- 468L

# Unanswered items are scored as incorrect when calculating
# package scores. The denominator remains fixed at 10 items.

UNANSWERED_COUNTS_AS_INCORRECT <- TRUE
PACKAGE_SCORE_DENOMINATOR <- REMEDIAL_N_SOAL


# ==========================================================
# 10. INTERMEDIATE DATASETS
# ==========================================================

INVENTORY_RDS <- file.path(
  DIR_INTERIM,
  "file_inventory.rds"
)

EXCLUDED_STUDENTS_RDS <- file.path(
  DIR_INTERIM,
  "excluded_ambiguous_student_records.rds"
)

STUDENT_ID_REGISTRY_RDS <- file.path(
  DIR_INTERIM,
  "student_id_registry.rds"
)

ADAPTIVE_AUDIT_RDS <- file.path(
  DIR_INTERIM,
  "adaptive_audit.rds"
)

TRANSFORMATION_LOG_RDS <- file.path(
  DIR_INTERIM,
  "data_transformation_log.rds"
)

ATTRITION_LOG_RDS <- file.path(
  DIR_INTERIM,
  "data_attrition_log.rds"
)


# ==========================================================
# 11. PROCESSED DATASETS
# ==========================================================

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

NORMALIZED_REMEDIAL_RDS <- file.path(
  DIR_PROCESSED,
  "normalized_remedial_audit.rds"
)

LONG_RDS <- file.path(
  DIR_PROCESSED,
  "long_data.rds"
)

ANALYSIS_RDS <- file.path(
  DIR_PROCESSED,
  "analysis_data.rds"
)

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
# 12. REPRODUCIBILITY
# ==========================================================

RANDOM_SEED <- 12345


# ==========================================================
# 13. STATISTICAL SETTINGS
# ==========================================================

ALPHA <- 0.05

GLMM_FAMILY <- stats::binomial(
  link = "logit"
)


# ==========================================================
# 14. VISUALIZATION SETTINGS
# ==========================================================

FIGURE_WIDTH <- 8
FIGURE_HEIGHT <- 6
FIGURE_DPI <- 300


# ==========================================================
# 15. REQUIRED PACKAGES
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
  "writexl",
  "DHARMa"
)


# ==========================================================
# 16. GLOBAL OPTIONS
# ==========================================================

options(
  scipen = 999,
  stringsAsFactors = FALSE,
  dplyr.summarise.inform = FALSE
)

set.seed(RANDOM_SEED)
