# ==========================================================
# 1. LOAD CONFIGURATION
# ==========================================================

# Establish project root from the current working directory.

PROJECT_ROOT <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (
  !file.exists(file.path(PROJECT_ROOT, "main.R")) ||
    !dir.exists(file.path(PROJECT_ROOT, "R"))
) {
  stop(
    "Please run main.R from the project root directory.",
    call. = FALSE
  )
}

source(
  file.path(
    PROJECT_ROOT,
    "R",
    "config.R"
  )
)

# Initialize project directory structure.

initialize_project_directories()


# ==========================================================
# 2. INSTALL & LOAD PACKAGES
# ==========================================================

missing_packages <- REQUIRED_PACKAGES[
  !vapply(REQUIRED_PACKAGES, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  install.packages(missing_packages)
}

invisible(lapply(REQUIRED_PACKAGES, function(package) {
  suppressPackageStartupMessages(
    library(package, character.only = TRUE)
  )
}))


# ==========================================================
# 3. LOAD FUNCTION MODULES
# ==========================================================

FUNCTION_MODULES <- c(
  "R/functions_import.R",
  "R/functions_validation.R",
  "R/functions_merge.R",
  "R/functions_audit.R",
  "R/functions_long.R",
  "R/functions_export.R",
  "R/analysis/functions_data_pipeline.R",
  "R/analysis/functions_analysis_preparation.R"
)

missing_modules <- FUNCTION_MODULES[
  !file.exists(FUNCTION_MODULES)
]

if (length(missing_modules) > 0L) {
  stop(
    "Function modules not found: ",
    paste(missing_modules, collapse = ", "),
    call. = FALSE
  )
}

invisible(lapply(FUNCTION_MODULES, source))


# ==========================================================
# 4. FILE INVENTORY
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("                FILE INVENTORY                    \n")
cat("==================================================\n")

inventory_result <- run_inventory_stage()

inventory <- inventory_result$inventory
inventory_validation <- inventory_result$validation


# ==========================================================
# 5. DATA IMPORT & INITIAL VALIDATION
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("             DATA IMPORT & VALIDATION              \n")
cat("==================================================\n")

import_result <- run_import_stage(
  inventory = inventory
)

diagnostic_data <- import_result$diagnostic
remedial_data <- import_result$remedial
import_validation <- import_result$validation


# ==========================================================
# 6. STUDENT IDENTITY RESOLUTION
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("           STUDENT IDENTITY RESOLUTION             \n")
cat("==================================================\n")

identity_result <- run_identity_stage(
  imported_data = list(diagnostic = diagnostic_data, remedial = remedial_data)
)

diagnostic_data <- identity_result$diagnostic
remedial_data <- identity_result$remedial
imported_data <- identity_result$imported_data

student_matching <- identity_result$matching
excluded_students <- identity_result$excluded
student_id_registry <- identity_result$registry


# ==========================================================
# 7. ADAPTIVE ASSESSMENT AUDIT & NORMALIZATION
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("       ADAPTIVE ASSESSMENT AUDIT & NORMALIZATION    \n")
cat("==================================================\n")

adaptive_audit <- run_adaptive_audit_stage(
  diagnostic_data = diagnostic_data,
  remedial_data = remedial_data
)


# ==========================================================
# 8. DATA MERGING
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("                  DATA MERGING                     \n")
cat("==================================================\n")

merge_result <- run_merge_stage(imported_data = imported_data)

master_data <- merge_result$master
merge_report <- merge_result$report


# ==========================================================
# 9. LONG DATA TRANSFORMATION & VALIDATION
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("       LONG DATA TRANSFORMATION & VALIDATION       \n")
cat("==================================================\n")

long_result <- run_long_stage(
  diagnostic_data = diagnostic_data,
  remedial_data = remedial_data,
  adaptive_audit = adaptive_audit
)

diagnostic_long <- long_result$diagnostic_long
remedial_long <- long_result$remedial_long
student_paired <- long_result$student_paired
long_validation <- long_result$validation

# ==========================================================
# 10. ANALYSIS DATASET PREPARATION
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("          ANALYSIS DATASET PREPARATION             \n")
cat("==================================================\n")

analysis_data <- prepare_analysis_datasets(
  student_paired = student_paired,
  remedial_long = remedial_long
)

rq1_dataset <- analysis_data$rq1_dataset
rq2_dataset <- analysis_data$rq2_dataset
analysis_attrition_log <- analysis_data$attrition_log

# ==========================================================
# 11. PIPELINE SUMMARY
# ==========================================================

cat("\n")
cat("==================================================\n")
cat("                PIPELINE SUMMARY                  \n")
cat("==================================================\n")

cat("\nData inventory:\n")
cat("  Files discovered:", nrow(inventory), "\n")

cat("\nImported datasets:\n")
cat("  Diagnostic:", nrow(diagnostic_data), "students\n")
cat("  Remedial:", nrow(remedial_data), "students\n")

cat("\nIdentity resolution:\n")
cat("  Unique students:", nrow(student_id_registry), "\n")
cat("  Excluded records:", nrow(excluded_students), "\n")

cat("\nAdaptive assessment:\n")
cat(
  "  Normalized Remedial observations:",
  sum(adaptive_audit$normalized_remedial$analysis_included),
  "\n"
)

cat("  Progression anomalies:", nrow(adaptive_audit$anomaly_audit), "\n")

cat("\nMaster dataset:\n")
cat("  Students:", nrow(master_data), "\n")

cat("\nLong datasets:\n")
cat("  Diagnostic:", nrow(diagnostic_long), "observations\n")
cat("  Remedial:", nrow(remedial_long), "observations\n")
cat("  Student paired:", nrow(student_paired), "students\n")

cat("\nAnalysis datasets:\n")

cat("  RQ1:", nrow(rq1_dataset), "observations\n")
cat("  RQ2:", nrow(rq2_dataset), "observations\n")
cat("  Attrition records:", nrow(analysis_attrition_log), "\n")

cat("\n")
cat("==================================================\n")
cat("             DATA PIPELINE COMPLETED              \n")
cat("==================================================\n")
