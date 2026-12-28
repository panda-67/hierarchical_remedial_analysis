# ==========================================================
# 1. LOAD CONFIGURATION
# ==========================================================
PROJECT_ROOT <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (
  !file.exists(file.path(PROJECT_ROOT, "main.R")) ||
    !dir.exists(file.path(PROJECT_ROOT, "R"))
) {
  stop("Please run main.R from the project root directory.", call. = FALSE)
}

source(file.path(PROJECT_ROOT, "R", "config.R"))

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
  "R/functions_statistics.R",
  "R/analysis/functions_pipeline.R",
  "R/analysis/functions_preparation.R",
  "R/models/functions_model_common.R",
  "R/models/functions_model_rq2.R",
  "R/models/functions_model_rq3.R",
  "R/analysis/functions_analysis_common.R",
  "R/analysis/functions_rq1.R",
  "R/analysis/functions_rq2.R",
  "R/analysis/functions_rq3.R"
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
inventory_summary <- inventory_result$summary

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
student_identity_cases <- identity_result$identity_cases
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

# RQ1 dataset
rq1_export_paths <- export_dataset(
  data = rq1_dataset,
  name = "rq1_analysis_dataset",
  folder = DIR_PROCESSED
)

# RQ2 dataset
rq2_export_paths <- export_dataset(
  data = rq2_dataset,
  name = "rq2_model_dataset",
  folder = DIR_PROCESSED
)

# Analysis attrition log
attrition_export_paths <- export_dataset(
  data = analysis_attrition_log,
  name = "analysis_attrition_log",
  folder = DIR_DIAGNOSTICS
)

cat("\nExported analysis datasets:\n")

cat("  RQ1 RDS: ", rq1_export_paths$rds, "\n", sep = "")
cat("  RQ1 CSV: ", rq1_export_paths$csv, "\n", sep = "")

cat("  RQ2 RDS: ", rq2_export_paths$rds, "\n", sep = "")
cat("  RQ2 CSV: ", rq2_export_paths$csv, "\n", sep = "")

cat("  Attrition RDS: ", attrition_export_paths$rds, "\n", sep = "")
cat("  Attrition CSV: ", attrition_export_paths$csv, "\n", sep = "")

cat("\nAnalysis dataset export completed.")

# Validate exported RQ dataset

export_validation <- validate_analysis_exports(
  rq1_dataset = rq1_dataset,
  rq2_dataset = rq2_dataset,
  analysis_attrition_log = analysis_attrition_log,
  rq1_export_paths = rq1_export_paths,
  rq2_export_paths = rq2_export_paths,
  attrition_export_paths = attrition_export_paths
)

cat("\nExport validation summary:\n")
print(export_validation)

cat("\nAll exported datasets passed validation.\n")

############################################################
# STAGE 11 : DESCRIPTIVE STATISTICS
############################################################

cat("\n")
cat("=====================================================\n")
cat("             DESCRIPTIVE STATISTICS\n")
cat("=====================================================\n")

# 1. Dataset dimensions across the pipeline ----------------

dataset_dimensions <- tibble::tibble(
  dataset = c(
    "Diagnostic imported",
    "Remedial imported",
    "Diagnostic cleaned",
    "Remedial cleaned",
    "Master data",
    "Diagnostic long",
    "Remedial long",
    "Student paired",
    "RQ1",
    "RQ2"
  ),
  n_rows = c(
    nrow(import_result$diagnostic),
    nrow(import_result$remedial),
    nrow(diagnostic_data),
    nrow(remedial_data),
    nrow(master_data),
    nrow(diagnostic_long),
    nrow(remedial_long),
    nrow(student_paired),
    nrow(rq1_dataset),
    nrow(rq2_dataset)
  )
)

cat("\nDataset dimensions:\n")
print(dataset_dimensions, n = Inf)

# 2. Build descriptive results -------------------------------

descriptive_results <- build_descriptive_results(
  inventory = inventory,
  inventory_summary = inventory_summary,
  inventory_validation = inventory_validation,

  diagnostic_data = diagnostic_data,
  remedial_data = remedial_data,
  import_validation = import_validation,

  student_matching = student_matching,
  student_identity_cases = student_identity_cases,
  excluded_students = excluded_students,
  student_id_registry = student_id_registry,

  adaptive_audit = adaptive_audit,

  master_data = master_data,
  diagnostic_long = diagnostic_long,
  remedial_long = remedial_long,
  student_paired = student_paired,

  dataset_dimensions = dataset_dimensions,
  merge_report = merge_report,
  long_validation = long_validation,

  rq1_dataset = rq1_dataset,
  rq2_dataset = rq2_dataset,
  analysis_attrition_log = analysis_attrition_log
)

# 3. Save descriptive results --------------------------------

descriptive_results_path <- file.path(
  DIR_TABLES_DESCRIPTIVE,
  "descriptive_results.rds"
)

export_rds(
  descriptive_results,
  descriptive_results_path
)

# 4. Validate output -----------------------------------------

if (!file.exists(descriptive_results_path)) {
  stop(
    "Descriptive results file was not created.",
    call. = FALSE
  )
}

saved_descriptive_results <- readRDS(
  descriptive_results_path
)

if (
  !identical(
    names(saved_descriptive_results),
    names(descriptive_results)
  )
) {
  stop(
    "Saved descriptive results structure does not match the original object.",
    call. = FALSE
  )
}

# Validate critical analysis dimensions
stopifnot(
  saved_descriptive_results$analysis$rq1_dimensions$n_observations == 308,
  saved_descriptive_results$analysis$rq2_dimensions$n_observations == 5299
)

cat("\nDescriptive results integrity validation passed.\n")

# 5. Completion report ---------------------------------------

cat("\nDescriptive results saved successfully:\n")
cat(descriptive_results_path, "\n")

cat("\nAvailable sections:\n")
print(names(descriptive_results))

cat("\nDESCRIPTIVE STATISTICS COMPLETED\n")
cat("\n")

# ==========================================================
# STAGE 12 : STATISTICAL MODEL ANALYSIS (RQ1 - RQ3)
# ==========================================================

cat("==================================================\n")
cat("           STATISTICAL MODEL ANALYSIS             \n")
cat("==================================================\n")

set.seed(RANDOM_SEED)

model_results <- run_model_analysis(
  rq1_dataset = rq1_dataset,
  rq2_dataset = rq2_dataset
)

export_rds(model_results$rq1, file.path(DIR_TABLES_RQ1, "rq1_results.rds"))
export_rds(model_results$rq2, file.path(DIR_MODELS_RQ2, "rq2_results.rds"))
export_rds(model_results$rq3, file.path(DIR_MODELS_RQ3, "rq3_results.rds"))

print(model_results$rq1$paired_t_test)
print(model_results$rq1$trajectories$summary)
print(model_results$rq2$odds_ratios)
print(model_results$rq3$icc)

# ==========================================================
# 13. PIPELINE SUMMARY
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
