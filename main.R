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

source(file.path(PROJECT_ROOT, "R", "core", "config.R"))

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
  "R/core/functions_audit.R",
  "R/core/functions_export.R",
  "R/core/functions_import.R",
  "R/core/functions_long.R",
  "R/core/functions_merge.R",
  "R/core/functions_statistics.R",
  "R/core/functions_validation.R",
  "R/analysis/functions_analysis_common.R",
  "R/analysis/functions_export_rq1.R",
  "R/analysis/functions_export_rq2_rq3.R",
  "R/analysis/functions_pipeline.R",
  "R/analysis/functions_pipeline_audit.R",
  "R/analysis/functions_preparation.R",
  "R/analysis/functions_rq1.R",
  "R/analysis/functions_rq2.R",
  "R/analysis/functions_rq3.R",
  "R/analysis/functions_visualization_rq1.R",
  "R/analysis/functions_visualization_rq2.R",
  "R/analysis/functions_visualization_rq3.R",
  "R/models/functions_model_common.R",
  "R/models/functions_model_rq2.R",
  "R/models/functions_model_rq3.R"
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

validate_raw_data_directory()

pipeline_audit <- new_pipeline_audit()

# Continue pipeline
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

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "file_inventory",
  dataset = "source_files",
  input_artifact = "data/raw/",
  output_artifact = "file_inventory",
  output_data = inventory,
  unit = "file",
  function_name = "run_inventory_stage"
)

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

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "import_validation",
  dataset = "Diagnostic",
  input_artifact = "READY Diagnostic Excel files",
  output_artifact = "diagnostic_imported",
  output_data = diagnostic_data,
  unit = "student_record",
  function_name = "run_import_stage"
)

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "import_validation",
  dataset = "Remedial",
  input_artifact = "READY Remedial Excel files",
  output_artifact = "remedial_imported",
  output_data = remedial_data,
  unit = "student_record",
  function_name = "run_import_stage"
)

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

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "identity_resolution",
  dataset = "Diagnostic",
  input_artifact = "diagnostic_imported",
  output_artifact = "diagnostic_with_student_id",
  input_data = import_result$diagnostic,
  output_data = diagnostic_data,
  unit = "student_record",
  function_name = "run_identity_stage"
)

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "identity_resolution",
  dataset = "Remedial",
  input_artifact = "remedial_imported",
  output_artifact = "remedial_with_student_id",
  input_data = import_result$remedial,
  output_data = remedial_data,
  unit = "student_record",
  function_name = "run_identity_stage"
)

identity_ids <- if (nrow(excluded_students) > 0L) {
  paste(
    excluded_students$dataset,
    excluded_students$source_type,
    excluded_students$source_name,
    excluded_students$analysis_group,
    excluded_students$student_name_key,
    sep = "|"
  )
} else {
  character()
}

pipeline_audit <- record_pipeline_attrition(
  audit = pipeline_audit,
  attrition_id = "AT_IDENTITY_001",
  stage = "identity_resolution",
  dataset = "Diagnostic and Remedial source records",
  criterion = "Ambiguous student identity",
  rationale = "Records with ambiguous identity keys are excluded before persistent student IDs are assigned.",
  observations_before = nrow(import_result$diagnostic) +
    nrow(import_result$remedial),
  observations_after = nrow(diagnostic_data) + nrow(remedial_data),
  unit = "source_record",
  affected_ids = identity_ids
)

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

pipeline_audit <- adapt_existing_adaptive_logs(
  audit = pipeline_audit,
  adaptive_audit = adaptive_audit
)

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "adaptive_audit",
  dataset = "normalized_remedial",
  input_artifact = "remedial_with_student_id",
  output_artifact = "normalized_remedial_audit",
  input_data = remedial_data,
  output_data = adaptive_audit$normalized_remedial,
  unit = "response",
  function_name = "run_adaptive_audit_stage"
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

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "merge",
  dataset = "master_data",
  input_artifact = "diagnostic_with_student_id + remedial_with_student_id",
  output_artifact = "master_data",
  input_data = diagnostic_data,
  output_data = master_data,
  unit = "student",
  function_name = "run_merge_stage",
  notes = "One-to-one merge by student_id."
)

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

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "long_transformation",
  dataset = "diagnostic_long",
  input_artifact = "diagnostic_with_student_id",
  output_artifact = "diagnostic_long",
  input_data = diagnostic_data,
  output_data = diagnostic_long,
  unit = "student_item",
  function_name = "build_diagnostic_long"
)

pipeline_audit <- record_pipeline_transformation(
  audit = pipeline_audit,
  transformation_id = "TR_LONG_001",
  stage = "long_transformation",
  dataset = "diagnostic_long",
  transformation = "Wide-to-long Diagnostic item transformation",
  rule = "One record per student and Diagnostic item.",
  input_data = diagnostic_data,
  output_data = diagnostic_long,
  unit = "student_item"
)

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "long_transformation",
  dataset = "remedial_long",
  input_artifact = "normalized_remedial_audit",
  output_artifact = "remedial_long",
  input_data = adaptive_audit$normalized_remedial,
  output_data = remedial_long,
  unit = "student_package_item",
  function_name = "build_remedial_long"
)

pipeline_audit <- record_pipeline_transformation(
  audit = pipeline_audit,
  transformation_id = "TR_LONG_002",
  stage = "long_transformation",
  dataset = "remedial_long",
  transformation = "Remedial item-level long transformation",
  rule = "One record per student, package, and item.",
  input_data = adaptive_audit$normalized_remedial,
  output_data = remedial_long,
  unit = "student_package_item"
)

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "long_transformation",
  dataset = "student_paired",
  input_artifact = "adaptive_audit + diagnostic data",
  output_artifact = "student_paired",
  output_data = student_paired,
  unit = "student",
  function_name = "build_student_paired"
)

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

# Final common analysis population: 232 students
valid_student_ids <- setdiff(
  analysis_data$valid_student_ids,
  "STU_0122"
)

# RQ1 dataset
rq1_dataset <- analysis_data$rq1_candidate_dataset |>
  dplyr::filter(student_id %in% valid_student_ids)

# RQ2 source data
remedial_long_analysis <- analysis_data$remedial_long |>
  dplyr::filter(student_id %in% valid_student_ids)

# RQ2 dataset
rq2_dataset <- prepare_rq2_dataset(
  remedial_long = remedial_long_analysis
)

# Analysis attrition log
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

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "analysis_preparation",
  dataset = "rq1_dataset",
  input_artifact = "student_paired",
  output_artifact = "rq1_analysis_dataset",
  input_data = student_paired,
  output_data = rq1_dataset,
  unit = "student",
  function_name = "prepare_rq1_dataset"
)

pipeline_audit <- record_pipeline_stage(
  audit = pipeline_audit,
  stage = "analysis_preparation",
  dataset = "rq2_dataset",
  input_artifact = "remedial_long",
  output_artifact = "rq2_model_dataset",
  input_data = remedial_long,
  output_data = rq2_dataset,
  unit = "response",
  function_name = "prepare_rq2_dataset"
)

pipeline_audit <- record_analysis_attrition(
  audit = pipeline_audit,
  student_paired = student_paired,
  remedial_long = remedial_long,
  rq1_dataset = rq1_dataset,
  rq2_dataset = rq2_dataset
)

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

pipeline_audit_export_paths <- export_pipeline_audit(
  audit = pipeline_audit,
  output_dir = DIR_INTERIM
)

cat("\nPipeline audit logs exported:\n")
cat("  Provenance: ", pipeline_audit_export_paths$provenance, "\n", sep = "")
cat(
  "  Transformation: ",
  pipeline_audit_export_paths$transformation,
  "\n",
  sep = ""
)
cat("  Attrition: ", pipeline_audit_export_paths$attrition, "\n", sep = "")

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
  saved_descriptive_results$analysis$rq1_dimensions$n_observations == 232,
  saved_descriptive_results$analysis$rq2_dimensions$n_observations == 4628,
  nrow(saved_descriptive_results$analysis$analysis_attrition) == 19,
  saved_descriptive_results$analysis$rq1_pair_inclusion$n_source_pairs == 232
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

required_model_results <- c("rq1", "rq2", "rq3")

missing_model_results <- setdiff(
  required_model_results,
  names(model_results)
)

if (length(missing_model_results) > 0L) {
  stop(
    "Missing model results: ",
    paste(missing_model_results, collapse = ", "),
    call. = FALSE
  )
}

cat("--------------------------------------------------\n")
cat("                  RQ1 EXPORT                       \n")
cat("--------------------------------------------------\n")

rq1_export_paths <- export_rq1_results(
  model_results$rq1,
  DIR_TABLES_RQ1
)

cat("\nRQ1 statistical results exported.\n")

cat("--------------------------------------------------\n")
cat("              RQ1 VISUALIZATION                    \n")
cat("--------------------------------------------------\n")

RQ1_FIGURE_DIR <- file.path(DIR_FIGURES, "rq1")

student_paired_analysis <- student_paired |>
  dplyr::filter(student_id %in% valid_student_ids)

rq1_visualization_results <- export_rq1_visualizations(
  rq1_dataset = rq1_dataset,
  student_paired = student_paired_analysis,
  rq1_results = model_results$rq1,
  output_dir = RQ1_FIGURE_DIR
)

cat("\nRQ1 visualizations exported.\n")

cat("\n")
cat("--------------------------------------------------\n")
cat("              RQ2 VISUALIZATION                    \n")
cat("--------------------------------------------------\n")

RQ2_FIGURE_DIR <- file.path(DIR_FIGURES, "rq2")

rq2_visualization_results <- export_rq2_visualizations(
  rq2_results = model_results$rq2,
  output_dir = RQ2_FIGURE_DIR
)

cat("\nRQ2 visualizations exported.\n")

cat("\n")
cat("--------------------------------------------------\n")
cat("              RQ3 VISUALIZATION                    \n")
cat("--------------------------------------------------\n")

RQ3_FIGURE_DIR <- file.path(DIR_FIGURES, "rq3")

rq3_visualization_results <- export_rq3_visualizations(
  rq3_results = model_results$rq3,
  output_dir = RQ3_FIGURE_DIR
)

cat("\nRQ3 visualizations exported.\n")

cat("\n")
cat("--------------------------------------------------\n")
cat("              RQ2 AND RQ3 EXPORT                   \n")
cat("--------------------------------------------------\n")

export_rds(
  model_results$rq2,
  file.path(DIR_MODELS_RQ2, "rq2_results.rds")
)

export_rds(
  model_results$rq3,
  file.path(DIR_MODELS_RQ3, "rq3_results.rds")
)

rq2_rq3_validation_export <- export_rq2_rq3_results(
  model_results = model_results
)

cat("\nRQ2 and RQ3 results exported.\n")

cat("\n")
cat("RQ1: Paired t-test\n")
print(model_results$rq1$paired_t_test)

cat("\nRQ1: Trajectory summary\n")
print(model_results$rq1$trajectories$summary)

cat("\nRQ2: Odds ratios\n")
print(model_results$rq2$odds_ratios)

cat("\nRQ3: Intraclass correlation coefficient\n")
print(model_results$rq3$icc)

cat("\nSTATISTICAL MODEL ANALYSIS COMPLETED\n")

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


cat("\n")
cat("==================================================\n")
cat("             COMPOSSING FINAL REPORT              \n")
cat("==================================================\n")

rmarkdown::render(
  "reports/report_hierarchical.Rmd",
  output_file = "../reports/Hierarchical_Report.pdf"
)

cat("==================================================\n")
cat("              FINAL REPORT COMPLETED              \n")
cat("==================================================\n")
