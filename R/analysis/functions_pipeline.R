# ============================================================
# DATA PIPELINE
# ============================================================

# 1. INVENTORY STAGE ------------------------------------------

run_inventory_stage <- function() {
  inventory <- build_file_inventory()

  save_file_inventory(inventory)

  inventory_summary <- summarize_file_inventory(
    inventory
  )

  inventory_check <- check_inventory_completeness(
    inventory
  )

  list(
    inventory = inventory,
    summary = inventory_summary,
    validation = inventory_check
  )
}

# 2. IMPORT STAGE ---------------------------------------------

run_import_stage <- function(inventory) {
  imported_data <- import_inventory_data(inventory)

  diagnostic_data <- imported_data$diagnostic
  remedial_data <- imported_data$remedial

  if (is.null(diagnostic_data) || nrow(diagnostic_data) == 0) {
    stop("Diagnostic dataset is empty.")
  }

  if (is.null(remedial_data) || nrow(remedial_data) == 0) {
    stop("Remedial dataset is empty.")
  }

  validate_imported_datasets(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data
  )

  import_validation <- generate_import_validation_report(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data
  )

  cat("\nImport validation completed.\n")

  if (!is.null(import_validation$missingness)) {
    print(import_validation$missingness)
  }

  if (!is.null(import_validation$duplicates)) {
    print(import_validation$duplicates)
  }

  if (!is.null(import_validation$metadata)) {
    print(import_validation$metadata)
  }

  list(
    diagnostic = diagnostic_data,
    remedial = remedial_data,
    validation = import_validation
  )
}


# 3. IDENTITY RESOLUTION STAGE --------------------------------

run_identity_stage <- function(imported_data) {
  diagnostic_data <- imported_data$diagnostic
  remedial_data <- imported_data$remedial

  student_matching <- summarize_student_matching(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data
  )

  print(student_matching$summary)

  student_identity_cases <- inspect_student_identity_cases(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data,
    student_matching = student_matching
  )

  print(student_identity_cases)

  cleaned_data <- exclude_ambiguous_students(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data,
    student_matching = student_matching,
    expected_students = EXPECTED_N_STUDENTS
  )

  diagnostic_data <- cleaned_data$diagnostic
  remedial_data <- cleaned_data$remedial

  dir.create(
    DIR_INTERIM,
    recursive = TRUE,
    showWarnings = FALSE
  )

  saveRDS(
    cleaned_data$excluded,
    file.path(DIR_INTERIM, "excluded_ambiguous_student_records.rds")
  )

  cat("\nFinal cohort after identity resolution:\n")
  cat("Diagnostic:", nrow(diagnostic_data), "\n")
  cat("Remedial:", nrow(remedial_data), "\n")
  cat("Excluded records:", nrow(cleaned_data$excluded), "\n")

  if (
    nrow(diagnostic_data) != EXPECTED_N_STUDENTS ||
      nrow(remedial_data) != EXPECTED_N_STUDENTS
  ) {
    stop("Unexpected cohort size after identity resolution.")
  }

  student_registry <- build_student_id_registry(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data,
    registry_path = STUDENT_ID_REGISTRY_RDS,
    expected_students = EXPECTED_N_STUDENTS
  )

  diagnostic_data <- assign_student_id(
    diagnostic_data,
    student_registry,
    dataset_name = "Diagnostic"
  )

  remedial_data <- assign_student_id(
    remedial_data,
    student_registry,
    dataset_name = "Remedial"
  )

  diagnostic_check <- validate_student_id(diagnostic_data)
  remedial_check <- validate_student_id(remedial_data)

  if (
    diagnostic_check$missing_student_id > 0 ||
      remedial_check$missing_student_id > 0
  ) {
    stop("Missing student_id detected.")
  }

  if (
    diagnostic_check$duplicate_id > 0 ||
      remedial_check$duplicate_id > 0
  ) {
    stop("Duplicate student_id detected.")
  }

  if (
    diagnostic_check$n_unique_students != EXPECTED_N_STUDENTS ||
      remedial_check$n_unique_students != EXPECTED_N_STUDENTS
  ) {
    stop("Unexpected number of unique student IDs.")
  }

  if (
    !setequal(
      diagnostic_data$student_id,
      remedial_data$student_id
    )
  ) {
    stop("Diagnostic and Remedial student IDs do not match.")
  }

  saveRDS(student_registry, STUDENT_ID_REGISTRY_RDS)

  imported_data <- list(
    diagnostic = diagnostic_data,
    remedial = remedial_data
  )

  cat("Student ID registry validation: PASSED\n")
  list(
    imported_data = imported_data,
    diagnostic = diagnostic_data,
    remedial = remedial_data,
    matching = student_matching,
    identity_cases = student_identity_cases,
    excluded = cleaned_data$excluded,
    registry = student_registry
  )
}


# 4. ADAPTIVE AUDIT STAGE -------------------------------------

run_adaptive_audit_stage <- function(
  diagnostic_data,
  remedial_data
) {
  adaptive_audit <- run_adaptive_audit(
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data,
    kkm = KKM
  )

  # Validate anomalous progression cases
  expected_anomaly_ids <- c(
    "STU_0021",
    "STU_0027",
    "STU_0028",
    "STU_0029",
    "STU_0087",
    "STU_0098",
    "STU_0129",
    "STU_0188",
    "STU_0226",
    "STU_0246",
    "STU_0254"
  )

  observed_anomaly_ids <- sort(unique(
    adaptive_audit$anomaly_audit$student_id
  ))

  if (
    !identical(
      observed_anomaly_ids,
      sort(expected_anomaly_ids)
    )
  ) {
    stop("Adaptive progression anomaly IDs do not match expected records.")
  }

  if (nrow(adaptive_audit$anomaly_audit) != 11L) {
    stop("Unexpected number of adaptive progression anomalies.")
  }

  if (nrow(adaptive_audit$transformation_log) != 1L) {
    stop("Unexpected transformation log structure.")
  }

  if (adaptive_audit$transformation_log$affected_cells[1] != 220L) {
    stop("Unexpected number of affected package cells.")
  }

  if (nrow(adaptive_audit$attrition_log) != 1L) {
    stop("Unexpected attrition log structure.")
  }

  if (adaptive_audit$attrition_log$observations_excluded[1] != 26L) {
    stop("Unexpected number of excluded remedial observations.")
  }

  # Ensure raw responses remain preserved
  if (
    !isTRUE(all.equal(
      adaptive_audit$normalized_remedial$correctness_raw,
      adaptive_audit$normalized_remedial$correctness
    ))
  ) {
    stop("Raw remedial response values were not preserved.")
  }

  # Save audit artifacts
  dir.create(
    DIR_INTERIM,
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    DIR_PROCESSED,
    recursive = TRUE,
    showWarnings = FALSE
  )

  saveRDS(
    adaptive_audit,
    file.path(DIR_INTERIM, "adaptive_audit.rds")
  )

  saveRDS(
    adaptive_audit$normalized_remedial,
    file.path(DIR_PROCESSED, "normalized_remedial_audit.rds")
  )

  saveRDS(
    adaptive_audit$transformation_log,
    file.path(DIR_INTERIM, "data_transformation_log.rds")
  )

  saveRDS(
    adaptive_audit$attrition_log,
    file.path(DIR_INTERIM, "data_attrition_log.rds")
  )

  cat("Adaptive audit validation: PASSED\n")

  adaptive_audit
}


# 5. MERGE STAGE ----------------------------------------------

run_merge_stage <- function(imported_data) {
  save_imported_datasets(imported_data)

  merged_data <- merge_all(
    data_raw = imported_data,
    topic_filter = ANALYSIS_TOPIC
  )

  master_data <- merged_data$master
  merge_report <- merged_data$report

  print(merge_report)

  if (
    merge_report$missing_student_id != 0 ||
      merge_report$duplicate_id != 0 ||
      merge_report$n_rows != EXPECTED_N_STUDENTS ||
      merge_report$n_unique_students != EXPECTED_N_STUDENTS
  ) {
    stop("Master dataset validation failed.")
  }

  saveRDS(master_data, MASTER_RDS)

  cat("Master dataset validation: PASSED\n")

  list(
    master = master_data,
    report = merge_report
  )
}


# 6. LONG DATA TRANSFORMATION STAGE ---------------------------

run_long_stage <- function(
  diagnostic_data,
  remedial_data,
  adaptive_audit
) {
  diagnostic_long <- build_diagnostic_long(
    diagnostic_data = diagnostic_data,
    diagnostic_eligibility = adaptive_audit$eligibility
  )

  remedial_long <- build_remedial_long(
    remedial_data = remedial_data,
    normalized_remedial = adaptive_audit$normalized_remedial,
    diagnostic_eligibility = adaptive_audit$eligibility,
    diagnostic_data = diagnostic_data
  )

  student_paired <- build_student_paired(
    diagnostic_eligibility = adaptive_audit$eligibility,
    package_score_wide = adaptive_audit$package_score_wide,
    progression = adaptive_audit$progression,
    normalized_remedial = adaptive_audit$normalized_remedial,
    diagnostic_data = diagnostic_data,
    remedial_data = remedial_data
  )

  long_validation <- validate_long_datasets(
    diagnostic_long = diagnostic_long,
    remedial_long = remedial_long,
    student_paired = student_paired
  )

  print(long_validation)

  saveRDS(diagnostic_long, DIAGNOSTIC_LONG_RDS)
  saveRDS(remedial_long, REMEDIAL_LONG_RDS)
  saveRDS(student_paired, STUDENT_PAIRED_RDS)

  cat("Long dataset validation completed.\n")

  list(
    diagnostic_long = diagnostic_long,
    remedial_long = remedial_long,
    student_paired = student_paired,
    validation = long_validation
  )
}
