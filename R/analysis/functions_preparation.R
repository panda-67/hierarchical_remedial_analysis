############################################################
# FUNCTIONS : ANALYSIS DATA PREPARATION
############################################################

# 1. Required Columns ------------------------------------------------------

validate_required_columns <- function(
  data,
  required_columns,
  object_name
) {
  missing_columns <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_columns) > 0) {
    stop(
      sprintf(
        "Object '%s' is missing required columns: %s",
        object_name,
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# 2. RQ1 : Paired Diagnostic and Terminal Remedial -------------------------

prepare_rq1_dataset <- function(student_paired) {
  required_columns <- c(
    "student_id",
    "diagnostic_score",
    "remedial_score_source",
    "remedial_score_source_raw",
    "trajectory_source"
  )

  validate_required_columns(
    data = student_paired,
    required_columns = required_columns,
    object_name = "student_paired"
  )

  if (anyDuplicated(student_paired$student_id)) {
    stop("Duplicate student_id in student_paired.")
  }

  if (
    any(
      student_paired$remedial_score_source < 0 |
        student_paired$remedial_score_source > 100,
      na.rm = TRUE
    )
  ) {
    stop("Source Remedial score outside valid range.")
  }

  rq1_dataset <- student_paired |>
    dplyr::mutate(
      score_change_source = remedial_score_source - diagnostic_score,

      pair_included_source = !is.na(diagnostic_score) &
        !is.na(remedial_score_source) &
        !is.na(score_change_source),

      pair_exclusion_reason_source = dplyr::case_when(
        is.na(diagnostic_score) &
          is.na(remedial_score_source) ~
          "Missing Diagnostic and source Remedial score",

        is.na(diagnostic_score) ~
          "Missing Diagnostic score",

        is.na(remedial_score_source) ~
          "Missing source Remedial score",

        TRUE ~ NA_character_
      )
    ) |>
    dplyr::transmute(
      student_id,
      diagnostic_score,
      remedial_score_source_raw,
      remedial_score_source,
      score_change_source,
      pair_included_source,
      pair_exclusion_reason_source,
      trajectory_source
    )

  if (nrow(rq1_dataset) == 0L) {
    stop("RQ1 dataset is empty.")
  }

  if (anyDuplicated(rq1_dataset$student_id)) {
    stop("Duplicate student_id in RQ1 dataset.")
  }

  expected_change <- (rq1_dataset$remedial_score_source -
    rq1_dataset$diagnostic_score)

  valid_pairs <- !is.na(expected_change)

  if (
    !isTRUE(all.equal(
      rq1_dataset$score_change_source[valid_pairs],
      expected_change[valid_pairs],
      tolerance = 1e-10
    ))
  ) {
    stop("Invalid source score change calculation.")
  }

  rq1_dataset
}

prepare_rq1_visualization_data <- function(rq1_dataset) {
  required_columns <- c(
    "student_id",
    "diagnostic_score",
    "remedial_score_source",
    "score_change_source",
    "pair_included_source"
  )

  validate_required_columns(
    data = rq1_dataset,
    required_columns = required_columns,
    object_name = "rq1_dataset"
  )

  if (anyDuplicated(rq1_dataset$student_id) > 0) {
    stop(
      "rq1_dataset contains duplicated student_id values.",
      call. = FALSE
    )
  }

  comparison_data <- rq1_dataset |>
    dplyr::filter(
      pair_included_source %in% TRUE
    ) |>
    dplyr::transmute(
      student_id,
      diagnostic_score,
      remedial_score_source,
      score_change_source
    )

  if (nrow(comparison_data) == 0L) {
    stop(
      "No valid paired observations are available for RQ1.",
      call. = FALSE
    )
  }

  comparison_long <- comparison_data |>
    tidyr::pivot_longer(
      cols = c(
        diagnostic_score,
        remedial_score_source
      ),
      names_to = "assessment",
      values_to = "score"
    ) |>
    dplyr::mutate(
      assessment = factor(
        assessment,
        levels = c(
          "diagnostic_score",
          "remedial_score_source"
        ),
        labels = c(
          "Diagnostic",
          "Remedial"
        )
      )
    )

  comparison_summary <- comparison_long |>
    dplyr::group_by(assessment) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean = mean(score),
      sd = stats::sd(score),
      se = sd / sqrt(n),
      ci_low = mean -
        stats::qt(0.975, df = n - 1) * se,
      ci_high = mean +
        stats::qt(0.975, df = n - 1) * se,
      .groups = "drop"
    )

  if (any(comparison_long$score < 0 | comparison_long$score > 100)) {
    stop(
      "RQ1 scores contain values outside the 0-100 range.",
      call. = FALSE
    )
  }

  if (
    nrow(comparison_data) != sum(rq1_dataset$pair_included_source %in% TRUE)
  ) {
    stop(
      "RQ1 comparison size does not match valid source pairs.",
      call. = FALSE
    )
  }

  list(
    comparison = comparison_data,
    comparison_long = comparison_long,
    comparison_summary = comparison_summary
  )
}

# 3. RQ2 : Item-Level GLMM Dataset -----------------------------------------

prepare_rq2_dataset <- function(remedial_long) {
  required_columns <- c(
    "student_id",
    "item",
    "package",
    "response",
    "response_status",
    "correctness_analysis",
    "analysis_included",
    "analysis_exclusion_reason",
    "diagnostic_score",
    "duration_diagnostic_seconds",
    "duration_item_seconds"
  )

  validate_required_columns(
    data = remedial_long,
    required_columns = required_columns,
    object_name = "remedial_long"
  )

  # Stage 1: Existing analysis inclusion criteria

  rq2_initial <- remedial_long |>
    dplyr::filter(
      .data$analysis_included %in% TRUE
    )

  # Stage 2: Complete-case criteria for RQ2

  rq2_dataset <- rq2_initial |>
    dplyr::filter(
      !is.na(.data$correctness_analysis),
      !is.na(.data$diagnostic_score),
      !is.na(.data$duration_diagnostic_seconds),
      !is.na(.data$duration_item_seconds)
    ) |>
    dplyr::transmute(
      student_id = .data$student_id,
      item = .data$item,
      package = .data$package,
      response = .data$response,
      response_status = .data$response_status,
      correctness = .data$correctness_analysis,
      diagnostic_score = .data$diagnostic_score,
      duration_diagnostic_seconds = .data$duration_diagnostic_seconds,
      duration_item_seconds = .data$duration_item_seconds
    )

  if (nrow(rq2_dataset) == 0) {
    stop(
      "RQ2 dataset is empty after applying complete-case criteria.",
      call. = FALSE
    )
  }

  # Check unique student-package-item observations

  if (
    anyDuplicated(
      rq2_dataset[c("student_id", "package", "item")]
    )
  ) {
    stop(
      paste(
        "Duplicate student-package-item observations",
        "detected in rq2_dataset."
      ),
      call. = FALSE
    )
  }

  # Check binary outcome

  if (!all(rq2_dataset$correctness %in% c(0L, 1L))) {
    stop(
      "RQ2 outcome contains values other than binary 0 and 1.",
      call. = FALSE
    )
  }

  # Check finite predictors

  predictor_columns <- c(
    "diagnostic_score",
    "duration_diagnostic_seconds",
    "duration_item_seconds"
  )

  predictors_are_finite <- vapply(
    rq2_dataset[predictor_columns],
    function(x) all(is.finite(x)),
    logical(1)
  )

  if (!all(predictors_are_finite)) {
    stop(
      "Non-finite predictor values detected in rq2_dataset.",
      call. = FALSE
    )
  }

  rq2_dataset
}


# 4. Analysis Attrition Log -------------------------------------------------

build_analysis_attrition_log <- function(
  student_paired,
  remedial_long,
  rq1_dataset,
  rq2_dataset
) {
  # RQ1 --------------------------------------------------------------------

  rq1_input_n <- nrow(student_paired)

  rq1_available_n <- sum(!is.na(rq1_dataset$remedial_score_source))

  rq1_final_n <- sum(rq1_dataset$pair_included_source %in% TRUE)

  rq1_log <- tibble::tibble(
    RQ = "RQ1",
    stage = c(
      "input",
      "source_score_available",
      "paired_comparison",
      "final_dataset"
    ),
    reason = c(
      "All students in student_paired",
      "Source Remedial score available from Excel skor column",
      "Valid Diagnostic and source Remedial score pair",
      "Final RQ1 paired analysis dataset"
    ),
    n_observations = c(
      rq1_input_n,
      rq1_available_n,
      rq1_final_n,
      rq1_final_n
    )
  )

  rq1_exclusion_detail <- rq1_dataset |>
    dplyr::filter(
      !(.data$pair_included_source %in% TRUE)
    ) |>
    dplyr::count(
      .data$pair_exclusion_reason_source,
      name = "n_observations"
    ) |>
    dplyr::transmute(
      RQ = "RQ1",
      stage = "exclusion_reason",
      reason = .data$pair_exclusion_reason_source,
      n_observations = .data$n_observations
    )

  # RQ2 ---------------------------------------------------------------

  rq2_input_n <- nrow(remedial_long)

  rq2_initial_n <- sum(
    remedial_long$analysis_included %in% TRUE,
    na.rm = TRUE
  )

  rq2_final_n <- nrow(rq2_dataset)

  rq2_complete_case_excluded_n <-
    rq2_initial_n - rq2_final_n

  rq2_log <- tibble::tibble(
    RQ = "RQ2",
    stage = c(
      "input",
      "analysis_inclusion",
      "complete_case_exclusion",
      "final_dataset"
    ),
    reason = c(
      "All observations in remedial_long",
      "Existing analysis_included rule",
      "Missing one or more required model variables",
      "Final complete-case RQ2 dataset"
    ),
    n_observations = c(
      rq2_input_n,
      rq2_initial_n,
      rq2_complete_case_excluded_n,
      rq2_final_n
    )
  )

  # RQ2 exclusions from the existing analysis inclusion rule

  rq2_exclusion_detail <- remedial_long |>
    dplyr::filter(
      !(.data$analysis_included %in% TRUE)
    ) |>
    dplyr::mutate(
      analysis_exclusion_reason = dplyr::coalesce(
        .data$analysis_exclusion_reason,
        "Unspecified exclusion reason"
      )
    ) |>
    dplyr::count(
      .data$analysis_exclusion_reason,
      name = "n_observations"
    ) |>
    dplyr::transmute(
      RQ = "RQ2",
      stage = "analysis_exclusion_reason",
      reason = .data$analysis_exclusion_reason,
      n_observations = .data$n_observations
    )

  # RQ2 complete-case exclusions by student and package

  rq2_missing_duration_detail <- remedial_long |>
    dplyr::filter(
      .data$analysis_included %in% TRUE,
      is.na(.data$duration_item_seconds)
    ) |>
    dplyr::count(
      .data$student_id,
      .data$package,
      name = "n_observations"
    ) |>
    dplyr::transmute(
      RQ = "RQ2",
      stage = "complete_case_exclusion_detail",
      reason = paste0(
        "Missing remedial item duration; ",
        "complete-case model requirement. ",
        "Student: ",
        .data$student_id,
        "; package: ",
        as.character(.data$package)
      ),
      n_observations = .data$n_observations
    )

  dplyr::bind_rows(
    rq1_log,
    rq1_exclusion_detail,
    rq2_log,
    rq2_exclusion_detail,
    rq2_missing_duration_detail
  )
}

# 5. Main Analysis Preparation ---------------------------------------------

# 5. Main Analysis Preparation ---------------------------------------------

prepare_analysis_datasets <- function(
  student_paired,
  remedial_long,
  expected_students = 233L
) {
  message("\nPreparing analysis population...")

  # 1. Identify valid source-score pairs from the full cohort.
  rq1_candidate_dataset <- prepare_rq1_dataset(
    student_paired = student_paired
  )

  # 2. Establish the common analysis population.
  valid_student_ids <- rq1_candidate_dataset |>
    dplyr::filter(
      .data$pair_included_source %in% TRUE
    ) |>
    dplyr::pull(.data$student_id) |>
    unique()

  if (length(valid_student_ids) != expected_students) {
    stop(
      "Unexpected analysis population: expected ",
      expected_students,
      " students, found ",
      length(valid_student_ids),
      ".",
      call. = FALSE
    )
  }

  # 3. Final RQ1 dataset: valid paired students only.
  rq1_dataset <- rq1_candidate_dataset |>
    dplyr::filter(
      .data$student_id %in% valid_student_ids
    )

  # 4. Restrict Remedial responses to the same population.
  remedial_long_analysis <- remedial_long |>
    dplyr::filter(
      .data$student_id %in% valid_student_ids
    )

  # 5. Prepare RQ2 using the restricted population.
  message("\nPreparing RQ2 analysis dataset...")

  rq2_dataset <- prepare_rq2_dataset(
    remedial_long = remedial_long_analysis
  )

  # 6. Population integrity checks.
  if (dplyr::n_distinct(rq1_dataset$student_id) != expected_students) {
    stop("RQ1 population validation failed.", call. = FALSE)
  }

  if (!all(unique(rq2_dataset$student_id) %in% valid_student_ids)) {
    stop(
      "RQ2 contains students outside the analysis population.",
      call. = FALSE
    )
  }

  if (
    !setequal(
      unique(rq1_dataset$student_id),
      valid_student_ids
    )
  ) {
    stop("RQ1 student IDs do not match the analysis population.", call. = FALSE)
  }

  # 7. Preserve the full RQ1 candidate dataset for attrition reporting.
  attrition_log <- build_analysis_attrition_log(
    student_paired = student_paired,
    remedial_long = remedial_long_analysis,
    rq1_dataset = rq1_candidate_dataset,
    rq2_dataset = rq2_dataset
  )

  # 8. Add explicit population selection record.
  population_attrition <- tibble::tibble(
    RQ = "ALL",
    stage = "population_selection",
    reason = "Valid Diagnostic and source Remedial score pairs",
    n_observations = nrow(student_paired) - expected_students
  )

  attrition_log <- dplyr::bind_rows(
    population_attrition,
    attrition_log
  )

  message("\nAnalysis population established.")
  message("Valid students: ", length(valid_student_ids))
  message("RQ1 observations: ", nrow(rq1_dataset))
  message(
    "RQ2 observations: ",
    nrow(rq2_dataset)
  )
  message(
    "RQ2 unique students: ",
    dplyr::n_distinct(rq2_dataset$student_id)
  )

  list(
    valid_student_ids = valid_student_ids,
    rq1_candidate_dataset = rq1_candidate_dataset,
    rq1_dataset = rq1_dataset,
    remedial_long = remedial_long_analysis,
    rq2_dataset = rq2_dataset,
    attrition_log = attrition_log
  )
}

############################################################
# FUNCTIONS: ANALYSIS DATASET VALIDATION
############################################################

# VALIDATE EXPORTED DATASET -------------------------------

validate_exported_dataset <- function(
  source,
  rds_path,
  csv_path,
  dataset_name
) {
  # Validate source
  if (!is.data.frame(source)) {
    stop(dataset_name, ": Source must be a data frame.", call. = FALSE)
  }

  # Validate file existence
  if (!file.exists(rds_path)) {
    stop(dataset_name, ": RDS file does not exist: ", rds_path, call. = FALSE)
  }

  if (!file.exists(csv_path)) {
    stop(dataset_name, ": CSV file does not exist: ", csv_path, call. = FALSE)
  }

  # Read exported files
  rds_data <- readRDS(rds_path)

  csv_data <- readr::read_csv(csv_path, show_col_types = FALSE)

  # Validate RDS content
  if (!identical(source, rds_data)) {
    stop(
      dataset_name,
      ": RDS content differs from source object.",
      call. = FALSE
    )
  }

  # Validate CSV dimensions
  if (
    nrow(source) != nrow(csv_data) ||
      ncol(source) != ncol(csv_data)
  ) {
    stop(
      dataset_name,
      ": CSV dimensions differ from source object.",
      call. = FALSE
    )
  }

  # Validate CSV column names and order
  if (!identical(names(source), names(csv_data))) {
    stop(
      dataset_name,
      ": CSV column names or order differ from source.",
      call. = FALSE
    )
  }

  data.frame(
    dataset = dataset_name,
    observations = nrow(source),
    variables = ncol(source),
    rds_valid = TRUE,
    csv_valid = TRUE,
    stringsAsFactors = FALSE
  )
}


# VALIDATE ALL ANALYSIS EXPORTS ---------------------------
validate_analysis_exports <- function(
  rq1_dataset,
  rq2_dataset,
  analysis_attrition_log,
  rq1_export_paths,
  rq2_export_paths,
  attrition_export_paths
) {
  expected_exports <- list(
    rq1 = list(
      source = rq1_dataset,
      paths = rq1_export_paths
    ),
    rq2 = list(
      source = rq2_dataset,
      paths = rq2_export_paths
    ),
    attrition = list(
      source = analysis_attrition_log,
      paths = attrition_export_paths
    )
  )

  validation_results <- dplyr::bind_rows(
    lapply(
      names(expected_exports),
      function(dataset_name) {
        current <- expected_exports[[dataset_name]]

        validate_exported_dataset(
          source = current$source,
          rds_path = current$paths$rds,
          csv_path = current$paths$csv,
          dataset_name = dataset_name
        )
      }
    )
  )

  # Expected dataset row counts
  expected_rows <- c(rq1 = 232L, rq2 = 4628L, attrition = 19L)

  observed_rows <- stats::setNames(
    validation_results$observations,
    validation_results$dataset
  )

  if (
    !identical(
      as.integer(observed_rows[names(expected_rows)]),
      unname(expected_rows)
    )
  ) {
    stop(
      "Analysis dataset observation counts do not match expectations.",
      call. = FALSE
    )
  }

  # Expected RQ1 analysis pair counts
  expected_rq1_pairs <- c(source = 232L)

  observed_rq1_pairs <- c(
    source = sum(
      rq1_dataset$pair_included_source,
      na.rm = TRUE
    )
  )

  if (
    !identical(
      as.integer(observed_rq1_pairs),
      unname(expected_rq1_pairs)
    )
  ) {
    stop(
      "RQ1 source paired observation count does not match expectations.",
      call. = FALSE
    )
  }

  validation_results
}
