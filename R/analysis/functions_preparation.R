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
    "package_score_a",
    "package_score_b",
    "package_score_c",
    "progression_valid"
  )

  validate_required_columns(
    data = student_paired,
    required_columns = required_columns,
    object_name = "student_paired"
  )

  if (anyDuplicated(student_paired$student_id)) {
    stop("Duplicate student_id in student_paired.")
  }

  # Validate source Remedial scores

  if (
    any(
      student_paired$remedial_score_source < 0 |
        student_paired$remedial_score_source > 100,
      na.rm = TRUE
    )
  ) {
    stop("Source Remedial score outside valid range.")
  }

  # Preserve original package scores.
  # Only invalidate scores from packages reached after
  # an invalid adaptive progression.

  rq1_dataset <- student_paired |>
    dplyr::mutate(
      package_score_a_valid = package_score_a,

      package_score_b_valid = dplyr::if_else(
        progression_valid %in% FALSE,
        NA_real_,
        as.numeric(package_score_b)
      ),

      package_score_c_valid = dplyr::if_else(
        progression_valid %in% FALSE,
        NA_real_,
        as.numeric(package_score_c)
      ),

      # Maximum valid package score

      remedial_score_max = do.call(
        pmax,
        c(
          list(
            package_score_a_valid,
            package_score_b_valid,
            package_score_c_valid
          ),
          list(na.rm = TRUE)
        )
      ),

      remedial_score_max = dplyr::if_else(
        is.infinite(remedial_score_max),
        NA_real_,
        remedial_score_max
      ),

      score_change_max = remedial_score_max -
        diagnostic_score,

      trajectory = dplyr::case_when(
        is.na(score_change_max) ~ NA_character_,
        score_change_max > 0 ~ "Naik",
        score_change_max == 0 ~ "Tetap",
        score_change_max < 0 ~ "Turun"
      ),

      pair_included_max = (!is.na(diagnostic_score) &
        !is.na(remedial_score_max) &
        !is.na(score_change_max)),

      pair_exclusion_reason_max = dplyr::case_when(
        is.na(diagnostic_score) ~
          "Missing Diagnostic score",
        is.na(remedial_score_max) ~
          "No valid Remedial package score",
        TRUE ~ NA_character_
      ),

      # Primary Diagnostic-Remedial comparison:
      # source scores taken directly from Excel files.

      score_change_source = remedial_score_source - diagnostic_score,

      pair_included_source = (!is.na(diagnostic_score) &
        !is.na(remedial_score_source) &
        !is.na(score_change_source)),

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

      package_score_a,
      package_score_b,
      package_score_c,
      package_score_a_valid,
      package_score_b_valid,
      package_score_c_valid,
      remedial_score_max,
      score_change_max,
      trajectory,
      progression_valid,
      pair_included_max,
      pair_exclusion_reason_max
    )

  if (nrow(rq1_dataset) == 0L) {
    stop("RQ1 dataset is empty.")
  }

  if (anyDuplicated(rq1_dataset$student_id)) {
    stop("Duplicate student_id in RQ1 dataset.")
  }

  # Validate maximum score change

  expected_change_max <- (rq1_dataset$remedial_score_max -
    rq1_dataset$diagnostic_score)

  valid_max <- !is.na(expected_change_max)

  if (
    !isTRUE(all.equal(
      rq1_dataset$score_change_max[valid_max],
      expected_change_max[valid_max],
      tolerance = 1e-10
    ))
  ) {
    stop("Invalid score_change_max calculation.")
  }

  # Validate source score change

  expected_change_source <- (rq1_dataset$remedial_score_source -
    rq1_dataset$diagnostic_score)

  valid_source <- !is.na(expected_change_source)

  if (
    !isTRUE(all.equal(
      rq1_dataset$score_change_source[valid_source],
      expected_change_source[valid_source],
      tolerance = 1e-10
    ))
  ) {
    stop("Invalid score_change_source calculation.")
  }

  # Validate score ranges

  if (
    any(
      rq1_dataset$remedial_score_max < 0 |
        rq1_dataset$remedial_score_max > 100,
      na.rm = TRUE
    )
  ) {
    stop("Remedial maximum score outside valid range.")
  }

  if (
    any(
      rq1_dataset$remedial_score_source < 0 |
        rq1_dataset$remedial_score_source > 100,
      na.rm = TRUE
    )
  ) {
    stop("Source Remedial score outside valid range.")
  }

  rq1_dataset
}


prepare_rq1_visualization_data <- function(rq1_dataset) {
  required_columns <- c(
    "student_id",
    "diagnostic_score",
    "package_score_a_valid",
    "package_score_b_valid",
    "package_score_c_valid",
    "remedial_score_max",
    "score_change_max",
    "pair_included_max"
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

  # 1. Diagnostic versus maximum Remedial score ---------------------------

  comparison_data <- rq1_dataset |>
    dplyr::filter(
      pair_included_max %in% TRUE
    ) |>
    dplyr::transmute(
      student_id,
      diagnostic_score,
      remedial_score_max,
      score_change_max
    )

  if (nrow(comparison_data) == 0) {
    stop(
      "No valid paired observations are available for RQ1 comparison.",
      call. = FALSE
    )
  }

  comparison_long <- comparison_data |>
    tidyr::pivot_longer(
      cols = c(
        diagnostic_score,
        remedial_score_max
      ),
      names_to = "assessment",
      values_to = "score"
    ) |>
    dplyr::mutate(
      assessment = factor(
        assessment,
        levels = c(
          "diagnostic_score",
          "remedial_score_max"
        ),
        labels = c(
          "Diagnostic",
          "Maximum Remedial"
        )
      )
    )

  comparison_summary <- comparison_long |>
    dplyr::group_by(assessment) |>
    dplyr::summarise(
      n = sum(!is.na(score)),
      mean = mean(score, na.rm = TRUE),
      sd = stats::sd(score, na.rm = TRUE),
      se = sd / sqrt(n),
      ci_low = mean -
        stats::qt(
          0.975,
          df = n - 1
        ) *
          se,
      ci_high = mean +
        stats::qt(
          0.975,
          df = n - 1
        ) *
          se,
      .groups = "drop"
    )

  # 2. Diagnostic -> Package A -> B -> C -------------------------------

  trajectory_long <- rq1_dataset |>
    dplyr::select(
      student_id,
      diagnostic_score,
      package_score_a_valid,
      package_score_b_valid,
      package_score_c_valid
    ) |>
    tidyr::pivot_longer(
      cols = c(
        diagnostic_score,
        package_score_a_valid,
        package_score_b_valid,
        package_score_c_valid
      ),
      names_to = "stage",
      values_to = "score"
    ) |>
    dplyr::mutate(
      stage = dplyr::recode(
        stage,
        diagnostic_score = "Diagnostic",
        package_score_a_valid = "Package A",
        package_score_b_valid = "Package B",
        package_score_c_valid = "Package C"
      ),
      stage = factor(
        stage,
        levels = c(
          "Diagnostic",
          "Package A",
          "Package B",
          "Package C"
        ),
        ordered = TRUE
      )
    ) |>
    dplyr::filter(
      !is.na(score)
    )

  trajectory_summary <- trajectory_long |>
    dplyr::group_by(stage) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean = mean(score),
      sd = stats::sd(score),
      se = sd / sqrt(n),
      ci_low = if (n > 1) {
        mean - stats::qt(0.975, df = n - 1) * se
      } else {
        NA_real_
      },
      ci_high = if (n > 1) {
        mean + stats::qt(0.975, df = n - 1) * se
      } else {
        NA_real_
      },
      .groups = "drop"
    )

  # 3. Validation ---------------------------------------------------------

  if (
    any(
      trajectory_long$score < 0 |
        trajectory_long$score > 100
    )
  ) {
    stop(
      "Trajectory scores contain values outside the 0-100 range.",
      call. = FALSE
    )
  }

  if (nrow(comparison_data) != sum(rq1_dataset$pair_included_max %in% TRUE)) {
    stop(
      "Comparison dataset size does not match pair_included_max.",
      call. = FALSE
    )
  }

  list(
    comparison = comparison_data,
    comparison_long = comparison_long,
    comparison_summary = comparison_summary,
    trajectory_long = trajectory_long,
    trajectory_summary = trajectory_summary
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

  rq1_max_available <- sum(!is.na(rq1_dataset$remedial_score_max))

  rq1_final_n <- sum(rq1_dataset$pair_included_max %in% TRUE)

  rq1_log <- tibble::tibble(
    RQ = "RQ1",
    stage = c(
      "input",
      "maximum_score_derivation",
      "paired_comparison",
      "final_dataset"
    ),
    reason = c(
      "All students in student_paired",
      "Maximum of valid Remedial package scores",
      "Valid Diagnostic and maximum Remedial score pair",
      "Final RQ1 paired analysis dataset"
    ),
    n_observations = c(
      rq1_input_n,
      rq1_max_available,
      rq1_final_n,
      rq1_final_n
    )
  )

  rq1_exclusion_detail <- rq1_dataset |>
    dplyr::filter(!(.data$pair_included_max %in% TRUE)) |>
    dplyr::count(
      .data$pair_exclusion_reason_max,
      name = "n_observations"
    ) |>
    dplyr::transmute(
      RQ = "RQ1",
      stage = "exclusion_reason",
      reason = .data$pair_exclusion_reason_max,
      n_observations = .data$n_observations
    )

  rq1_progression_detail <- student_paired |>
    dplyr::filter(.data$progression_valid %in% FALSE) |>
    dplyr::transmute(
      RQ = "RQ1",
      stage = "invalid_progression",
      reason = paste0(
        "Package B/C scores excluded from maximum; ",
        "Package A retained. Student: ",
        .data$student_id
      ),
      n_observations = 1L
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
    rq1_progression_detail,
    rq2_log,
    rq2_exclusion_detail,
    rq2_missing_duration_detail
  )
}

# 5. buald remedial max log

build_rq1_max_transformation_log <- function(
  student_paired,
  rq1_dataset
) {
  invalid_progression <- student_paired |>
    dplyr::filter(
      progression_valid %in% FALSE
    )

  invalid_package_cells <- sum(
    !is.na(invalid_progression$package_score_b)
  ) +
    sum(
      !is.na(invalid_progression$package_score_c)
    )

  tibble::tibble(
    transformation_id = "TR_RQ1_001",
    dataset = "rq1_dataset",
    transformation = "Derive maximum valid Remedial package score",
    rule = paste(
      "Maximum of valid Package A, B, and C scores;",
      "ignore unavailable scores;",
      "exclude Package B/C after invalid progression."
    ),
    source_variables = paste(
      "package_score_a,",
      "package_score_b,",
      "package_score_c"
    ),
    output_variables = paste(
      "remedial_score_max,",
      "score_change_max"
    ),
    method = "Row-wise maximum with NA ignored",
    source_rows = nrow(student_paired),
    output_rows = nrow(rq1_dataset),
    successful_max_derivations = sum(
      !is.na(rq1_dataset$remedial_score_max)
    ),
    students_without_valid_package_score = sum(
      is.na(rq1_dataset$remedial_score_max)
    ),
    invalid_progression_students = nrow(
      invalid_progression
    ),
    invalid_package_scores_excluded = invalid_package_cells,
    original_scores_preserved = TRUE,
    affected_student_ids = list(
      invalid_progression$student_id
    )
  )
}

# 6. Main Analysis Preparation ---------------------------------------------

prepare_analysis_datasets <- function(
  student_paired,
  remedial_long
) {
  message("\nPreparing RQ1 analysis dataset...")

  rq1_dataset <- prepare_rq1_dataset(
    student_paired = student_paired
  )

  rq1_max_transformation_log <-
    build_rq1_max_transformation_log(
      student_paired = student_paired,
      rq1_dataset = rq1_dataset
    )

  message("\nPreparing RQ2 analysis dataset...")

  rq2_dataset <- prepare_rq2_dataset(
    remedial_long = remedial_long
  )

  attrition_log <- build_analysis_attrition_log(
    student_paired = student_paired,
    remedial_long = remedial_long,
    rq1_dataset = rq1_dataset,
    rq2_dataset = rq2_dataset
  )

  message("\nAnalysis dataset preparation completed.")

  message(
    "RQ1 maximum scores available: ",
    sum(!is.na(rq1_dataset$remedial_score_max))
  )

  message(
    "RQ1 source score pairs: ",
    sum(rq1_dataset$pair_included_source, na.rm = TRUE)
  )

  message(
    "RQ1 package maximum pairs: ",
    sum(rq1_dataset$pair_included_max, na.rm = TRUE)
  )

  message("RQ1 dataset observations: ", nrow(rq1_dataset))

  message("RQ2 observations: ", nrow(rq2_dataset))

  message("RQ2 observations: ", nrow(rq2_dataset))

  list(
    rq1_dataset = rq1_dataset,
    rq2_dataset = rq2_dataset,
    rq1_max_transformation_log = rq1_max_transformation_log,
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
    stop(
      dataset_name,
      ": Source must be a data frame.",
      call. = FALSE
    )
  }

  # Validate file existence
  if (!file.exists(rds_path)) {
    stop(
      dataset_name,
      ": RDS file does not exist: ",
      rds_path,
      call. = FALSE
    )
  }

  if (!file.exists(csv_path)) {
    stop(
      dataset_name,
      ": CSV file does not exist: ",
      csv_path,
      call. = FALSE
    )
  }

  # Read exported files
  rds_data <- readRDS(rds_path)

  csv_data <- readr::read_csv(
    csv_path,
    show_col_types = FALSE
  )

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
  expected_rows <- c(rq1 = 468L, rq2 = 5299L, attrition = 29L)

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
  expected_rq1_pairs <- c(source = 233L, maximum = 308L)

  observed_rq1_pairs <- c(
    source = sum(
      rq1_dataset$pair_included_source,
      na.rm = TRUE
    ),
    maximum = sum(
      rq1_dataset$pair_included_max,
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
      "RQ1 paired observation counts do not match expectations.",
      call. = FALSE
    )
  }

  validation_results
}
