############################################################
# FUNCTIONS : DESCRIPTIVE STATISTICS
############################################################

# Generic descriptive statistics -----------------------------------------

summary_statistics <- function(data) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame or tibble.", call. = FALSE)
  }

  skimr::skim(data)
}


# Numeric summary ---------------------------------------------------------

numeric_summary <- function(data) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame or tibble.", call. = FALSE)
  }

  numeric_variables <- names(data)[
    vapply(data, is.numeric, logical(1))
  ]

  if (length(numeric_variables) == 0) {
    return(tibble::tibble(
      variable = character(),
      n = integer(),
      missing = integer(),
      mean = double(),
      sd = double(),
      min = double(),
      median = double(),
      max = double()
    ))
  }

  purrr::map_dfr(
    numeric_variables,
    function(variable_name) {
      x <- data[[variable_name]]
      valid_x <- x[!is.na(x)]

      tibble::tibble(
        variable = variable_name,
        n = length(valid_x),
        missing = sum(is.na(x)),
        mean = if (length(valid_x) > 0) mean(valid_x) else NA_real_,
        sd = if (length(valid_x) > 1) stats::sd(valid_x) else NA_real_,
        min = if (length(valid_x) > 0) min(valid_x) else NA_real_,
        median = if (length(valid_x) > 0) stats::median(valid_x) else NA_real_,
        max = if (length(valid_x) > 0) max(valid_x) else NA_real_
      )
    }
  )
}


# Frequency table ---------------------------------------------------------

frequency_table <- function(data, variable) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame or tibble.", call. = FALSE)
  }

  data |>
    dplyr::count({{ variable }}, .drop = FALSE)
}


############################################################
# INTERNAL HELPERS
############################################################

# Convert a named list of scalar values into a one-row tibble.
# Useful for validation reports stored as lists.

.statistics_list_to_table <- function(x) {
  if (is.data.frame(x)) {
    return(tibble::as_tibble(x))
  }

  if (is.list(x) && length(x) > 0) {
    is_scalar <- vapply(
      x,
      function(value) {
        is.atomic(value) && length(value) == 1
      },
      logical(1)
    )

    if (all(is_scalar)) {
      return(tibble::as_tibble(x))
    }
  }

  stop(
    "Cannot convert the supplied object into a tabular structure.",
    call. = FALSE
  )
}


# Summarize excluded student records without exposing personal data.

.statistics_exclusion_summary <- function(data) {
  if (nrow(data) == 0) {
    return(tibble::tibble(
      dataset = character(),
      exclusion_reason = character(),
      n_records = integer()
    ))
  }

  data |>
    dplyr::count(
      .data$dataset,
      .data$exclusion_reason,
      name = "n_records"
    )
}


# Summarize student identity matching.

.statistics_identity_summary <- function(student_matching) {
  student_matching$summary
}


# Summarize the number of students in the registry.

.statistics_registry_summary <- function(student_id_registry) {
  tibble::tibble(
    n_registered_students = dplyr::n_distinct(
      student_id_registry$student_id
    ),
    n_registry_records = nrow(student_id_registry),
    n_duplicate_student_ids = sum(
      duplicated(student_id_registry$student_id)
    )
  )
}


# Summarize adaptive progression anomalies.

.statistics_anomaly_summary <- function(anomaly_audit) {
  tibble::tibble(
    n_anomalous_students = dplyr::n_distinct(
      anomaly_audit$student_id
    ),
    n_anomaly_records = nrow(anomaly_audit),
    n_mismatched_package_b = sum(
      anomaly_audit$mismatch_b,
      na.rm = TRUE
    ),
    n_mismatched_package_c = sum(
      anomaly_audit$mismatch_c,
      na.rm = TRUE
    )
  )
}


# Summarize response inclusion and exclusion.

.statistics_response_inclusion <- function(normalized_remedial) {
  normalized_remedial |>
    dplyr::count(
      .data$analysis_exclusion_reason,
      .data$analysis_included,
      name = "n_observations"
    ) |>
    dplyr::mutate(
      percentage = .data$n_observations /
        sum(.data$n_observations) *
        100
    )
}


############################################################
# MAIN DESCRIPTIVE RESULTS BUILDER
############################################################

build_descriptive_results <- function(
  inventory,
  inventory_summary,
  inventory_validation,
  diagnostic_data,
  remedial_data,
  import_validation,
  student_matching,
  student_identity_cases,
  excluded_students,
  student_id_registry,
  adaptive_audit,
  master_data,
  diagnostic_long,
  remedial_long,
  student_paired,
  dataset_dimensions,
  merge_report,
  long_validation,
  rq1_dataset,
  rq2_dataset,
  analysis_attrition_log
) {
  ##########################################################
  # 1. INVENTORY
  ##########################################################

  inventory_results <- list(
    file_inventory = inventory,
    file_summary = inventory_summary,
    inventory_completeness = inventory_validation
  )

  ##########################################################
  # 2. IMPORT AND DATA QUALITY
  ##########################################################

  import_results <- list(
    dataset_dimensions = tibble::tibble(
      dataset = c("Diagnostic imported", "Remedial imported"),
      n_records = c(
        nrow(diagnostic_data),
        nrow(remedial_data)
      ),
      n_variables = c(
        ncol(diagnostic_data),
        ncol(remedial_data)
      )
    ),

    diagnostic_summary = summary_statistics(diagnostic_data),
    remedial_summary = summary_statistics(remedial_data),

    dataset_missingness = import_validation$missingness,
    duplicate_records = import_validation$duplicates,
    metadata_validation = import_validation$metadata
  )

  ##########################################################
  # 3. IDENTITY RECONCILIATION
  ##########################################################

  identity_results <- list(
    matching_summary = student_matching$summary,

    ambiguous_identity_cases = student_identity_cases,

    excluded_students = .statistics_exclusion_summary(
      excluded_students
    ),

    # Retained for internal audit; do not render raw records
    # containing personal information in public reports.
    excluded_student_records = excluded_students,

    cohort_summary = .statistics_registry_summary(
      student_id_registry
    ),

    registry = student_id_registry
  )

  ##########################################################
  # 4. ADAPTIVE PROGRESSION AUDIT
  ##########################################################

  adaptive_results <- list(
    diagnostic_eligibility = adaptive_audit$eligibility |>
      dplyr::count(
        .data$diagnostic_pass,
        .data$remedial_eligible,
        .drop = FALSE,
        name = "n_students"
      ),

    package_status = adaptive_audit$package_score_long |>
      dplyr::count(
        .data$package,
        .data$package_status,
        .drop = FALSE,
        name = "n_students"
      ),

    package_pass_status = adaptive_audit$package_score_long |>
      dplyr::count(
        .data$package,
        .data$package_pass,
        .drop = FALSE,
        name = "n_students"
      ),

    package_scores = adaptive_audit$package_score_long,

    progression_status = adaptive_audit$progression |>
      dplyr::count(
        .data$participation_status,
        sort = TRUE,
        name = "n_students"
      ),

    progression_details = adaptive_audit$progression,

    response_inclusion = .statistics_response_inclusion(
      adaptive_audit$normalized_remedial
    ),

    anomaly_cases = adaptive_audit$anomaly_audit,

    anomaly_summary = .statistics_anomaly_summary(
      adaptive_audit$anomaly_audit
    ),

    transformation_log = adaptive_audit$transformation_log,

    attrition_log = adaptive_audit$attrition_log,

    normalized_remedial = adaptive_audit$normalized_remedial
  )

  ##########################################################
  # 5. DATA TRANSFORMATION AND VALIDATION
  ##########################################################

  transformation_results <- list(
    dataset_dimensions = dataset_dimensions,

    master_summary = summary_statistics(master_data),

    diagnostic_long_dimensions = tibble::tibble(
      dataset = "Diagnostic long",
      n_observations = nrow(diagnostic_long),
      n_variables = ncol(diagnostic_long)
    ),

    remedial_long_dimensions = tibble::tibble(
      dataset = "Remedial long",
      n_observations = nrow(remedial_long),
      n_variables = ncol(remedial_long)
    ),

    paired_dataset_dimensions = tibble::tibble(
      dataset = "Student paired",
      n_observations = nrow(student_paired),
      n_variables = ncol(student_paired)
    ),

    merge_validation = .statistics_list_to_table(merge_report),

    long_validation = long_validation
  )

  ##########################################################
  # 6. RESEARCH DATASETS
  ##########################################################

  # --------------------------------------------------------
  # RQ1: Pair inclusion and trajectory summaries
  # --------------------------------------------------------

  # Source-score pairs: primary RQ1 comparison
  rq1_source_pair_summary <- rq1_dataset |>
    dplyr::filter(.data$pair_included_source) |>
    dplyr::summarise(
      n_pairs = dplyr::n(),
      diagnostic_mean = mean(
        .data$diagnostic_score,
        na.rm = TRUE
      ),
      diagnostic_sd = stats::sd(
        .data$diagnostic_score,
        na.rm = TRUE
      ),
      remedial_mean = mean(
        .data$remedial_score_source,
        na.rm = TRUE
      ),
      remedial_sd = stats::sd(
        .data$remedial_score_source,
        na.rm = TRUE
      ),
      mean_score_change = mean(
        .data$score_change_source,
        na.rm = TRUE
      ),
      sd_score_change = stats::sd(
        .data$score_change_source,
        na.rm = TRUE
      )
    )

  # Package-maximum pairs: secondary RQ1 comparison
  rq1_max_pair_summary <- rq1_dataset |>
    dplyr::filter(.data$pair_included_max) |>
    dplyr::summarise(
      n_pairs = dplyr::n(),
      diagnostic_mean = mean(
        .data$diagnostic_score,
        na.rm = TRUE
      ),
      diagnostic_sd = stats::sd(
        .data$diagnostic_score,
        na.rm = TRUE
      ),
      remedial_max_mean = mean(
        .data$remedial_score_max,
        na.rm = TRUE
      ),
      remedial_max_sd = stats::sd(
        .data$remedial_score_max,
        na.rm = TRUE
      ),
      mean_score_change = mean(
        .data$score_change_max,
        na.rm = TRUE
      ),
      sd_score_change = stats::sd(
        .data$score_change_max,
        na.rm = TRUE
      )
    )

  # RQ1 pair inclusion counts
  rq1_pair_inclusion <- rq1_dataset |>
    dplyr::summarise(
      n_students = dplyr::n(),
      n_source_pairs = sum(
        .data$pair_included_source,
        na.rm = TRUE
      ),
      n_source_excluded = sum(
        !.data$pair_included_source,
        na.rm = TRUE
      ),
      n_max_pairs = sum(
        .data$pair_included_max,
        na.rm = TRUE
      ),
      n_max_excluded = sum(
        !.data$pair_included_max,
        na.rm = TRUE
      )
    )

  # RQ1 trajectory frequency
  rq1_trajectory_frequency <- frequency_table(
    rq1_dataset,
    trajectory
  )

  # RQ1 source-score descriptive summary
  rq1_source_numeric_summary <- numeric_summary(
    rq1_dataset |>
      dplyr::filter(.data$pair_included_source) |>
      dplyr::select(
        diagnostic_score,
        remedial_score_source,
        score_change_source
      )
  )

  # RQ1 package-maximum descriptive summary
  rq1_max_numeric_summary <- numeric_summary(
    rq1_dataset |>
      dplyr::filter(.data$pair_included_max) |>
      dplyr::select(
        diagnostic_score,
        remedial_score_max,
        score_change_max
      )
  )

  # --------------------------------------------------------
  # RQ2: Item-level summaries
  # --------------------------------------------------------

  rq2_item_frequency <- frequency_table(
    rq2_dataset,
    item
  )

  rq2_correctness_frequency <- frequency_table(
    rq2_dataset,
    correctness
  )

  rq2_response_status <- rq2_dataset |>
    dplyr::count(
      .data$package,
      .data$response_status,
      .drop = FALSE,
      name = "n_observations"
    )

  # Student-level predictor summary
  rq2_student_level <- rq2_dataset |>
    dplyr::distinct(
      .data$student_id,
      .data$diagnostic_score,
      .data$duration_diagnostic_seconds
    )

  rq2_student_predictor_summary <- numeric_summary(
    rq2_student_level |>
      dplyr::select(
        diagnostic_score,
        duration_diagnostic_seconds
      )
  )

  # RQ2 numeric summary excluding item index
  rq2_numeric_summary <- numeric_summary(
    rq2_dataset |>
      dplyr::select(
        correctness,
        diagnostic_score,
        duration_diagnostic_seconds,
        duration_item_seconds
      )
  )

  # Item duration by package
  rq2_item_duration_by_package <- rq2_dataset |>
    dplyr::group_by(.data$package) |>
    dplyr::summarise(
      n_observations = dplyr::n(),
      n_zero_duration = sum(
        .data$duration_item_seconds == 0,
        na.rm = TRUE
      ),
      pct_zero_duration = (.data$n_zero_duration / .data$n_observations) * 100,
      .groups = "drop"
    )

  # Item duration summary
  rq2_item_duration_summary <- numeric_summary(
    rq2_dataset |>
      dplyr::select(duration_item_seconds)
  )

  # --------------------------------------------------------
  # Build research analysis results
  # --------------------------------------------------------

  analysis_results <- list(
    # RQ1
    rq1_summary = summary_statistics(rq1_dataset),

    rq1_numeric_summary = numeric_summary(rq1_dataset),

    rq1_dimensions = tibble::tibble(
      dataset = "RQ1",
      n_observations = nrow(rq1_dataset),
      n_variables = ncol(rq1_dataset)
    ),

    rq1_pair_inclusion = rq1_pair_inclusion,

    rq1_source_pair_summary = rq1_source_pair_summary,

    rq1_max_pair_summary = rq1_max_pair_summary,

    rq1_source_numeric_summary = rq1_source_numeric_summary,

    rq1_max_numeric_summary = rq1_max_numeric_summary,

    rq1_trajectory_frequency = rq1_trajectory_frequency,

    # RQ2
    rq2_summary = summary_statistics(rq2_dataset),

    rq2_numeric_summary = rq2_numeric_summary,

    rq2_dimensions = tibble::tibble(
      dataset = "RQ2",
      n_observations = nrow(rq2_dataset),
      n_variables = ncol(rq2_dataset)
    ),

    rq2_item_frequency = rq2_item_frequency,

    rq2_correctness_frequency = rq2_correctness_frequency,

    rq2_response_status = rq2_response_status,

    rq2_student_predictor_summary = rq2_student_predictor_summary,

    rq2_item_duration_by_package = rq2_item_duration_by_package,

    rq2_item_duration_summary = rq2_item_duration_summary,

    analysis_attrition = analysis_attrition_log
  )

  ##########################################################
  # 7. RETURN
  ##########################################################

  list(
    inventory = inventory_results,
    import = import_results,
    identity = identity_results,
    adaptive = adaptive_results,
    transformation = transformation_results,
    analysis = analysis_results
  )
}
