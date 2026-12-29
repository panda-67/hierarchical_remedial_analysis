############################################################
# FUNCTIONS: RQ2 AND RQ3 MODEL VALIDATION EXPORT
#
# Purpose:
# Export statistical model results and validation outputs
# for RQ2 and RQ3.
#
# Output:
# - CSV: report-ready tables for RMarkdown
# - RDS: nested diagnostics and sensitivity objects
#
# This module does not fit or modify statistical models.
############################################################

# 1. INPUT VALIDATION ----------------------------------------

validate_rq2_rq3_export_input <- function(model_results) {
  if (!is.list(model_results)) {
    stop("model_results must be a list.", call. = FALSE)
  }

  required_results <- c("rq2", "rq3")

  missing_results <- setdiff(
    required_results,
    names(model_results)
  )

  if (length(missing_results) > 0L) {
    stop(
      "Missing model results: ",
      paste(missing_results, collapse = ", "),
      call. = FALSE
    )
  }

  required_rq2 <- c(
    "null_model",
    "attempt_model",
    "learning_model",
    "package_adjusted_model",
    "comparison",
    "package_adjusted_comparison",
    "odds_ratios",
    "package_adjusted_odds_ratios",
    "model_summary",
    "diagnostics",
    "calibration",
    "sensitivity"
  )

  missing_rq2 <- setdiff(
    required_rq2,
    names(model_results$rq2)
  )

  if (length(missing_rq2) > 0L) {
    stop(
      "Missing RQ2 components: ",
      paste(missing_rq2, collapse = ", "),
      call. = FALSE
    )
  }

  required_rq3 <- c(
    "variance_components",
    "icc",
    "variance_comparison",
    "variance_partition_null",
    "variance_partition_learning"
  )

  missing_rq3 <- setdiff(
    required_rq3,
    names(model_results$rq3)
  )

  if (length(missing_rq3) > 0L) {
    stop(
      "Missing RQ3 components: ",
      paste(missing_rq3, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# 2. MODEL OBSERVATION COUNTS -------------------------------

build_rq2_model_observations <- function(rq2_results) {
  models <- list(
    Null = rq2_results$null_model,
    Attempt = rq2_results$attempt_model,
    Learning = rq2_results$learning_model,
    Package_adjusted = rq2_results$package_adjusted_model
  )

  observations <- vapply(
    models,
    stats::nobs,
    numeric(1)
  )

  tibble::tibble(
    model = names(observations),
    n_observations = as.integer(observations)
  ) |>
    dplyr::mutate(
      same_observations = n_observations == n_observations[1]
    )
}


# 3. MODEL COMPARISON PREPARATION ---------------------------

prepare_model_comparison_export <- function(comparison) {
  if (!is.data.frame(comparison)) {
    stop(
      "Model comparison must be a data frame.",
      call. = FALSE
    )
  }

  comparison <- as.data.frame(comparison)

  model_names <- rownames(comparison)

  if (is.null(model_names)) {
    model_names <- paste0(
      "Model_",
      seq_len(nrow(comparison))
    )
  }

  comparison <- tibble::rownames_to_column(
    comparison,
    var = "model"
  )

  comparison$model <- model_names

  tibble::as_tibble(comparison)
}


# 4. DIAGNOSTIC SUMMARY -------------------------------------

build_rq2_diagnostic_summary <- function(diagnostics) {
  convergence_code <- diagnostics$convergence$opt

  singularity <- diagnostics$singularity

  uniformity <- diagnostics$uniformity

  dispersion <- diagnostics$dispersion

  outliers <- diagnostics$outliers

  tibble::tibble(
    diagnostic = c(
      "Optimizer convergence code",
      "Singularity",
      "DHARMa uniformity",
      "DHARMa dispersion",
      "DHARMa outliers"
    ),

    statistic = c(
      as.numeric(convergence_code),
      as.numeric(singularity),
      as.numeric(uniformity$statistic[1]),
      as.numeric(dispersion$statistic[1]),
      as.numeric(outliers$statistic[1])
    ),

    p_value = c(
      NA_real_,
      NA_real_,
      uniformity$p.value,
      dispersion$p.value,
      outliers$p.value
    ),

    result = c(
      ifelse(
        convergence_code == 0,
        "Converged",
        "Check convergence"
      ),

      ifelse(
        singularity,
        "Singular fit",
        "Non-singular fit"
      ),

      ifelse(
        uniformity$p.value < 0.05,
        "Potential non-uniformity",
        "No evidence of non-uniformity"
      ),

      ifelse(
        dispersion$p.value < 0.05,
        "Potential dispersion problem",
        "No evidence of dispersion problem"
      ),

      ifelse(
        outliers$p.value < 0.05,
        "Potential outlier problem",
        "No evidence of excess outliers"
      )
    )
  )
}


# 5. BUILD VALIDATION TABLES --------------------------------

build_rq2_rq3_validation_tables <- function(model_results) {
  rq2 <- model_results$rq2
  rq3 <- model_results$rq3

  model_observations <- build_rq2_model_observations(rq2)

  list(
    # RQ2 model comparison
    rq2_model_comparison = prepare_model_comparison_export(
      rq2$comparison
    ),

    rq2_model_summary = rq2$model_summary,

    rq2_model_observations = model_observations,

    # RQ2 primary model
    rq2_odds_ratios = rq2$odds_ratios,

    rq2_calibration = rq2$calibration,

    # RQ2 package-adjusted sensitivity
    rq2_package_adjusted_comparison = prepare_model_comparison_export(
      rq2$package_adjusted_comparison
    ),

    rq2_package_adjusted_odds_ratios = rq2$package_adjusted_odds_ratios,

    # RQ2 duration sensitivity
    rq2_log_duration_odds_ratios = rq2$sensitivity$log_duration_odds_ratios,

    # RQ2 diagnostics
    rq2_diagnostic_summary = build_rq2_diagnostic_summary(
      rq2$diagnostics
    ),

    rq2_collinearity = as.data.frame(
      rq2$diagnostics$collinearity
    ),

    # RQ3 variance decomposition
    rq3_variance_comparison = rq3$variance_comparison,

    rq3_variance_partition_null = rq3$variance_partition_null,

    rq3_variance_partition_learning = rq3$variance_partition_learning,

    rq3_variance_components = rq3$variance_components,

    rq3_icc = rq3$icc
  )
}


# 6. EXPORT VALIDATION TABLES -------------------------------

export_rq2_rq3_validation_tables <- function(
  validation_tables,
  output_dir
) {
  ensure_output_directory(output_dir)

  export_paths <- lapply(
    names(validation_tables),
    function(table_name) {
      table_data <- validation_tables[[table_name]]

      if (!is.data.frame(table_data)) {
        stop(
          "Validation table must be a data frame: ",
          table_name,
          call. = FALSE
        )
      }

      output_path <- file.path(
        output_dir,
        paste0(table_name, ".csv")
      )

      export_csv(
        data = table_data,
        path = output_path
      )

      output_path
    }
  )

  names(export_paths) <- names(validation_tables)

  export_paths
}


# 7. EXPORT NESTED VALIDATION OBJECTS -----------------------

export_rq2_rq3_validation_objects <- function(
  model_results,
  output_dir
) {
  rq2 <- model_results$rq2
  rq3 <- model_results$rq3

  model_observations <- build_rq2_model_observations(rq2)

  objects <- list(
    rq2_diagnostics = rq2$diagnostics,

    rq2_sensitivity = rq2$sensitivity,

    model_validation_bundle = list(
      rq2 = list(
        comparison = rq2$comparison,

        model_summary = rq2$model_summary,

        model_observations = model_observations,

        odds_ratios = rq2$odds_ratios,

        package_adjusted_comparison = rq2$package_adjusted_comparison,

        package_adjusted_odds_ratios = rq2$package_adjusted_odds_ratios,

        calibration = rq2$calibration,

        diagnostics = rq2$diagnostics,

        sensitivity = rq2$sensitivity
      ),

      rq3 = list(
        variance_comparison = rq3$variance_comparison,

        variance_partition_null = rq3$variance_partition_null,

        variance_partition_learning = rq3$variance_partition_learning,

        variance_components = rq3$variance_components,

        icc = rq3$icc
      )
    )
  )

  export_paths <- lapply(
    names(objects),
    function(object_name) {
      output_path <- file.path(
        output_dir,
        paste0(object_name, ".rds")
      )

      export_rds(
        object = objects[[object_name]],
        path = output_path
      )

      output_path
    }
  )

  names(export_paths) <- names(objects)

  export_paths
}


# 8. MAIN EXPORT FUNCTION -----------------------------------

export_rq2_rq3_results <- function(
  model_results,
  output_dir = file.path(
    DIR_DIAGNOSTICS,
    "model_validation"
  )
) {
  message(
    "\nExporting RQ2 and RQ3 model validation results..."
  )

  # Validate input
  validate_rq2_rq3_export_input(model_results)

  # Prepare report-ready tables
  validation_tables <- build_rq2_rq3_validation_tables(
    model_results
  )

  # Export CSV tables
  table_paths <- export_rq2_rq3_validation_tables(
    validation_tables = validation_tables,
    output_dir = output_dir
  )

  # Export RDS objects
  object_paths <- export_rq2_rq3_validation_objects(
    model_results = model_results,
    output_dir = output_dir
  )

  # Collect paths
  export_paths <- c(
    table_paths,
    object_paths
  )

  # Verify exported files
  missing_files <- unlist(export_paths)[
    !file.exists(unlist(export_paths))
  ]

  if (length(missing_files) > 0L) {
    stop(
      "Some model validation files were not created: ",
      paste(missing_files, collapse = ", "),
      call. = FALSE
    )
  }

  message(
    "RQ2 and RQ3 model validation export completed."
  )

  invisible(
    list(
      output_dir = output_dir,
      tables = table_paths,
      objects = object_paths
    )
  )
}
