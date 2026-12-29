############################################################
# ANALYSIS : RQ1 DIAGNOSTIC VS MAXIMUM REMEDIAL SCORE
############################################################

# 1. Descriptive Statistics --------------------------------------------

run_rq1_descriptive <- function(rq1_dataset) {
  variables <- c(
    "diagnostic_score",
    "remedial_score_source",
    "score_change_source",
    "remedial_score_max",
    "score_change_max"
  )

  dplyr::bind_rows(
    lapply(variables, function(variable) {
      raw <- rq1_dataset[[variable]]
      x <- raw[is.finite(raw)]

      tibble::tibble(
        variable = variable,
        n = length(x),
        missing = sum(!is.finite(raw)),
        mean = if (length(x)) mean(x) else NA_real_,
        sd = if (length(x) > 1L) stats::sd(x) else NA_real_,
        median = if (length(x)) stats::median(x) else NA_real_,
        iqr = if (length(x)) stats::IQR(x) else NA_real_,
        minimum = if (length(x)) min(x) else NA_real_,
        maximum = if (length(x)) max(x) else NA_real_
      )
    })
  )
}


# 2. Score Trajectory Classification ----------------------------------

run_rq1_trajectories <- function(rq1_dataset) {
  individual <- rq1_dataset |>
    dplyr::filter(
      pair_included_max %in% TRUE
    ) |>
    dplyr::mutate(
      trajectory = factor(
        dplyr::case_when(
          score_change_max > 0 ~ "Naik",
          score_change_max < 0 ~ "Turun",
          score_change_max == 0 ~ "Tetap"
        ),
        levels = c(
          "Naik",
          "Tetap",
          "Turun"
        )
      )
    )

  summary <- individual |>
    dplyr::count(
      trajectory,
      .drop = FALSE
    ) |>
    dplyr::mutate(
      proportion = n / sum(n),
      percentage = proportion * 100
    )

  list(
    individual = individual,
    summary = summary
  )
}

# 2.1 Outliers tracking ----------------------------------------------

identify_rq1_outliers <- function(
  rq1_dataset,
  iqr_multiplier = 1.5,
  score_basis = c("source", "max")
) {
  score_basis <- match.arg(score_basis)

  if (score_basis == "source") {
    change_variable <- "score_change_source"
    inclusion_variable <- "pair_included_source"
  } else {
    change_variable <- "score_change_max"
    inclusion_variable <- "pair_included_max"
  }

  required_columns <- c(
    "student_id",
    "diagnostic_score",
    change_variable,
    inclusion_variable
  )

  validate_required_columns(
    data = rq1_dataset,
    required_columns = required_columns,
    object_name = "rq1_dataset"
  )

  if (
    length(iqr_multiplier) != 1 ||
      !is.finite(iqr_multiplier) ||
      iqr_multiplier <= 0
  ) {
    stop(
      "iqr_multiplier must be a positive finite number.",
      call. = FALSE
    )
  }

  analysis_data <- rq1_dataset |>
    dplyr::filter(
      .data[[inclusion_variable]] %in% TRUE,
      is.finite(.data[[change_variable]])
    )

  if (nrow(analysis_data) < 4L) {
    stop(
      "Insufficient observations for IQR outlier detection.",
      call. = FALSE
    )
  }

  differences <- analysis_data[[change_variable]]

  q1 <- stats::quantile(
    differences,
    probs = 0.25,
    names = FALSE
  )

  q3 <- stats::quantile(
    differences,
    probs = 0.75,
    names = FALSE
  )

  iqr_value <- q3 - q1
  lower_fence <- q1 - iqr_multiplier * iqr_value
  upper_fence <- q3 + iqr_multiplier * iqr_value

  outlier_review <- analysis_data |>
    dplyr::mutate(
      q1 = q1,
      q3 = q3,
      iqr = iqr_value,
      lower_fence = lower_fence,
      upper_fence = upper_fence,
      outlier_status = dplyr::case_when(
        .data[[change_variable]] < lower_fence ~ "Lower outlier",
        .data[[change_variable]] > upper_fence ~ "Upper outlier",
        TRUE ~ "Not outlier"
      ),
      is_outlier = outlier_status != "Not outlier"
    ) |>
    dplyr::arrange(
      dplyr::desc(is_outlier),
      .data[[change_variable]]
    )

  outlier_summary <- tibble::tibble(
    score_basis = score_basis,
    variable = change_variable,
    n = nrow(outlier_review),
    q1 = q1,
    q3 = q3,
    iqr = iqr_value,
    lower_fence = lower_fence,
    upper_fence = upper_fence,
    n_outliers = sum(outlier_review$is_outlier),
    n_lower_outliers = sum(
      outlier_review$outlier_status == "Lower outlier"
    ),
    n_upper_outliers = sum(
      outlier_review$outlier_status == "Upper outlier"
    ),
    n_non_outliers = sum(!outlier_review$is_outlier)
  )

  sensitivity_dataset <- outlier_review |>
    dplyr::filter(!is_outlier) |>
    dplyr::select(dplyr::all_of(names(rq1_dataset)))

  list(
    summary = outlier_summary,
    review = outlier_review,
    sensitivity_dataset = sensitivity_dataset
  )
}


# 3. Normality Test ----------------------------------------------------

run_rq1_normality_test <- function(rq1_dataset) {
  x <- rq1_dataset$score_change_source
  x <- x[is.finite(x)]

  if (
    length(x) < 3L ||
      length(x) > 5000L
  ) {
    stop(
      "Shapiro-Wilk requires 3 to 5000 finite observations.",
      call. = FALSE
    )
  }

  result <- stats::shapiro.test(x)

  tibble::tibble(
    test = "Shapiro-Wilk",
    variable = "score_change_source",
    n = length(x),
    statistic = unname(result$statistic),
    p_value = result$p.value
  )
}


# 4. Paired t-test -----------------------------------------------------

run_rq1_paired_t_test <- function(rq1_dataset) {
  paired <- rq1_dataset |>
    dplyr::filter(
      pair_included_source %in% TRUE
    )

  differences <- paired$score_change_source

  result <- stats::t.test(
    paired$remedial_score_source,
    paired$diagnostic_score,
    paired = TRUE
  )

  tibble::tibble(
    test = "Paired t-test",
    n = length(differences),
    mean_difference = mean(differences),
    sd_difference = stats::sd(differences),
    statistic = unname(result$statistic),
    df = unname(result$parameter),
    p_value = result$p.value,
    conf_low = result$conf.int[1],
    conf_high = result$conf.int[2],
    difference_definition = "remedial_score_source - diagnostic_score"
  )
}


# 5. Wilcoxon Signed-rank Test -----------------------------------------

run_rq1_wilcoxon_test <- function(rq1_dataset) {
  paired <- rq1_dataset |>
    dplyr::filter(
      pair_included_source %in% TRUE
    )

  differences <- paired$score_change_source

  result <- stats::wilcox.test(
    paired$remedial_score_source,
    paired$diagnostic_score,
    paired = TRUE,
    conf.int = TRUE,
    exact = FALSE
  )

  tibble::tibble(
    test = "Wilcoxon signed-rank",
    n = length(differences),
    n_nonzero = sum(differences != 0),
    statistic = unname(result$statistic),
    p_value = result$p.value,
    conf_low = if (!is.null(result$conf.int)) {
      result$conf.int[1]
    } else {
      NA_real_
    },
    conf_high = if (!is.null(result$conf.int)) {
      result$conf.int[2]
    } else {
      NA_real_
    },
    estimate_type = "Hodges-Lehmann pseudomedian of paired differences",
    difference_definition = "remedial_score_source - diagnostic_score"
  )
}


# 6. Effect Sizes ------------------------------------------------------

calculate_rq1_effect_sizes <- function(rq1_dataset) {
  differences <- rq1_dataset$score_change_source

  differences <- differences[
    is.finite(differences)
  ]

  difference_sd <- stats::sd(differences)

  if (
    !is.finite(difference_sd) ||
      difference_sd == 0
  ) {
    stop(
      "Cannot calculate Cohen's dz: zero or undefined variance.",
      call. = FALSE
    )
  }

  nonzero <- differences[
    differences != 0
  ]

  rank_biserial <- NA_real_

  if (length(nonzero) > 0L) {
    ranks <- rank(
      abs(nonzero),
      ties.method = "average"
    )

    rank_biserial <- sum(
      sign(nonzero) * ranks
    ) /
      sum(ranks)
  }

  tibble::tibble(
    effect_size = c(
      "Cohen's dz",
      "Matched-pairs rank-biserial correlation"
    ),
    estimate = c(
      mean(differences) / difference_sd,
      rank_biserial
    ),
    n = c(
      length(differences),
      length(nonzero)
    ),
    direction = c(
      "Positive = higher source Remedial score",
      "Positive = predominantly positive paired differences"
    ),
    difference_definition = "remedial_score_source - diagnostic_score"
  )
}


# 7. Main RQ1 Analysis --------------------------------------------------

run_rq1_analysis <- function(rq1_dataset) {
  required_columns <- c(
    "student_id",
    "diagnostic_score",
    "remedial_score_source",
    "score_change_source",
    "pair_included_source",
    "package_score_a",
    "package_score_b",
    "package_score_c",
    "remedial_score_max",
    "score_change_max",
    "pair_included_max"
  )

  validate_model_input(rq1_dataset, required_columns, "rq1_dataset")

  if (anyDuplicated(rq1_dataset$student_id)) {
    stop("RQ1 dataset must contain one row per student.", call. = FALSE)
  }

  analysis_data <- rq1_dataset |>
    dplyr::filter(pair_included_source %in% TRUE)

  if (
    any(!is.finite(analysis_data$diagnostic_score)) ||
      any(!is.finite(analysis_data$remedial_score_source)) ||
      any(!is.finite(analysis_data$score_change_source))
  ) {
    stop(
      "RQ1 source pairs contain missing or non-finite scores.",
      call. = FALSE
    )
  }

  expected <- analysis_data$remedial_score_source -
    analysis_data$diagnostic_score

  if (
    !isTRUE(all.equal(
      as.numeric(analysis_data$score_change_source),
      as.numeric(expected),
      tolerance = 1e-8
    ))
  ) {
    stop(
      paste(
        "score_change_source must equal",
        "remedial_score_source - diagnostic_score."
      ),
      call. = FALSE
    )
  }

  if (nrow(analysis_data) < 3L) {
    stop("RQ1 requires at least three source-score pairs.", call. = FALSE)
  }

  message(
    "\nRunning RQ1 Diagnostic versus source Remedial score analysis..."
  )

  list(
    descriptive = run_rq1_descriptive(rq1_dataset),
    trajectories = run_rq1_trajectories(rq1_dataset),
    normality = run_rq1_normality_test(analysis_data),
    paired_t_test = run_rq1_paired_t_test(analysis_data),
    wilcoxon_test = run_rq1_wilcoxon_test(analysis_data),
    effect_sizes = calculate_rq1_effect_sizes(analysis_data)
  )
}
