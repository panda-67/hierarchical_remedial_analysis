############################################################
# ANALYSIS : RQ1 DIAGNOSTIC VS MAXIMUM REMEDIAL SCORE
############################################################

# 1. Descriptive Statistics --------------------------------------------

run_rq1_descriptive <- function(rq1_dataset) {
  variables <- c(
    "diagnostic_score",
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


# 3. Normality Test ----------------------------------------------------

run_rq1_normality_test <- function(rq1_dataset) {
  x <- rq1_dataset$score_change_max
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
    variable = "score_change_max",
    n = length(x),
    statistic = unname(result$statistic),
    p_value = result$p.value
  )
}


# 4. Paired t-test -----------------------------------------------------

run_rq1_paired_t_test <- function(rq1_dataset) {
  valid <- is.finite(rq1_dataset$remedial_score_max) &
    is.finite(rq1_dataset$diagnostic_score)

  paired <- rq1_dataset[
    valid,
    ,
    drop = FALSE
  ]

  differences <- paired$remedial_score_max -
    paired$diagnostic_score

  result <- stats::t.test(
    paired$remedial_score_max,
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
    difference_definition = "remedial_score_max - diagnostic_score"
  )
}


# 5. Wilcoxon Signed-rank Test -----------------------------------------

run_rq1_wilcoxon_test <- function(rq1_dataset) {
  valid <- is.finite(rq1_dataset$remedial_score_max) &
    is.finite(rq1_dataset$diagnostic_score)

  paired <- rq1_dataset[
    valid,
    ,
    drop = FALSE
  ]

  differences <- paired$remedial_score_max -
    paired$diagnostic_score

  result <- stats::wilcox.test(
    paired$remedial_score_max,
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
    difference_definition = "remedial_score_max - diagnostic_score"
  )
}


# 6. Effect Sizes ------------------------------------------------------

calculate_rq1_effect_sizes <- function(rq1_dataset) {
  differences <- rq1_dataset$remedial_score_max -
    rq1_dataset$diagnostic_score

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
      "Positive = higher maximum Remedial score",
      "Positive = predominantly positive paired differences"
    ),
    difference_definition = "remedial_score_max - diagnostic_score"
  )
}


# 7. Main RQ1 Analysis --------------------------------------------------

run_rq1_analysis <- function(rq1_dataset) {
  required_columns <- c(
    "student_id",
    "diagnostic_score",
    "remedial_score_max",
    "score_change_max",
    "pair_included_max"
  )

  validate_model_input(
    rq1_dataset,
    required_columns,
    "rq1_dataset"
  )

  if (anyDuplicated(rq1_dataset$student_id)) {
    stop(
      "RQ1 dataset must contain one row per student.",
      call. = FALSE
    )
  }

  # Only valid paired observations enter inferential analysis.

  analysis_data <- rq1_dataset |>
    dplyr::filter(
      pair_included_max %in% TRUE
    )

  if (
    any(!is.finite(analysis_data$diagnostic_score)) ||
      any(!is.finite(analysis_data$remedial_score_max)) ||
      any(!is.finite(analysis_data$score_change_max))
  ) {
    stop(
      "RQ1 contains missing or non-finite paired scores.",
      call. = FALSE
    )
  }

  expected <- analysis_data$remedial_score_max -
    analysis_data$diagnostic_score

  if (
    !isTRUE(all.equal(
      as.numeric(analysis_data$score_change_max),
      as.numeric(expected),
      tolerance = 1e-8
    ))
  ) {
    stop(
      "score_change_max must equal remedial_score_max - diagnostic_score.",
      call. = FALSE
    )
  }

  if (nrow(analysis_data) < 3L) {
    stop("RQ1 requires at least three paired observations.", call. = FALSE)
  }

  message(
    "\nRunning RQ1 Diagnostic versus maximum Remedial score analysis..."
  )

  list(
    descriptive = run_rq1_descriptive(analysis_data),
    trajectories = run_rq1_trajectories(analysis_data),
    normality = run_rq1_normality_test(analysis_data),
    paired_t_test = run_rq1_paired_t_test(analysis_data),
    wilcoxon_test = run_rq1_wilcoxon_test(analysis_data),
    effect_sizes = calculate_rq1_effect_sizes(analysis_data)
  )
}
