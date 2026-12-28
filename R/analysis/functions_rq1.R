############################################################
# ANALYSIS : RQ1 PAIRED SCORE CHANGE
############################################################

run_rq1_descriptive <- function(rq1_dataset) {
  variables <- c("diagnostic_score", "remedial_score", "score_change")

  dplyr::bind_rows(lapply(variables, function(variable) {
    x <- rq1_dataset[[variable]]

    tibble::tibble(
      variable = variable,
      n = sum(!is.na(x)),
      mean = mean(x),
      sd = stats::sd(x),
      median = stats::median(x),
      iqr = stats::IQR(x),
      minimum = min(x),
      maximum = max(x)
    )
  }))
}

# Individual trajectories (README RQ1)
run_rq1_trajectories <- function(rq1_dataset) {
  individual <- rq1_dataset |>
    dplyr::mutate(
      trajectory = factor(
        dplyr::case_when(
          score_change > 0 ~ "Naik",
          score_change < 0 ~ "Turun",
          TRUE ~ "Tetap"
        ),
        levels = c("Naik", "Tetap", "Turun")
      )
    )

  summary <- individual |>
    dplyr::count(trajectory, .drop = FALSE) |>
    dplyr::mutate(proportion = n / sum(n))

  list(individual = individual, summary = summary)
}

run_rq1_normality_test <- function(rq1_dataset) {
  result <- stats::shapiro.test(rq1_dataset$score_change)

  tibble::tibble(
    test = "Shapiro-Wilk",
    variable = "score_change",
    statistic = unname(result$statistic),
    p_value = result$p.value
  )
}

run_rq1_paired_t_test <- function(rq1_dataset) {
  differences <- rq1_dataset$score_change

  result <- stats::t.test(
    rq1_dataset$remedial_score,
    rq1_dataset$diagnostic_score,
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
    conf_high = result$conf.int[2]
  )
}

run_rq1_wilcoxon_test <- function(rq1_dataset) {
  result <- stats::wilcox.test(
    rq1_dataset$remedial_score,
    rq1_dataset$diagnostic_score,
    paired = TRUE,
    conf.int = TRUE,
    exact = FALSE
  )

  tibble::tibble(
    test = "Wilcoxon signed-rank",
    n = nrow(rq1_dataset),
    statistic = unname(result$statistic),
    p_value = result$p.value,
    conf_low = result$conf.int[1],
    conf_high = result$conf.int[2]
  )
}

calculate_rq1_effect_sizes <- function(rq1_dataset) {
  differences <- rq1_dataset$score_change
  difference_sd <- stats::sd(differences)

  if (!is.finite(difference_sd) || difference_sd == 0) {
    stop("Cannot calculate Cohen's dz: zero variance.", call. = FALSE)
  }

  nonzero <- differences[differences != 0]
  ranks <- rank(abs(nonzero))

  tibble::tibble(
    effect_size = c("Cohen's dz", "Matched-pairs rank-biserial correlation"),
    estimate = c(
      mean(differences) / difference_sd,
      sum(sign(nonzero) * ranks) / sum(ranks)
    ),
    n = c(length(differences), length(nonzero))
  )
}

run_rq1_analysis <- function(rq1_dataset) {
  validate_model_input(
    rq1_dataset,
    c("student_id", "diagnostic_score", "remedial_score", "score_change"),
    "rq1_dataset"
  )

  message("\nRunning RQ1 paired score analysis...")

  list(
    descriptive = run_rq1_descriptive(rq1_dataset),
    trajectories = run_rq1_trajectories(rq1_dataset),
    normality = run_rq1_normality_test(rq1_dataset),
    paired_t_test = run_rq1_paired_t_test(rq1_dataset),
    wilcoxon_test = run_rq1_wilcoxon_test(rq1_dataset),
    effect_sizes = calculate_rq1_effect_sizes(rq1_dataset)
  )
}
