############################################################
# FUNCTIONS: RQ1 VISUALIZATION
#
# Research Question 1:
# Diagnostic and terminal Remedial score comparison
#
# Independent visualization module.
# No dependency on functions_visualization_common.R
############################################################

# 1. Prepare visualization data -------------------------------------------

prepare_rq1_visualization_data <- function(
  rq1_dataset,
  student_paired,
  rq1_results
) {
  required_rq1 <- c(
    "student_id",
    "diagnostic_score",
    "remedial_score",
    "score_change",
    "terminal_package"
  )

  required_student <- c(
    "student_id",
    "n_answered_terminal",
    "n_correct_terminal",
    "score_remedial_terminal"
  )

  missing_rq1 <- setdiff(
    required_rq1,
    names(rq1_dataset)
  )

  missing_student <- setdiff(
    required_student,
    names(student_paired)
  )

  if (length(missing_rq1) > 0) {
    stop(
      "Missing RQ1 columns: ",
      paste(missing_rq1, collapse = ", ")
    )
  }

  if (length(missing_student) > 0) {
    stop(
      "Missing student_paired columns: ",
      paste(missing_student, collapse = ", ")
    )
  }

  if (!"trajectories" %in% names(rq1_results)) {
    stop("RQ1 trajectory results are unavailable.")
  }

  trajectory_data <- rq1_results$trajectories$individual

  if (is.null(trajectory_data)) {
    stop("RQ1 individual trajectory data are unavailable.")
  }

  required_trajectory <- c(
    "student_id",
    "trajectory"
  )

  missing_trajectory <- setdiff(
    required_trajectory,
    names(trajectory_data)
  )

  if (length(missing_trajectory) > 0) {
    stop(
      "Missing trajectory columns: ",
      paste(missing_trajectory, collapse = ", ")
    )
  }

  completion_data <- student_paired |>
    dplyr::filter(pair_included) |>
    dplyr::select(
      student_id,
      n_answered_terminal,
      n_correct_terminal,
      score_remedial_terminal
    ) |>
    dplyr::mutate(
      completion_rate = n_answered_terminal / 10 * 100,

      accuracy_answered = dplyr::if_else(
        n_answered_terminal > 0,
        n_correct_terminal / n_answered_terminal * 100,
        NA_real_
      )
    )

  visualization_data <- rq1_dataset |>
    dplyr::left_join(
      completion_data,
      by = "student_id"
    ) |>
    dplyr::left_join(
      trajectory_data |>
        dplyr::select(
          student_id,
          trajectory
        ),
      by = "student_id"
    ) |>
    dplyr::mutate(
      terminal_package = factor(
        terminal_package,
        levels = c("A", "B", "C")
      ),

      trajectory = factor(
        trajectory,
        levels = c("Naik", "Tetap", "Turun")
      )
    )

  if (anyNA(visualization_data$completion_rate)) {
    stop(
      "Completion rate contains missing values ",
      "for observations in rq1_dataset."
    )
  }

  if (
    any(
      abs(
        visualization_data$remedial_score -
          visualization_data$score_remedial_terminal
      ) >
        1e-10,
      na.rm = TRUE
    )
  ) {
    stop(
      "Remedial score mismatch between ",
      "rq1_dataset and student_paired."
    )
  }

  visualization_data
}


# 2. Paired Diagnostic and Remedial scores -------------------------------

plot_rq1_paired_scores <- function(data) {
  plot_data <- data |>
    dplyr::select(
      student_id,
      diagnostic_score,
      remedial_score
    ) |>
    tidyr::pivot_longer(
      cols = c(
        diagnostic_score,
        remedial_score
      ),
      names_to = "assessment",
      values_to = "score"
    ) |>
    dplyr::mutate(
      assessment = factor(
        assessment,
        levels = c(
          "diagnostic_score",
          "remedial_score"
        ),
        labels = c(
          "Diagnostic",
          "Terminal Remedial"
        )
      )
    )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = assessment,
      y = score,
      group = student_id
    )
  ) +
    ggplot2::geom_line(
      color = "#A0A0A0",
      alpha = 0.13,
      linewidth = 0.35
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        color = assessment
      ),
      alpha = 0.35,
      size = 1.5
    ) +
    ggplot2::stat_summary(
      ggplot2::aes(
        group = assessment,
        color = assessment
      ),
      fun = mean,
      geom = "point",
      size = 4
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "Diagnostic" = "#0072B2",
        "Terminal Remedial" = "#D55E00"
      )
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = ggplot2::expansion(mult = c(0, 0.03))
    ) +
    ggplot2::labs(
      title = "Diagnostic and Terminal Remedial Scores",
      subtitle = "Paired observations for 308 students",
      x = NULL,
      y = "Score (%)",
      color = "Assessment",
      caption = paste(
        "Each line represents one student.",
        "Points represent individual scores;",
        "larger points represent group means."
      )
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.caption = ggplot2::element_text(
        size = 9,
        color = "grey40"
      )
    )
}


# 3. Distribution of trajectories -----------------------------------------

prepare_rq1_package_trajectory_data <- function(
  rq1_dataset
) {
  rq1_dataset |>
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
        )
      )
    )
}


plot_rq1_package_trajectories <- function(data) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = stage,
      y = score,
      group = student_id
    )
  ) +
    ggplot2::geom_line(
      alpha = 0.12,
      color = "grey50"
    ) +
    ggplot2::geom_point(
      alpha = 0.12,
      size = 0.8
    ) +
    ggplot2::stat_summary(
      ggplot2::aes(
        group = 1
      ),
      fun = mean,
      geom = "line",
      linewidth = 1.2,
      color = "#0072B2"
    ) +
    ggplot2::stat_summary(
      ggplot2::aes(
        group = 1
      ),
      fun = mean,
      geom = "point",
      size = 3,
      color = "#0072B2"
    ) +
    ggplot2::labs(
      title = "Diagnostic and Remedial Package Score Trajectories",
      subtitle = paste(
        "Individual student scores across Diagnostic,",
        "Package A, Package B, and Package C"
      ),
      x = "Assessment stage",
      y = "Score"
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20)
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      panel.grid.minor = ggplot2::element_blank()
    )
}


# 3.1. Diagnostic versus Maximum Remedial -------------------------------

plot_rq1_max_comparison <- function(data) {
  required_columns <- c(
    "student_id",
    "diagnostic_score",
    "remedial_score_max"
  )

  validate_required_columns(
    data = data,
    required_columns = required_columns,
    object_name = "RQ1 comparison data"
  )

  comparison_long <- data |>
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
      n = dplyr::n(),
      mean = mean(score),
      se = stats::sd(score) / sqrt(n),
      ci_low = mean - stats::qt(0.975, df = n - 1) * se,
      ci_high = mean + stats::qt(0.975, df = n - 1) * se,
      .groups = "drop"
    )

  assessment_colors <- c(
    "Diagnostic" = "#2878B5",
    "Maximum Remedial" = "#E87524"
  )

  ggplot2::ggplot() +
    ggplot2::geom_line(
      data = comparison_long,
      ggplot2::aes(
        x = assessment,
        y = score,
        group = student_id
      ),
      color = "grey65",
      alpha = 0.25,
      linewidth = 0.4
    ) +
    ggplot2::geom_point(
      data = comparison_long,
      ggplot2::aes(
        x = assessment,
        y = score,
        color = assessment
      ),
      alpha = 0.25,
      size = 1.2
    ) +
    ggplot2::geom_line(
      data = comparison_summary,
      ggplot2::aes(
        x = assessment,
        y = mean,
        group = 1
      ),
      color = "#343A40",
      linewidth = 1.1
    ) +
    ggplot2::geom_point(
      data = comparison_summary,
      ggplot2::aes(
        x = assessment,
        y = mean,
        color = assessment
      ),
      size = 4
    ) +
    ggplot2::geom_errorbar(
      data = comparison_summary,
      ggplot2::aes(
        x = assessment,
        ymin = ci_low,
        ymax = ci_high,
        color = assessment
      ),
      width = 0.12,
      linewidth = 0.9
    ) +
    ggplot2::scale_color_manual(
      values = assessment_colors
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 10)
    ) +
    ggplot2::labs(
      title = "Diagnostic versus Maximum Remedial Score",
      subtitle = paste(
        "Paired student scores;",
        "points and lines represent individual students"
      ),
      x = NULL,
      y = "Score",
      color = "Assessment",
      caption = "Error bars represent 95% confidence intervals of the mean."
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold")
    )
}


# 3.2. Diagnostic -> Package A -> B -> C -------------------------------

plot_rq1_package_trajectories <- function(data) {
  required_columns <- c(
    "stage",
    "n",
    "mean",
    "ci_low",
    "ci_high"
  )

  validate_required_columns(
    data = data,
    required_columns = required_columns,
    object_name = "RQ1 trajectory summary"
  )

  stage_colors <- c(
    "Diagnostic" = "#2878B5",
    "Package A" = "#2A9D8F",
    "Package B" = "#E9C46A",
    "Package C" = "#E76F51"
  )

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = stage,
      y = mean,
      group = 1
    )
  ) +
    ggplot2::geom_line(
      color = "grey45",
      linewidth = 1
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = ci_low,
        ymax = ci_high,
        color = stage
      ),
      width = 0.12,
      linewidth = 0.8,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        color = stage
      ),
      size = 4
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = paste0("n = ", n),
        color = stage
      ),
      vjust = -1.2,
      size = 3.5,
      show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(
      values = stage_colors
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 10)
    ) +
    ggplot2::labs(
      title = "Remedial Score Trajectory",
      subtitle = paste(
        "Diagnostic and adaptive Remedial packages",
        "with available observations at each stage"
      ),
      x = "Assessment Stage",
      y = "Mean Score",
      color = "Assessment Stage",
      caption = paste(
        "Error bars represent 95% confidence intervals.",
        "Package B and C are adaptively administered;",
        "sample sizes differ across stages."
      )
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold")
    )
}

# 4. Distribution of score changes ---------------------------------------

plot_rq1_score_change <- function(data) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = score_change
    )
  ) +
    ggplot2::geom_histogram(
      binwidth = 5,
      boundary = 0,
      fill = "#0072B2",
      color = "white",
      linewidth = 0.3
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      color = "#D55E00",
      linetype = "dashed",
      linewidth = 0.8
    ) +
    ggplot2::geom_vline(
      xintercept = mean(data$score_change, na.rm = TRUE),
      color = "#009E73",
      linewidth = 0.9
    ) +
    ggplot2::labs(
      title = "Distribution of Score Changes",
      subtitle = "Terminal Remedial score minus Diagnostic score",
      x = "Score change (percentage points)",
      y = "Number of students",
      caption = paste(
        "Dashed line: no change.",
        "Green line: mean score change."
      )
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      panel.grid.minor = ggplot2::element_blank()
    )
}


# 4. Score changes by terminal package -----------------------------------

plot_rq1_package_comparison <- function(data) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = terminal_package,
      y = score_change,
      fill = terminal_package
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0,
      color = "grey40",
      linetype = "dashed",
      linewidth = 0.7
    ) +
    ggplot2::geom_boxplot(
      width = 0.55,
      alpha = 0.65,
      outlier.shape = NA,
      linewidth = 0.6
    ) +
    ggplot2::geom_jitter(
      ggplot2::aes(
        color = terminal_package
      ),
      width = 0.12,
      height = 0,
      alpha = 0.45,
      size = 1.8
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "A" = "#009E73",
        "B" = "#E69F00",
        "C" = "#D55E00"
      ),
      drop = FALSE
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "A" = "#009E73",
        "B" = "#E69F00",
        "C" = "#D55E00"
      ),
      guide = "none",
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Score Changes by Terminal Package",
      subtitle = "Descriptive comparison across adaptive terminal packages",
      x = "Terminal package",
      y = "Score change (percentage points)",
      fill = "Terminal package",
      caption = paste(
        "Groups are defined by adaptive progression;",
        "differences are not causal package effects."
      )
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}


# 5. Completion rate by terminal package -------------------------------

plot_rq1_completion_by_package <- function(data) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = terminal_package,
      y = completion_rate,
      fill = terminal_package
    )
  ) +
    ggplot2::geom_boxplot(
      width = 0.55,
      alpha = 0.65,
      outlier.shape = NA
    ) +
    ggplot2::geom_jitter(
      ggplot2::aes(
        color = terminal_package
      ),
      width = 0.12,
      alpha = 0.4,
      size = 1.6
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "A" = "#009E73",
        "B" = "#E69F00",
        "C" = "#D55E00"
      ),
      drop = FALSE
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "A" = "#009E73",
        "B" = "#E69F00",
        "C" = "#D55E00"
      ),
      guide = "none",
      drop = FALSE
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = ggplot2::expansion(mult = c(0, 0.03))
    ) +
    ggplot2::labs(
      title = "Terminal Package Completion Rate",
      subtitle = "Percentage of answered items out of 10",
      x = "Terminal package",
      y = "Completion rate (%)",
      fill = "Terminal package"
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}


# 6. Completion rate and remedial score -------------------------------

plot_rq1_completion_score <- function(data) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = completion_rate,
      y = remedial_score,
      color = terminal_package
    )
  ) +
    ggplot2::geom_point(
      alpha = 0.55,
      size = 2
    ) +
    ggplot2::geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = TRUE,
      color = "grey30",
      linewidth = 0.8
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "A" = "#009E73",
        "B" = "#E69F00",
        "C" = "#D55E00"
      ),
      drop = FALSE
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20)
    ) +
    ggplot2::labs(
      title = "Completion Rate and Terminal Remedial Score",
      subtitle = "Relationship between answered items and total package score",
      x = "Completion rate (%)",
      y = "Terminal Remedial score (%)",
      color = "Terminal package",
      caption = paste(
        "The fitted line is descriptive;",
        "it does not establish a causal relationship."
      )
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}


# 7. Student trajectory distribution ------------------------------------

plot_rq1_trajectories <- function(data) {
  trajectory_summary <- data |>
    dplyr::count(
      trajectory,
      .drop = FALSE
    ) |>
    dplyr::mutate(
      proportion = n / sum(n),
      percentage = proportion * 100
    )

  ggplot2::ggplot(
    trajectory_summary,
    ggplot2::aes(
      x = trajectory,
      y = percentage,
      fill = trajectory
    )
  ) +
    ggplot2::geom_col(
      width = 0.65
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = paste0(
          n,
          " (",
          sprintf("%.1f", percentage),
          "%)"
        )
      ),
      vjust = -0.5,
      size = 3.8
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "Naik" = "#009E73",
        "Tetap" = "#6C757D",
        "Turun" = "#D55E00"
      ),
      drop = FALSE
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 105),
      breaks = seq(0, 100, 20),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(
      title = "Student Score Trajectories",
      subtitle = "Classification based on Diagnostic-to-Remedial score change",
      x = "Trajectory",
      y = "Students (%)",
      fill = "Trajectory"
    ) +
    ggplot2::theme_minimal(
      base_size = 12
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      axis.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank()
    )
}


# 8. Export RQ1 visualizations --------------------------------------------

export_rq1_visualizations <- function(
  rq1_dataset,
  student_paired,
  rq1_results,
  output_dir
) {
  if (!dir.exists(output_dir)) {
    dir.create(
      output_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  visualization_data <- prepare_rq1_visualization_data(
    rq1_dataset = rq1_dataset,
    student_paired = student_paired,
    rq1_results = rq1_results
  )

  plots <- list(
    paired_scores = plot_rq1_paired_scores(
      visualization_data
    ),

    score_change = plot_rq1_score_change(
      visualization_data
    ),

    package_comparison = plot_rq1_package_comparison(
      visualization_data
    ),

    completion_by_package = plot_rq1_completion_by_package(
      visualization_data
    ),

    completion_score = plot_rq1_completion_score(
      visualization_data
    ),

    trajectories = plot_rq1_trajectories(
      visualization_data
    )
  )

  filenames <- c(
    paired_scores = "rq1_paired_scores.png",
    score_change = "rq1_score_change_distribution.png",
    package_comparison = "rq1_score_change_by_terminal_package.png",
    completion_by_package = "rq1_completion_by_terminal_package.png",
    completion_score = "rq1_completion_vs_remedial_score.png",
    trajectories = "rq1_student_trajectories.png"
  )

  dimensions <- list(
    paired_scores = c(9, 6),
    score_change = c(8, 6),
    package_comparison = c(8, 6),
    completion_by_package = c(8, 6),
    completion_score = c(8, 6),
    trajectories = c(8, 6)
  )

  output_paths <- character(length(plots))
  names(output_paths) <- names(plots)

  for (plot_name in names(plots)) {
    output_path <- file.path(
      output_dir,
      filenames[[plot_name]]
    )

    ggplot2::ggsave(
      filename = output_path,
      plot = plots[[plot_name]],
      width = dimensions[[plot_name]][1],
      height = dimensions[[plot_name]][2],
      units = "in",
      dpi = 1200,
      bg = "white"
    )

    output_paths[[plot_name]] <- output_path
  }

  invisible(
    list(
      plots = plots,
      paths = output_paths,
      data = visualization_data
    )
  )
}
