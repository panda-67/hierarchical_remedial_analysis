# ============================================================
# FUNCTIONS VISUALIZATION RQ3
# ============================================================

# ------------------------------------------------------------
# 1. VARIANCE COMPONENTS COMPARISON
# ------------------------------------------------------------

plot_rq3_variance_components <- function(rq3_results) {
  required_columns <- c(
    "grouping_factor",
    "variance_null",
    "variance_learning"
  )

  validate_required_columns(
    rq3_results$variance_comparison,
    required_columns,
    "RQ3 variance comparison"
  )

  plot_data <- rq3_results$variance_comparison |>
    tidyr::pivot_longer(
      cols = c(
        "variance_null",
        "variance_learning"
      ),
      names_to = "model",
      values_to = "variance"
    ) |>
    dplyr::mutate(
      model = dplyr::recode(
        .data$model,
        variance_null = "Null model",
        variance_learning = "Learning model"
      ),
      grouping_factor = dplyr::recode(
        .data$grouping_factor,
        student_id = "Between-student",
        item = "Between-item"
      ),
      model = factor(
        .data$model,
        levels = c("Null model", "Learning model")
      )
    )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$grouping_factor,
      y = .data$variance,
      fill = .data$model
    )
  ) +
    ggplot2::geom_col(
      position = ggplot2::position_dodge(width = 0.75),
      width = 0.65
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "Null model" = "#999999",
        "Learning model" = "#0072B2"
      )
    ) +
    ggplot2::labs(
      title = "RQ3: Random-Effect Variance Components",
      subtitle = "Comparison between null and learning models",
      x = NULL,
      y = "Variance",
      fill = "Model",
      caption = paste(
        "Between-student and between-item random-intercept variances.",
        "Logistic residual variance is excluded from this comparison."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}


# ------------------------------------------------------------
# 2. VARIANCE PARTITION
# ------------------------------------------------------------

plot_rq3_variance_partition <- function(rq3_results) {
  null_data <- rq3_results$variance_partition_null |>
    dplyr::mutate(
      model = "Null model"
    )

  learning_data <- rq3_results$variance_partition_learning |>
    dplyr::mutate(
      model = "Learning model"
    )

  plot_data <- dplyr::bind_rows(
    null_data,
    learning_data
  ) |>
    dplyr::mutate(
      model = factor(
        .data$model,
        levels = c("Null model", "Learning model")
      ),
      component = dplyr::recode(
        .data$grouping_factor,
        student_id = "Between-student",
        item = "Between-item",
        logistic_residual = "Logistic residual"
      ),
      component = factor(
        .data$component,
        levels = c(
          "Between-student",
          "Between-item",
          "Logistic residual"
        )
      )
    )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$model,
      y = .data$variance_share_percent,
      fill = .data$component
    )
  ) +
    ggplot2::geom_col(
      width = 0.65,
      color = "white",
      linewidth = 0.3
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = sprintf(
          "%.1f%%",
          .data$variance_share_percent
        )
      ),
      position = ggplot2::position_stack(vjust = 0.5),
      size = 3.5,
      color = "white"
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "Between-student" = "#0072B2",
        "Between-item" = "#D55E00",
        "Logistic residual" = "#999999"
      )
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::labs(
      title = "RQ3: Variance Partition",
      subtitle = "Proportion of total latent-scale variance",
      x = NULL,
      y = "Variance share (%)",
      fill = "Variance component",
      caption = paste(
        "Residual variance is distribution-specific for the",
        "logistic model (pi squared / 3)."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}


# ------------------------------------------------------------
# 3. RANDOM-EFFECTS CATERPILLAR PLOT
# ------------------------------------------------------------

plot_rq3_random_effects <- function(
  rq3_results,
  grouping_factor
) {
  if (
    !grouping_factor %in%
      c(
        "student_id",
        "item"
      )
  ) {
    stop(
      "grouping_factor must be 'student_id' or 'item'.",
      call. = FALSE
    )
  }

  required_columns <- c(
    "grouping_factor",
    "group_level",
    "random_intercept",
    "conditional_se"
  )

  validate_required_columns(
    rq3_results$random_effects,
    required_columns,
    "RQ3 random effects"
  )
  plot_data <- rq3_results$random_effects |>
    dplyr::filter(
      .data$grouping_factor == .env$grouping_factor
    ) |>
    dplyr::mutate(
      ci_lower = .data$random_intercept -
        1.96 * .data$conditional_se,
      ci_upper = .data$random_intercept +
        1.96 * .data$conditional_se
    ) |>
    dplyr::arrange(.data$random_intercept) |>
    dplyr::mutate(
      group_level_plot = factor(
        .data$group_level,
        levels = .data$group_level
      )
    )

  if (nrow(plot_data) == 0L) {
    stop(
      "No random-effect observations found for ",
      grouping_factor,
      ".",
      call. = FALSE
    )
  }

  is_student <- grouping_factor == "student_id"

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$random_intercept,
      y = .data$group_level_plot
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      color = "grey45"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(
        x = .data$ci_lower,
        xend = .data$ci_upper,
        yend = .data$group_level_plot
      ),
      color = "grey55",
      linewidth = 0.45
    ) +
    ggplot2::geom_point(
      color = "#0072B2",
      size = if (is_student) 1.5 else 2.8
    ) +
    ggplot2::labs(
      title = if (is_student) {
        "RQ3: Student Random Intercepts"
      } else {
        "RQ3: Item Random Intercepts"
      },
      subtitle = paste(
        "Conditional modes with approximate 95% intervals"
      ),
      x = "Random intercept (log-odds scale)",
      y = if (is_student) {
        "Students (ordered by estimate)"
      } else {
        "Item"
      },
      caption = paste(
        "Intervals are calculated as conditional mode +/- 1.96 SE.",
        "Estimates are conditional modes (shrunken estimates)."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.y = if (is_student) {
        ggplot2::element_blank()
      } else {
        ggplot2::element_text(size = 9)
      },
      axis.ticks.y = if (is_student) {
        ggplot2::element_blank()
      } else {
        ggplot2::element_line()
      }
    )
}


# ------------------------------------------------------------
# 4. EXPORT RQ3 VISUALIZATIONS
# ------------------------------------------------------------

export_rq3_visualizations <- function(
  rq3_results,
  output_dir
) {
  if (!dir.exists(output_dir)) {
    dir.create(
      output_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  plots <- list(
    variance_components = plot_rq3_variance_components(
      rq3_results
    ),
    variance_partition = plot_rq3_variance_partition(
      rq3_results
    ),
    student_random_effects = plot_rq3_random_effects(
      rq3_results,
      grouping_factor = "student_id"
    ),
    item_random_effects = plot_rq3_random_effects(
      rq3_results,
      grouping_factor = "item"
    )
  )

  file_names <- c(
    variance_components = "rq3_variance_components.png",
    variance_partition = "rq3_variance_partition.png",
    student_random_effects = "rq3_student_random_effects.png",
    item_random_effects = "rq3_item_random_effects.png"
  )

  paths <- purrr::imap(
    plots,
    function(plot, name) {
      path <- file.path(
        output_dir,
        file_names[[name]]
      )

      dimensions <- if (name == "student_random_effects") {
        c(width = 8, height = 12)
      } else {
        c(width = 8, height = 6)
      }

      ggplot2::ggsave(
        filename = path,
        plot = plot,
        width = dimensions[["width"]],
        height = dimensions[["height"]],
        dpi = 900
      )

      path
    }
  )

  list(
    plots = plots,
    paths = paths
  )
}
