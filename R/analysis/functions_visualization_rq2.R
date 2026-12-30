# ============================================================
# FUNCTIONS VISUALIZATION RQ2
# ============================================================

plot_rq2_odds_ratios <- function(rq2_results) {
  plot_data <- rq2_results$odds_ratios |>
    dplyr::filter(
      .data$effect == "fixed",
      .data$term != "(Intercept)"
    ) |>
    dplyr::mutate(
      predictor = dplyr::recode(
        .data$term,
        diagnostic_score_z = "Diagnostic score",
        duration_diagnostic_seconds_z = "Diagnostic duration",
        duration_item_seconds_z = "Item duration"
      ),
      predictor = factor(
        .data$predictor,
        levels = c(
          "Diagnostic score",
          "Diagnostic duration",
          "Item duration"
        )
      )
    )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$estimate,
      y = .data$predictor
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 1,
      linetype = "dashed",
      color = "grey45"
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        xmin = .data$conf.low,
        xmax = .data$conf.high
      ),
      width = 0.18,
      orientation = "y",
      linewidth = 0.8
    ) +
    ggplot2::geom_point(
      size = 3,
      color = "#0072B2"
    ) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(
      title = "RQ2: Adjusted Odds Ratios",
      subtitle = "Primary hierarchical logistic regression model",
      x = "Odds ratio (log scale), 95% CI",
      y = NULL,
      caption = paste(
        "Odds ratios above 1 indicate higher odds of a correct response.",
        "Model includes random intercepts for student and item."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}


plot_rq2_calibration <- function(rq2_results) {
  calibration_data <- rq2_results$calibration

  ggplot2::ggplot(
    calibration_data,
    ggplot2::aes(
      x = .data$mean_predicted,
      y = .data$observed_proportion
    )
  ) +
    ggplot2::geom_abline(
      intercept = 0,
      slope = 1,
      linetype = "dashed",
      color = "grey45"
    ) +
    ggplot2::geom_line(
      color = "#0072B2",
      linewidth = 0.8
    ) +
    ggplot2::geom_point(
      ggplot2::aes(size = .data$n),
      color = "#D55E00"
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.2)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.2)
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "RQ2: Model Calibration",
      subtitle = "Predicted versus observed response correctness",
      x = "Mean predicted probability",
      y = "Observed proportion correct",
      size = "Observations",
      caption = paste(
        "Each point represents one calibration bin.",
        "The dashed diagonal indicates perfect calibration."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}


plot_rq2_marginal_effects <- function(rq2_results) {
  model <- rq2_results$model
  model_data <- rq2_results$model_data

  predictor_info <- tibble::tibble(
    predictor = c(
      "diagnostic_score_z",
      "duration_diagnostic_seconds_z",
      "duration_item_seconds_z"
    ),
    label = c(
      "Diagnostic score",
      "Diagnostic duration",
      "Item duration"
    )
  )

  prediction_data <- purrr::map_dfr(
    seq_len(nrow(predictor_info)),
    function(i) {
      predictor <- predictor_info$predictor[[i]]

      observed_values <- model_data[[predictor]]
      prediction_range <- stats::quantile(
        observed_values,
        probs = c(0.05, 0.95),
        na.rm = TRUE,
        names = FALSE
      )

      grid <- seq(
        prediction_range[[1]],
        prediction_range[[2]],
        length.out = 100
      )

      newdata <- data.frame(
        diagnostic_score_z = rep(
          stats::median(model_data$diagnostic_score_z),
          length(grid)
        ),
        duration_diagnostic_seconds_z = rep(
          stats::median(
            model_data$duration_diagnostic_seconds_z
          ),
          length(grid)
        ),
        duration_item_seconds_z = rep(
          stats::median(model_data$duration_item_seconds_z),
          length(grid)
        )
      )

      newdata[[predictor]] <- grid

      prediction <- stats::predict(
        model,
        newdata = newdata,
        type = "link",
        re.form = NA,
        se.fit = TRUE,
        allow.new.levels = TRUE
      )

      tibble::tibble(
        predictor = predictor_info$label[[i]],
        predictor_value = grid,
        predicted_probability = stats::plogis(
          prediction$fit
        ),
        ci_lower = stats::plogis(
          prediction$fit - 1.96 * prediction$se.fit
        ),
        ci_upper = stats::plogis(
          prediction$fit + 1.96 * prediction$se.fit
        )
      )
    }
  )

  ggplot2::ggplot(
    prediction_data,
    ggplot2::aes(
      x = .data$predictor_value,
      y = .data$predicted_probability
    )
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = .data$ci_lower,
        ymax = .data$ci_upper
      ),
      fill = "#56B4E9",
      alpha = 0.25
    ) +
    ggplot2::geom_line(
      color = "#0072B2",
      linewidth = 1
    ) +
    ggplot2::facet_wrap(
      ~predictor,
      scales = "free_x",
      ncol = 1
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, 0.2)
    ) +
    ggplot2::labs(
      title = "RQ2: Marginal Effects",
      subtitle = paste(
        "Predicted probability of a correct response",
        "with other predictors held at their medians"
      ),
      x = "Standardized predictor value",
      y = "Predicted probability",
      caption = paste(
        "Shaded areas represent approximate 95% confidence intervals.",
        "Predictions exclude random effects (population-level).",
        "Predictor ranges are restricted to the 5th–95th percentiles."
      )
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold")
    )
}


export_rq2_visualizations <- function(
  rq2_results,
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
    odds_ratios = plot_rq2_odds_ratios(rq2_results),
    calibration = plot_rq2_calibration(rq2_results),
    marginal_effects = plot_rq2_marginal_effects(rq2_results)
  )

  file_names <- c(
    odds_ratios = "rq2_odds_ratios.png",
    calibration = "rq2_calibration.png",
    marginal_effects = "rq2_marginal_effects.png"
  )

  paths <- purrr::imap(
    plots,
    function(plot, name) {
      path <- file.path(
        output_dir,
        file_names[[name]]
      )

      ggplot2::ggsave(
        filename = path,
        plot = plot,
        width = 8,
        height = 6,
        dpi = 300
      )

      path
    }
  )

  list(
    plots = plots,
    paths = paths
  )
}
