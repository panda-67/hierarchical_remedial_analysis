############################################################
# MODELS : RQ3 RANDOM-EFFECTS AND VARIANCE DECOMPOSITION
#
# RQ3 reuses the fitted RQ2 null and learning models.
############################################################

# RANDOM-EFFECT EXTRACTION ----------------------------------

extract_rq3_random_effects <- function(model) {
  random_effects <- lme4::ranef(
    model,
    condVar = TRUE
  )

  dplyr::bind_rows(
    lapply(names(random_effects), function(group_name) {
      current <- random_effects[[group_name]]
      post_var <- attr(current, "postVar")

      conditional_se <- if (!is.null(post_var)) {
        sqrt(post_var[1, 1, ])
      } else {
        rep(NA_real_, nrow(current))
      }

      tibble::tibble(
        grouping_factor = group_name,
        group_level = rownames(current),
        random_intercept = current[[1]],
        conditional_se = conditional_se
      )
    })
  )
}


# RANDOM-EFFECT VARIANCE COMPONENTS -------------------------

calculate_rq3_variance_components <- function(model) {
  variance_components <- as.data.frame(
    lme4::VarCorr(model)
  )

  variance_components |>
    dplyr::filter(
      is.na(.data$var2)
    ) |>
    dplyr::transmute(
      grouping_factor = .data$grp,
      variance = .data$vcov,
      standard_deviation = .data$sdcor
    )
}


# LATENT-SCALE VARIANCE PARTITION ----------------------------

calculate_rq3_variance_partition <- function(model) {
  components <- calculate_rq3_variance_components(
    model
  )

  logistic_residual_variance <- pi^2 / 3

  total_variance <- sum(
    components$variance
  ) +
    logistic_residual_variance

  if (
    !is.finite(total_variance) ||
      total_variance <= 0
  ) {
    stop(
      "Invalid total latent-scale variance.",
      call. = FALSE
    )
  }

  random_partition <- components |>
    dplyr::transmute(
      grouping_factor = .data$grouping_factor,
      component_type = "random_effect",
      variance = .data$variance,
      variance_share = .data$variance / total_variance,
      variance_share_percent = 100 * .data$variance / total_variance
    )

  residual_partition <- tibble::tibble(
    grouping_factor = "logistic_residual",
    component_type = "distribution_specific_residual",
    variance = logistic_residual_variance,
    variance_share = logistic_residual_variance / total_variance,
    variance_share_percent = 100 * logistic_residual_variance / total_variance
  )

  dplyr::bind_rows(
    random_partition,
    residual_partition
  ) |>
    dplyr::mutate(
      total_latent_variance = total_variance
    )
}


# INTRACLASS CORRELATION COEFFICIENTS ------------------------

calculate_rq3_icc <- function(model) {
  calculate_rq3_variance_partition(model) |>
    dplyr::filter(
      .data$component_type == "random_effect"
    ) |>
    dplyr::transmute(
      grouping_factor = .data$grouping_factor,
      variance = .data$variance,
      icc = .data$variance_share,
      icc_percent = .data$variance_share_percent
    )
}


# NULL VERSUS LEARNING VARIANCE COMPARISON -------------------

compare_rq3_variance_components <- function(
  null_model,
  learning_model
) {
  null_components <- calculate_rq3_variance_components(
    null_model
  ) |>
    dplyr::select(grouping_factor, variance_null = variance)

  learning_components <- calculate_rq3_variance_components(
    learning_model
  ) |>
    dplyr::select(grouping_factor, variance_learning = variance)

  comparison <- dplyr::inner_join(
    null_components,
    learning_components,
    by = "grouping_factor"
  )

  if (nrow(comparison) == 0L) {
    stop(
      "No matching random-effect components between null and learning models.",
      call. = FALSE
    )
  }

  comparison |>
    dplyr::mutate(
      absolute_change = variance_null - variance_learning,

      variance_reduction_percent = dplyr::if_else(
        variance_null > 0,
        100 * (variance_null - variance_learning) / variance_null,
        NA_real_
      )
    )
}
