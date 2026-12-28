############################################################
# MODELS : RQ3 RANDOM-EFFECT EXTRACTION
############################################################

extract_rq3_random_effects <- function(model) {
  random_effects <- lme4::ranef(model, condVar = TRUE)

  dplyr::bind_rows(lapply(names(random_effects), function(group_name) {
    current <- random_effects[[group_name]]
    post_var <- attr(current, "postVar")

    tibble::tibble(
      grouping_factor = group_name,
      group_level = rownames(current),
      random_intercept = current[[1]],
      conditional_se = sqrt(post_var[1, 1, ])
    )
  }))
}

calculate_rq3_variance_components <- function(model) {
  tibble::as_tibble(as.data.frame(lme4::VarCorr(model))) |>
    dplyr::transmute(
      grouping_factor = .data$grp,
      variance = .data$vcov,
      standard_deviation = .data$sdcor
    )
}

# Latent-scale variance partition, residual = pi^2 / 3.
# Fixed-effect variance is not in the denominator (adjusted ICC).
calculate_rq3_icc <- function(model) {
  components <- calculate_rq3_variance_components(model)
  total <- sum(components$variance) + pi^2 / 3

  dplyr::bind_rows(
    components |>
      dplyr::transmute(
        grouping_factor = .data$grouping_factor,
        variance = .data$variance,
        icc = .data$variance / total
      ),
    tibble::tibble(
      grouping_factor = "residual (logistic)",
      variance = pi^2 / 3,
      icc = (pi^2 / 3) / total
    )
  )
}
