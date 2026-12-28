############################################################
# ANALYSIS : RQ2 PREDICTORS OF CORRECT RESPONSES
############################################################

RQ2_PREDICTORS <- c(
  "diagnostic_score",
  "duration_diagnostic_seconds",
  "duration_item_seconds"
)

# Student-level predictors are standardized over unique students, so that
# 1 SD means 1 SD between students (not weighted by number of responses).
prepare_rq2_model_data <- function(rq2_dataset) {
  required <- c("student_id", "item", "package", "correctness", RQ2_PREDICTORS)
  validate_model_input(rq2_dataset, required, "rq2_dataset")

  model_data <- rq2_dataset |>
    dplyr::select(dplyr::all_of(required)) |>
    dplyr::mutate(
      student_id = factor(student_id),
      package = droplevels(factor(package)),
      item = factor(item),
      package_item = interaction(package, item, sep = "__", drop = TRUE),
      correctness = as.integer(correctness)
    )

  if (anyNA(model_data)) {
    stop("RQ2 model data contains missing values.", call. = FALSE)
  }

  if (!all(model_data$correctness %in% c(0L, 1L))) {
    stop("correctness must contain only 0 and 1.", call. = FALSE)
  }

  students <- !duplicated(model_data$student_id)
  student_level <- c("diagnostic_score", "duration_diagnostic_seconds")

  for (column in RQ2_PREDICTORS) {
    reference <- model_data[[column]]
    if (column %in% student_level) {
      reference <- reference[students]
    }

    center <- mean(reference)
    spread <- stats::sd(reference)

    if (!is.finite(spread) || spread == 0) {
      stop("Cannot standardize predictor: ", column, call. = FALSE)
    }

    model_data[[paste0(column, "_z")]] <- (model_data[[column]] - center) /
      spread
  }

  model_data
}

# Predictor screening before fitting (README 7.2)
screen_rq2_predictors <- function(model_data) {
  distribution <- dplyr::bind_rows(lapply(RQ2_PREDICTORS, function(column) {
    x <- model_data[[column]]
    q <- stats::quantile(x, c(0.25, 0.5, 0.75), names = FALSE)
    fence <- 1.5 * (q[3] - q[1])

    tibble::tibble(
      variable = column,
      n = length(x),
      minimum = min(x),
      median = q[2],
      mean = mean(x),
      maximum = max(x),
      n_outliers_iqr = sum(x < q[1] - fence | x > q[3] + fence)
    )
  }))

  list(
    distribution = distribution,
    correlation = stats::cor(model_data[RQ2_PREDICTORS], method = "spearman")
  )
}

tidy_rq2_odds_ratios <- function(model) {
  broom.mixed::tidy(
    model,
    effects = "fixed",
    conf.int = TRUE,
    exponentiate = TRUE
  )
}

# Sensitivity: log durations, and package as an extra fixed effect
run_rq2_sensitivity <- function(model_data) {
  log_data <- model_data |>
    dplyr::mutate(
      duration_diagnostic_seconds_z = as.numeric(scale(log1p(
        duration_diagnostic_seconds
      ))),
      duration_item_seconds_z = as.numeric(scale(log1p(duration_item_seconds)))
    )

  log_model <- fit_rq2_glmm(log_data)

  package_model <- fit_rq2_model(
    correctness ~ diagnostic_score_z +
      duration_diagnostic_seconds_z +
      duration_item_seconds_z +
      package +
      (1 | student_id) +
      (1 | package_item),
    model_data
  )

  validate_model_fit(log_model, "RQ2 log-duration model")
  validate_model_fit(package_model, "RQ2 package model")

  list(
    log_duration = tidy_rq2_odds_ratios(log_model),
    with_package = tidy_rq2_odds_ratios(package_model)
  )
}

run_rq2_diagnostics <- function(model) {
  residuals <- DHARMa::simulateResiduals(model, n = 1000, plot = FALSE)

  list(
    convergence = model@optinfo$conv,
    singularity = lme4::isSingular(model),
    collinearity = performance::check_collinearity(model),
    uniformity = DHARMa::testUniformity(residuals, plot = FALSE),
    dispersion = DHARMa::testDispersion(residuals, plot = FALSE),
    outliers = DHARMa::testOutliers(residuals, plot = FALSE),
    simulated_residuals = residuals
  )
}

# Population-averaged probabilities: integrate over the random intercepts.
# Setting them to zero (re.form = NA) alone would bias the calibration.
run_rq2_calibration <- function(model, model_data) {
  total_sd <- sqrt(sum(as.data.frame(lme4::VarCorr(model))$vcov))
  nodes <- total_sd * stats::qnorm((seq_len(200) - 0.5) / 200)
  eta <- stats::predict(model, type = "link", re.form = NA)

  model_data |>
    dplyr::mutate(
      predicted = vapply(
        eta,
        function(e) mean(stats::plogis(e + nodes)),
        numeric(1)
      ),
      prediction_group = dplyr::ntile(predicted, 10)
    ) |>
    dplyr::group_by(prediction_group) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean_predicted = mean(predicted),
      observed_proportion = mean(correctness),
      .groups = "drop"
    )
}

summarise_rq2_models <- function(models) {
  tibble::tibble(
    model = names(models),
    observations = vapply(models, stats::nobs, numeric(1)),
    parameters = vapply(
      models,
      function(m) attr(stats::logLik(m), "df"),
      numeric(1)
    ),
    log_likelihood = vapply(
      models,
      function(m) as.numeric(stats::logLik(m)),
      numeric(1)
    ),
    AIC = vapply(models, stats::AIC, numeric(1)),
    BIC = vapply(models, stats::BIC, numeric(1))
  )
}

run_rq2_analysis <- function(rq2_dataset) {
  message("\nRunning RQ2 GLMM analysis...")

  model_data <- prepare_rq2_model_data(rq2_dataset)
  screening <- screen_rq2_predictors(model_data)

  null_model <- fit_rq2_null_model(model_data)
  attempt_model <- fit_rq2_attempt_model(model_data)
  model <- fit_rq2_glmm(model_data)

  validate_model_fit(null_model, "RQ2 null model")
  validate_model_fit(attempt_model, "RQ2 attempt model")
  validate_model_fit(model, "RQ2 learning model")

  list(
    model_data = model_data,
    screening = screening,
    null_model = null_model,
    attempt_model = attempt_model,
    model = model,
    odds_ratios = tidy_rq2_odds_ratios(model),
    comparison = stats::anova(null_model, attempt_model, model),
    model_summary = summarise_rq2_models(
      list(Null = null_model, Attempt = attempt_model, Learning = model)
    ),
    diagnostics = run_rq2_diagnostics(model),
    calibration = run_rq2_calibration(model, model_data),
    sensitivity = run_rq2_sensitivity(model_data)
  )
}
