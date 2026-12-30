############################################################
# ANALYSIS : RQ2 PREDICTORS OF CORRECT RESPONSES
#
# Model sequence:
# 1. Null model
# 2. Attempt model
# 3. Learning model (primary)
# 4. Package-adjusted model (sensitivity)
############################################################

RQ2_PREDICTORS <- c(
  "diagnostic_score",
  "duration_diagnostic_seconds",
  "duration_item_seconds"
)

# PREPARE MODEL DATA -----------------------------------------

prepare_rq2_model_data <- function(rq2_dataset) {
  required <- c(
    "student_id",
    "item",
    "package",
    "correctness",
    RQ2_PREDICTORS
  )

  validate_model_input(
    rq2_dataset,
    required,
    "rq2_dataset"
  )

  model_data <- rq2_dataset |>
    dplyr::select(dplyr::all_of(required)) |>
    dplyr::mutate(
      student_id = factor(student_id),
      package = droplevels(factor(package)),
      item = factor(item),
      correctness = as.integer(correctness)
    )

  if (anyNA(model_data)) {
    stop("RQ2 model data contains missing values.", call. = FALSE)
  }

  if (!all(model_data$correctness %in% c(0L, 1L))) {
    stop("correctness must contain only 0 and 1.", call. = FALSE)
  }

  # Diagnostic score and duration are student-level predictors.
  # Standardize them over unique students, not response rows.
  students <- !duplicated(model_data$student_id)

  student_level <- c(
    "diagnostic_score",
    "duration_diagnostic_seconds"
  )

  for (column in RQ2_PREDICTORS) {
    reference <- model_data[[column]]

    if (column %in% student_level) {
      reference <- reference[students]
    }

    center <- mean(reference)
    spread <- stats::sd(reference)

    if (
      !is.finite(center) ||
        !is.finite(spread) ||
        spread == 0
    ) {
      stop(
        "Cannot standardize predictor: ",
        column,
        call. = FALSE
      )
    }

    model_data[[paste0(column, "_z")]] <-
      (model_data[[column]] - center) / spread
  }

  model_data
}


# PREDICTOR SCREENING ----------------------------------------

screen_rq2_predictors <- function(model_data) {
  distribution <- dplyr::bind_rows(
    lapply(RQ2_PREDICTORS, function(column) {
      x <- model_data[[column]]

      q <- stats::quantile(
        x,
        c(0.25, 0.5, 0.75),
        names = FALSE
      )

      fence <- 1.5 * (q[3] - q[1])

      tibble::tibble(
        variable = column,
        n = length(x),
        minimum = min(x),
        median = q[2],
        mean = mean(x),
        maximum = max(x),
        n_outliers_iqr = sum(
          x < q[1] - fence |
            x > q[3] + fence
        )
      )
    })
  )

  list(
    distribution = distribution,
    correlation = stats::cor(
      model_data[RQ2_PREDICTORS],
      method = "spearman"
    )
  )
}


# ODDS RATIOS ------------------------------------------------

tidy_rq2_odds_ratios <- function(model) {
  broom.mixed::tidy(
    model,
    effects = "fixed",
    conf.int = TRUE,
    exponentiate = TRUE
  )
}


# MODEL DIAGNOSTICS ------------------------------------------

run_rq2_diagnostics <- function(model) {
  simulated_residuals <- DHARMa::simulateResiduals(
    fittedModel = model,
    n = 1000,
    plot = FALSE
  )

  list(
    convergence = model@optinfo$conv,
    singularity = lme4::isSingular(model),
    collinearity = performance::check_collinearity(model),
    uniformity = DHARMa::testUniformity(
      simulated_residuals,
      plot = FALSE
    ),
    dispersion = DHARMa::testDispersion(
      simulated_residuals,
      plot = FALSE
    ),
    outliers = DHARMa::testOutliers(
      simulated_residuals,
      type = "bootstrap",
      plot = FALSE
    ),
    simulated_residuals = simulated_residuals
  )
}

# MODEL CALIBRATION ------------------------------------------

run_rq2_calibration <- function(model, model_data, n_bins = 10L) {
  # Fixed-effects predictions:
  # Random effects are set to zero.
  predicted <- stats::predict(
    model,
    newdata = model_data,
    type = "response",
    re.form = NA,
    allow.new.levels = TRUE
  )

  calibration_data <- tibble::tibble(
    predicted_probability = as.numeric(predicted),
    observed = as.integer(model_data$correctness)
  ) |>
    dplyr::mutate(
      calibration_bin = dplyr::ntile(
        predicted_probability,
        n_bins
      )
    )

  calibration_table <- calibration_data |>
    dplyr::group_by(calibration_bin) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean_predicted = mean(predicted_probability),
      observed_proportion = mean(observed),
      calibration_error = observed_proportion - mean_predicted,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      calibration_bin = as.integer(calibration_bin)
    )

  calibration_table
}

# PACKAGE-ADJUSTED AND LOG-DURATION SENSITIVITY -------------

run_rq2_sensitivity <- function(model_data) {
  # Sensitivity 1:
  # Log-transform duration predictors.
  log_data <- model_data |>
    dplyr::mutate(
      duration_diagnostic_seconds_z = {
        x <- log1p(duration_diagnostic_seconds)
        reference <- x[!duplicated(student_id)]
        (x - mean(reference)) / stats::sd(reference)
      },
      duration_item_seconds_z = {
        x <- log1p(duration_item_seconds)
        (x - mean(x)) / stats::sd(x)
      }
    )

  log_model <- fit_rq2_glmm(log_data)

  # Sensitivity 2:
  # Adjust the primary model for remedial package.
  package_model <- fit_rq2_model(
    correctness ~
      diagnostic_score_z +
      duration_diagnostic_seconds_z +
      duration_item_seconds_z +
      package +
      (1 | student_id) +
      (1 | item),
    model_data
  )

  validate_model_fit(
    log_model,
    "RQ2 log-duration sensitivity model"
  )

  validate_model_fit(
    package_model,
    "RQ2 package-adjusted sensitivity model"
  )

  list(
    log_duration_model = log_model,
    log_duration_odds_ratios = tidy_rq2_odds_ratios(log_model),

    package_adjusted_model = package_model,
    package_adjusted_odds_ratios = tidy_rq2_odds_ratios(package_model),

    package_adjusted_comparison = stats::anova(
      fit_rq2_glmm(model_data),
      package_model
    )
  )
}


# MODEL SUMMARY ----------------------------------------------

summarise_rq2_models <- function(models) {
  tibble::tibble(
    model = names(models),
    observations = vapply(
      models,
      stats::nobs,
      numeric(1)
    ),
    parameters = vapply(
      models,
      function(model) {
        attr(stats::logLik(model), "df")
      },
      numeric(1)
    ),
    log_likelihood = vapply(
      models,
      function(model) {
        as.numeric(stats::logLik(model))
      },
      numeric(1)
    ),
    AIC = vapply(
      models,
      stats::AIC,
      numeric(1)
    ),
    BIC = vapply(
      models,
      stats::BIC,
      numeric(1)
    )
  )
}


# MAIN RQ2 ANALYSIS ------------------------------------------

run_rq2_analysis <- function(rq2_dataset) {
  message("\nRunning RQ2 GLMM analysis...")

  model_data <- prepare_rq2_model_data(rq2_dataset)

  screening <- screen_rq2_predictors(model_data)

  # 1. Null model
  null_model <- fit_rq2_null_model(model_data)

  # 2. Attempt model
  attempt_model <- fit_rq2_attempt_model(model_data)

  # 3. Learning model (primary)
  learning_model <- fit_rq2_glmm(model_data)

  validate_model_fit(null_model, "RQ2 null model")

  validate_model_fit(attempt_model, "RQ2 attempt model")

  validate_model_fit(learning_model, "RQ2 learning model")

  # 4. Sensitivity models
  sensitivity <- run_rq2_sensitivity(model_data)

  package_adjusted_model <- sensitivity$package_adjusted_model

  # Primary sequential comparison.
  # All three models use identical observations.
  primary_comparison <- stats::anova(
    null_model,
    attempt_model,
    learning_model
  )

  # Descriptive model fit summary.
  model_summary <- summarise_rq2_models(
    list(
      Null = null_model,
      Attempt = attempt_model,
      Learning = learning_model,
      Package_Adjusted = package_adjusted_model
    )
  )

  message("RQ2 model fitting completed.")

  list(
    model_data = model_data,
    screening = screening,

    null_model = null_model,
    attempt_model = attempt_model,

    # Preserve this name because RQ3 uses rq2$model.
    model = learning_model,
    learning_model = learning_model,

    package_adjusted_model = package_adjusted_model,

    odds_ratios = tidy_rq2_odds_ratios(learning_model),

    package_adjusted_odds_ratios = sensitivity$package_adjusted_odds_ratios,

    comparison = primary_comparison,
    package_adjusted_comparison = sensitivity$package_adjusted_comparison,

    model_summary = model_summary,

    diagnostics = run_rq2_diagnostics(learning_model),

    calibration = run_rq2_calibration(
      learning_model,
      model_data
    ),

    sensitivity = sensitivity
  )
}
