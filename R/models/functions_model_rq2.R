############################################################
# MODELS : RQ2 BINOMIAL-LOGIT GLMM
# Random intercepts: student and package-item
############################################################

fit_rq2_model <- function(formula, model_data) {
  lme4::glmer(
    formula,
    family = stats::binomial(link = "logit"),
    data = model_data,
    control = GLMM_CONTROL()
  )
}

fit_rq2_null_model <- function(model_data) {
  fit_rq2_model(
    correctness ~ 1 + (1 | student_id) + (1 | package_item),
    model_data
  )
}

# Student-level (Diagnostic) predictors only
fit_rq2_attempt_model <- function(model_data) {
  fit_rq2_model(
    correctness ~ diagnostic_score_z +
      duration_diagnostic_seconds_z +
      (1 | student_id) +
      (1 | package_item),
    model_data
  )
}

# Primary model (README 7.2): used by RQ2 and RQ3
fit_rq2_glmm <- function(model_data) {
  fit_rq2_model(
    correctness ~ diagnostic_score_z +
      duration_diagnostic_seconds_z +
      duration_item_seconds_z +
      (1 | student_id) +
      (1 | package_item),
    model_data
  )
}
