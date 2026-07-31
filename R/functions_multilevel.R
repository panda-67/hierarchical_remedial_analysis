############################################################
# FUNCTIONS : MULTILEVEL MODEL
############################################################

# Null Model ---------------------------------------------------------------

fit_null_model <- function(formula, data) {
  lme4::lmer(
    formula = formula,
    data = data,
    REML = TRUE
  )
}

# Random Intercept ---------------------------------------------------------

fit_random_intercept <- function(formula, data) {
  lme4::lmer(
    formula = formula,
    data = data,
    REML = TRUE
  )
}

# Random Slope -------------------------------------------------------------

fit_random_slope <- function(formula, data) {
  lme4::lmer(
    formula = formula,
    data = data,
    REML = TRUE
  )
}

# ICC ----------------------------------------------------------------------

calculate_icc <- function(model) {
  performance::icc(model)
}

# Compare Models -----------------------------------------------------------

compare_models <- function(...) {
  anova(...)
}
