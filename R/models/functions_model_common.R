############################################################
# MODELS : SHARED UTILITIES
############################################################

GLMM_CONTROL <- function() {
  lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
}

validate_model_fit <- function(model, model_name) {
  if (!inherits(model, "merMod")) {
    stop(model_name, " is not a fitted lme4 model.", call. = FALSE)
  }

  messages <- model@optinfo$conv$lme4$messages

  if (length(messages) > 0L) {
    warning(
      model_name,
      " has convergence warnings: ",
      paste(messages, collapse = "; "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}
