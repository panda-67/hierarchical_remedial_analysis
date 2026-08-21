############################################################
# PREPARE DATA
############################################################

prepare_multilevel_data <- function(data) {
  data |>
    dplyr::filter(
      attempt %in% c("Diagnostic", "Remedial1")
    ) |>
    dplyr::mutate(
      correct = as.integer(correct),
      attempt = factor(
        attempt,
        levels = c(
          "Diagnostic",
          "Remedial1"
        )
      ),
      package = droplevels(factor(package)),
      school = droplevels(factor(school)),
      class = droplevels(factor(class)),
      topic = droplevels(factor(topic)),
      nis = droplevels(factor(nis))
    )
}

############################################################
# HIERARCHY SUMMARY
############################################################

hierarchy_summary <- function(data) {
  list(
    schools = dplyr::n_distinct(data$school),
    classes = dplyr::n_distinct(
      interaction(data$school, data$class)
    ),
    students = dplyr::n_distinct(data$nis),
    attempts = table(data$attempt),
    observations = nrow(data)
  )
}

############################################################
# MODEL NULL
############################################################

fit_null_model <- function(data) {
  formula <- paste("correct ~ 1 + (1 | nis) + (1 | item)")

  lme4::glmer(
    formula = as.formula(formula),
    family = binomial,
    data = data,
    control = lme4::glmerControl(
      optimizer = "bobyqa"
    )
  )
}

############################################################
# MODEL ATTEMPT
############################################################

fit_attempt_model <- function(data) {
  formula <- paste(
    "correct ~ skor_diag_z + durasi_diag_z + (1 | nis) + (1 | item)"
  )

  lme4::glmer(
    formula = as.formula(formula),
    family = binomial,
    data = data,
    control = lme4::glmerControl(
      optimizer = "bobyqa"
    )
  )
}

############################################################
# MODEL LEARNING
############################################################

fit_learning_model <- function(data) {
  formula <- paste(
    "correct ~ skor_diag_z + durasi_diag_z + durasi_soal_z +
    (1 | nis) + (1 | item)"
  )

  lme4::glmer(
    formula = as.formula(formula),
    family = binomial,
    data = data,
    control = lme4::glmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 2e5)
    )
  )
}

############################################################
# MODEL GROWTH
############################################################

fit_growth_model <- function(data) {
  formula <- paste("correct ~ attempt + item + (attempt | nis)")

  lme4::glmer(
    formula = as.formula(formula),
    family = binomial,
    data = data,
    control = lme4::glmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 2e5)
    )
  )
}

############################################################
# MODEL REMEDIAL PROCESS
############################################################

fit_full_model <- function(data) {
  formula <- paste("correct ~ item + package + durasi_soal_z + (1 | nis)")

  lme4::glmer(
    formula = as.formula(formula),
    family = binomial(link = "logit"),
    data = data,
    control = lme4::glmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 2e5)
    )
  )
}

############################################################
# INTRACLASS CORRELATION COEFFICIENT (ICC)
############################################################

calculate_icc <- function(model) {
  vc <- as.data.frame(
    lme4::VarCorr(model)
  )

  residual_var <- (pi^2) / 3

  random_effects <-
    vc |>
    dplyr::filter(
      var1 == "(Intercept)"
    ) |>
    dplyr::select(
      Level = grp,
      Variance = vcov
    )

  total_var <-
    sum(random_effects$Variance) +
    residual_var

  result <-
    random_effects |>
    dplyr::mutate(
      ICC = Variance / total_var,
      ICC_percent = ICC * 100
    )

  attr(
    result,
    "total_icc"
  ) <- sum(result$ICC)

  result
}
