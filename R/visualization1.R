############################################
###  VISUALIZATION
############################################
###

### Individual Change in Score from Diagnostic to Remedial
###

library(ggplot2)
library(ggeffects)
library(broom.mixed)
library(ggpubr)

score_data <- analysis_data |>
  dplyr::filter(
    !is.na(skor_diag),
    !is.na(skor_rem)
  ) |>
  dplyr::distinct(
    nis,
    skor_diag,
    skor_rem
  ) |>
  tidyr::pivot_longer(
    cols = c(skor_diag, skor_rem),
    names_to = "stage",
    values_to = "score"
  ) |>
  dplyr::mutate(
    stage = factor(
      stage,
      levels = c("skor_diag", "skor_rem"),
      labels = c("Diagnostic", "Remedial")
    )
  )

ggplot(
  score_data,
  aes(
    x = stage,
    y = score,
    group = nis
  )
) +
  geom_line(
    alpha = 0.15
  ) +
  geom_point(
    alpha = 0.35
  ) +
  stat_summary(
    aes(group = 1),
    fun = mean,
    geom = "line",
    linewidth = 1.2
  ) +
  stat_summary(
    aes(group = 1),
    fun = mean,
    geom = "point",
    size = 3
  ) +
  labs(
    x = NULL,
    y = "Score",
    title = "Individual Change in Score from Diagnostic to Remedial"
  ) +
  theme_pubclean()

### Distribution of Learning Gain
###

gain_data <- analysis_data |>
  dplyr::filter(
    !is.na(skor_diag),
    !is.na(skor_rem)
  ) |>
  dplyr::distinct(
    nis,
    skor_diag,
    skor_rem
  ) |>
  dplyr::mutate(
    gain = skor_rem - skor_diag
  )

ggplot(
  gain_data,
  aes(x = gain)
) +
  geom_histogram(
    bins = 20
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    x = "Learning gain (Remedial − Diagnostic)",
    y = "Number of students",
    title = "Distribution of Learning Gain"
  ) +
  theme_pubclean()


### Fixed Effects Predicting Correct Remedial Responses
###

coef_learning <- broom.mixed::tidy(
  model_learning,
  effects = "fixed",
  conf.int = TRUE,
  exponentiate = TRUE
) |>
  dplyr::filter(
    term != "(Intercept)"
  )

ggplot(
  coef_learning,
  aes(
    x = estimate,
    y = reorder(term, estimate)
  )
) +
  geom_point() +
  geom_errorbarh(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    height = 0
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed"
  ) +
  scale_x_log10() +
  labs(
    x = "Odds Ratio (95% CI)",
    y = NULL,
    title = "Fixed Effects Predicting Correct Remedial Responses"
  ) +
  theme_pubclean()

### Predicted Probability of a Correct Response
###

pred_attempt <- ggeffects::ggpredict(
  model_attempt,
  terms = "skor_diag_z [all]"
)

plot(pred_attempt) +
  labs(
    x = "Diagnostic Score (z)",
    y = "Predicted probability of correct response",
    title = "Predicted Probability of a Correct Response"
  ) +
  theme_pubclean()


### Diagnostic Performance and Predicted Remedial Performance
###
### ===============>> Diagnostic Score <<=================== ###
pred_diag <- ggeffects::ggpredict(
  model_learning,
  terms = "skor_diag_z [all]"
)

plot(pred_diag) +
  labs(
    x = "Diagnostic score (z)",
    y = "Predicted probability of correct response",
    title = "Diagnostic Performance and Predicted Remedial Performance"
  ) +
  theme_pubclean()


### ===============>> Diagnostic Duration <<=================== ###
pred_durasi_diag <- ggeffects::ggpredict(
  model_learning,
  terms = "durasi_diag_z [all]"
)

plot(pred_durasi_diag) +
  labs(
    x = "Diagnostic duration (z)",
    y = "Predicted probability of correct response",
    title = "Diagnostic Performance and Predicted Remedial Performance"
  ) +
  theme_pubclean()

### ===============>> Remedial Duration <<=================== ###
pred_durasi_soal <- ggeffects::ggpredict(
  model_learning,
  terms = "durasi_soal_z [all]"
)

plot(pred_durasi_soal) +
  labs(
    x = "Remedial duration (z)",
    y = "Predicted probability of correct response",
    title = "Diagnostic Performance and Predicted Remedial Performance"
  ) +
  theme_pubclean()


### Student Random Effects
###

stud_ranef_learning <- broom.mixed::tidy(
  model_learning,
  effects = "ran_vals",
  conf.int = TRUE
) |>
  dplyr::filter(
    group == "nis"
  )

### Item Random Effects
###

item_ranef_learning <- broom.mixed::tidy(
  model_learning,
  effects = "ran_vals",
  conf.int = TRUE
) |>
  dplyr::filter(
    group == "item"
  )

### ICC Plot
###

icc_data <- calculate_icc(model_null)

ggplot(
  icc_data,
  aes(
    x = reorder(Level, ICC),
    y = ICC
  )
) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    x = NULL,
    y = "Variance contribution",
    title = "Variance Partition in the Null Model"
  ) +
  theme_pubclean()
