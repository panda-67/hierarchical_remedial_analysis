############################################
###  PUBLICATION-READY VISUALIZATION
###  GLMM / Diagnostic–Remedial Analysis
############################################

library(ggplot2)
library(ggeffects)
library(broom.mixed)
library(dplyr)
library(tidyr)
library(scales)

############################################
### GLOBAL SETTINGS
############################################

dir.create(DIR_FIGURES, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_TABLES, recursive = TRUE, showWarnings = FALSE)

# Publication palette: restrained, color-blind-friendly,
# suitable for print and journal figures.
PUB_COLORS <- c(
  Diagnostic = "#0072B2",
  Remedial = "#D55E00",
  Correct = "#009E73",
  Wrong = "#CC79A7",
  Neutral = "#6C757D",
  Reference = "#6B7280"
)

PUB_THEME <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14,
      margin = margin(b = 8)
    ),
    plot.subtitle = element_text(
      size = 11,
      colour = "grey30",
      margin = margin(b = 12)
    ),
    axis.title = element_text(
      face = "bold"
    ),
    axis.text = element_text(
      colour = "grey20"
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      colour = "grey88",
      linewidth = 0.35
    ),
    panel.grid.major.y = element_line(
      colour = "grey92",
      linewidth = 0.35
    ),
    legend.title = element_text(
      face = "bold"
    ),
    legend.position = "top",
    plot.caption = element_text(
      size = 9,
      colour = "grey35",
      hjust = 0
    )
  )

############################################
### SAVE HELPERS
############################################

save_figure <- function(
  plot,
  filename,
  width = 7,
  height = 5,
  dpi = 600,
  formats = c("png", "pdf")
) {
  dir.create(
    DIR_FIGURES,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stem <- tools::file_path_sans_ext(
    basename(filename)
  )

  if ("png" %in% formats) {
    ggplot2::ggsave(
      filename = file.path(
        DIR_FIGURES,
        paste0(stem, ".png")
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      dpi = dpi,
      bg = "white"
    )
  }

  if ("pdf" %in% formats) {
    ggplot2::ggsave(
      filename = file.path(
        DIR_FIGURES,
        paste0(stem, ".pdf")
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      device = grDevices::cairo_pdf,
      bg = "white"
    )
  }

  invisible(plot)
}


save_table <- function(
  x,
  filename,
  digits = 3
) {
  dir.create(
    DIR_TABLES,
    recursive = TRUE,
    showWarnings = FALSE
  )

  path <- file.path(
    DIR_TABLES,
    paste0(
      tools::file_path_sans_ext(
        basename(filename)
      ),
      ".csv"
    )
  )

  if (is.data.frame(x)) {
    x_out <- x |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, digits)
        )
      )

    utils::write.csv(
      x_out,
      path,
      row.names = FALSE,
      na = ""
    )
  } else {
    utils::write.csv(
      as.data.frame(x),
      path,
      row.names = FALSE,
      na = ""
    )
  }

  invisible(x)
}

############################################
### 1. DIAGNOSTIC → REMEDIAL SCORE CHANGE
############################################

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
      levels = c(
        "skor_diag",
        "skor_rem"
      ),
      labels = c(
        "Diagnostic",
        "Remedial"
      )
    )
  )

score_summary <- score_data |>
  dplyr::group_by(stage) |>
  dplyr::summarise(
    n = dplyr::n(),
    mean = mean(score, na.rm = TRUE),
    sd = sd(score, na.rm = TRUE),
    median = median(score, na.rm = TRUE),
    q1 = quantile(score, 0.25, na.rm = TRUE),
    q3 = quantile(score, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

p_score_change <- ggplot(
  score_data,
  aes(
    x = stage,
    y = score,
    group = nis
  )
) +
  geom_line(
    colour = "grey78",
    linewidth = 0.35,
    alpha = 0.45
  ) +
  geom_point(
    aes(
      colour = stage
    ),
    size = 2.0,
    alpha = 0.60
  ) +
  stat_summary(
    aes(group = 1),
    fun = mean,
    geom = "line",
    colour = "#111827",
    linewidth = 1.25
  ) +
  stat_summary(
    aes(
      group = 1,
      shape = stage
    ),
    fun = mean,
    geom = "point",
    colour = "#111827",
    fill = "white",
    size = 3.6,
    stroke = 1.0
  ) +
  scale_colour_manual(
    values = PUB_COLORS[c("Diagnostic", "Remedial")]
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20)
  ) +
  labs(
    x = NULL,
    y = "Score",
    colour = NULL,
    title = "Individual Change in Performance",
    subtitle = "Paired student scores from diagnostic assessment to remedial assessment"
  ) +
  PUB_THEME +
  theme(
    legend.position = "none"
  )

print(p_score_change)

save_figure(
  p_score_change,
  "fig01_individual_score_change",
  width = 7,
  height = 5
)

save_table(
  score_summary,
  "table01_score_summary"
)

############################################
### 2. LEARNING GAIN DISTRIBUTION
############################################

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

gain_summary <- gain_data |>
  dplyr::summarise(
    n = dplyr::n(),
    mean_gain = mean(gain, na.rm = TRUE),
    sd_gain = sd(gain, na.rm = TRUE),
    median_gain = median(gain, na.rm = TRUE),
    q1 = quantile(gain, 0.25, na.rm = TRUE),
    q3 = quantile(gain, 0.75, na.rm = TRUE),
    improved = sum(gain > 0, na.rm = TRUE),
    unchanged = sum(gain == 0, na.rm = TRUE),
    declined = sum(gain < 0, na.rm = TRUE)
  )

p_gain <- ggplot(
  gain_data,
  aes(x = gain)
) +
  geom_histogram(
    bins = 20,
    fill = "#56B4E9",
    colour = "white",
    linewidth = 0.35
  ) +
  geom_vline(
    xintercept = 0,
    colour = "#D55E00",
    linewidth = 1.0,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = gain_summary$mean_gain,
    colour = "#111827",
    linewidth = 1.0
  ) +
  labs(
    x = "Learning gain (Remedial − Diagnostic)",
    y = "Number of students",
    title = "Distribution of Individual Learning Gain",
    subtitle = paste0(
      "Mean gain = ",
      round(gain_summary$mean_gain, 2),
      " percentage points"
    ),
    caption = "Dashed line = no change; solid line = mean learning gain."
  ) +
  PUB_THEME

print(p_gain)

save_figure(
  p_gain,
  "fig02_learning_gain_distribution",
  width = 7,
  height = 5
)

save_table(
  gain_summary,
  "table02_learning_gain_summary"
)

############################################
### 3. FIXED EFFECTS: ODDS RATIOS
############################################

coef_learning <- broom.mixed::tidy(
  model_learning,
  effects = "fixed",
  conf.int = TRUE,
  exponentiate = TRUE
) |>
  dplyr::filter(
    term != "(Intercept)"
  ) |>
  dplyr::mutate(
    term_label = dplyr::recode(
      term,
      skor_diag_z = "Diagnostic score",
      durasi_diag_z = "Diagnostic duration",
      durasi_soal_z = "Remedial item duration",
      durasi_pembahasan_z = "Discussion duration"
    ),
    term_label = dplyr::coalesce(
      term_label,
      term
    )
  )

p_forest <- ggplot(
  coef_learning,
  aes(
    x = estimate,
    y = reorder(term_label, estimate)
  )
) +
  geom_errorbar(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    width = 0.12,
    linewidth = 0.8,
    colour = "#0072B2"
  ) +
  geom_point(
    size = 3.0,
    colour = "#0072B2"
  ) +
  geom_vline(
    xintercept = 1,
    colour = "#D55E00",
    linewidth = 0.85,
    linetype = "dashed"
  ) +
  scale_x_log10(
    breaks = c(0.25, 0.5, 1, 2, 4)
  ) +
  labs(
    x = "Odds ratio (95% CI)",
    y = NULL,
    title = "Predictors of Correct Remedial Responses",
    subtitle = "Fixed effects from the logistic mixed-effects model"
  ) +
  PUB_THEME

print(p_forest)

save_figure(
  p_forest,
  "fig03_learning_model_forest",
  width = 7,
  height = 5
)

save_table(
  coef_learning,
  "table03_learning_model_fixed_effects"
)

############################################
### 4. ATTEMPT MODEL: PREDICTED PROBABILITY
############################################

pred_attempt <- ggeffects::ggpredict(
  model_attempt,
  terms = "skor_diag_z [all]"
) |>
  as.data.frame()

p_attempt <- ggplot(
  pred_attempt,
  aes(
    x = x,
    y = predicted
  )
) +
  geom_ribbon(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    fill = PUB_COLORS["Neutral"],
    alpha = 0.18
  ) +
  geom_line(
    linewidth = 1.3,
    colour = PUB_COLORS["Diagnostic"]
  ) +
  geom_point(
    size = 3,
    colour = PUB_COLORS["Remedial"]
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::percent_format(
      accuracy = 1
    )
  ) +
  labs(
    x = "Diagnostic score (standardized)",
    y = "Predicted probability of correct response",
    title = "Predicted Probability of a Correct Response",
    subtitle = "Marginal effect of diagnostic score"
  ) +
  PUB_THEME +
  theme(
    legend.position = "none"
  )

print(p_attempt)

save_figure(
  p_attempt,
  "fig04_model_attempt_diagnostic_score",
  width = 7,
  height = 5
)

save_table(
  pred_attempt,
  "table04_attempt_predicted_probability"
)

attempt_coef <-
  broom.mixed::tidy(
    model_attempt,
    effects = "fixed",
    conf.int = TRUE
  ) |>
  dplyr::filter(
    term != "(Intercept)"
  ) |>
  dplyr::mutate(
    OR = exp(estimate),
    OR_low = exp(conf.low),
    OR_high = exp(conf.high)
  )

p_attempt_forest <-
  ggplot(
    attempt_coef,
    aes(
      x = OR,
      y = reorder(term, OR)
    )
  ) +
  geom_errorbarh(
    aes(
      xmin = OR_low,
      xmax = OR_high
    ),
    height = 0.15
  ) +
  geom_point(
    size = 3
  ) +
  geom_vline(
    xintercept = 1,
    linetype = 2
  ) +
  scale_x_log10() +
  labs(
    x = "Odds Ratio",
    y = NULL,
    title = "Fixed Effects of Diagnostic Variables"
  ) +
  PUB_THEME

print(p_attempt_forest)

save_figure(
  p_attempt_forest,
  "fig04a_model_attempt_forest"
)

save_table(
  attempt_coef,
  "table04a_attempt_coef"
)


############################################
### 5. DIAGNOSTIC SCORE → REMEDIAL SUCCESS
############################################

pred_diag <- ggeffects::ggpredict(
  model_learning,
  terms = "skor_diag_z [all]"
) |>
  as.data.frame()

p_pred_diag <- ggplot(
  pred_diag,
  aes(
    x = x,
    y = predicted
  )
) +
  geom_ribbon(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    fill = "#56B4E9",
    alpha = 0.22
  ) +
  geom_line(
    colour = "#0072B2",
    linewidth = 1.25
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Diagnostic score (standardized)",
    y = "Predicted probability of correct response",
    title = "Baseline Diagnostic Performance and Remedial Success",
    subtitle = "Marginal predictions from the remedial GLMM"
  ) +
  PUB_THEME

print(p_pred_diag)

save_figure(
  p_pred_diag,
  "fig05_diagnostic_score_marginal_effect",
  width = 7,
  height = 5
)

save_table(
  pred_diag,
  "table05_diagnostic_score_predictions"
)

############################################
### 6. DIAGNOSTIC DURATION → REMEDIAL SUCCESS
############################################

pred_durasi_diag <- ggeffects::ggpredict(
  model_learning,
  terms = "durasi_diag_z [all]"
) |>
  as.data.frame()

p_pred_durasi_diag <- ggplot(
  pred_durasi_diag,
  aes(
    x = x,
    y = predicted
  )
) +
  geom_ribbon(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    fill = "#E69F00",
    alpha = 0.22
  ) +
  geom_line(
    colour = "#E69F00",
    linewidth = 1.25
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Diagnostic duration (standardized)",
    y = "Predicted probability of correct response",
    title = "Diagnostic Duration and Remedial Success",
    subtitle = "Marginal predictions from the remedial GLMM"
  ) +
  PUB_THEME

print(p_pred_durasi_diag)

save_figure(
  p_pred_durasi_diag,
  "fig06_diagnostic_duration_marginal_effect",
  width = 7,
  height = 5
)

save_table(
  pred_durasi_diag,
  "table06_diagnostic_duration_predictions"
)

############################################
### 7. REMEDIAL ITEM DURATION → SUCCESS
############################################

pred_durasi_soal <- ggeffects::ggpredict(
  model_learning,
  terms = "durasi_soal_z [all]"
) |>
  as.data.frame()

p_pred_durasi_soal <- ggplot(
  pred_durasi_soal,
  aes(
    x = x,
    y = predicted
  )
) +
  geom_ribbon(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    fill = "#009E73",
    alpha = 0.22
  ) +
  geom_line(
    colour = "#009E73",
    linewidth = 1.25
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Remedial item duration (standardized)",
    y = "Predicted probability of correct response",
    title = "Remedial Item Duration and Response Accuracy",
    subtitle = "Marginal predictions from the remedial GLMM"
  ) +
  PUB_THEME

print(p_pred_durasi_soal)

save_figure(
  p_pred_durasi_soal,
  "fig07_remedial_duration_marginal_effect",
  width = 7,
  height = 5
)

save_table(
  pred_durasi_soal,
  "table07_remedial_duration_predictions"
)

############################################
### 8. DISCUSSION DURATION → SUCCESS
############################################

# pred_durasi_pembahasan <- ggeffects::ggpredict(
#   model_learning,
#   terms = "durasi_pembahasan_z [all]"
# ) |>
#   as.data.frame()
#
# p_pred_durasi_pembahasan <- ggplot(
#   pred_durasi_pembahasan,
#   aes(
#     x = x,
#     y = predicted
#   )
# ) +
#   geom_ribbon(
#     aes(
#       ymin = conf.low,
#       ymax = conf.high
#     ),
#     fill = "#CC79A7",
#     alpha = 0.22
#   ) +
#   geom_line(
#     colour = "#CC79A7",
#     linewidth = 1.25
#   ) +
#   scale_y_continuous(
#     limits = c(0, 1),
#     labels = scales::percent_format(accuracy = 1)
#   ) +
#   labs(
#     x = "Discussion duration (standardized)",
#     y = "Predicted probability of correct response",
#     title = "Discussion Duration and Remedial Response Accuracy",
#     subtitle = "Marginal predictions from the remedial GLMM"
#   ) +
#   PUB_THEME
#
# print(p_pred_durasi_pembahasan)
#
# save_figure(
#   p_pred_durasi_pembahasan,
#   "fig08_discussion_duration_marginal_effect",
#   width = 7,
#   height = 5
# )
#
# save_table(
#   pred_durasi_pembahasan,
#   "table08_discussion_duration_predictions"
# )

############################################
### 9. STUDENT RANDOM EFFECTS
############################################

stud_ranef_learning <- broom.mixed::tidy(
  model_learning,
  effects = "ran_vals",
  conf.int = TRUE
) |>
  dplyr::filter(
    group == "nis"
  )

if (nrow(stud_ranef_learning) > 0) {
  p_student_re <- ggplot(
    stud_ranef_learning,
    aes(
      x = estimate,
      y = reorder(level, estimate)
    )
  ) +
    geom_errorbar(
      aes(
        xmin = conf.low,
        xmax = conf.high
      ),
      width = 0,
      colour = "grey45",
      linewidth = 0.65
    ) +
    geom_point(
      colour = "#0072B2",
      size = 1.7
    ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "#D55E00"
    ) +
    labs(
      x = "Student random intercept (log-odds)",
      y = "Student (NIS)",
      title = "Student-Level Random Effects",
      subtitle = "Conditional modes from the remedial GLMM"
    ) +
    PUB_THEME +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank()
    )

  print(p_student_re)

  save_figure(
    p_student_re,
    "fig09_student_random_effects",
    width = 7,
    height = 9
  )

  save_table(
    stud_ranef_learning,
    "table09_student_random_effects"
  )
}

############################################
### 10. ITEM RANDOM EFFECTS
############################################

item_ranef_learning <- broom.mixed::tidy(
  model_learning,
  effects = "ran_vals",
  conf.int = TRUE
) |>
  dplyr::filter(
    group == "item"
  )

if (nrow(item_ranef_learning) > 0) {
  p_item_re <- ggplot(
    item_ranef_learning,
    aes(
      x = estimate,
      y = reorder(level, estimate)
    )
  ) +
    geom_errorbar(
      aes(
        xmin = conf.low,
        xmax = conf.high
      ),
      width = 0,
      colour = "grey45",
      linewidth = 0.75
    ) +
    geom_point(
      colour = "#009E73",
      size = 2.5
    ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "#D55E00"
    ) +
    labs(
      x = "Item random intercept (log-odds)",
      y = "Item",
      title = "Item-Level Random Effects",
      subtitle = "Conditional modes indicating relative item difficulty"
    ) +
    PUB_THEME

  print(p_item_re)

  save_figure(
    p_item_re,
    "fig10_item_random_effects",
    width = 7,
    height = 6
  )

  save_table(
    item_ranef_learning,
    "table10_item_random_effects"
  )
}

############################################
### 11. VARIANCE PARTITION / ICC
############################################

icc_data <- calculate_icc(model_null)

icc_data <- icc_data |>
  dplyr::mutate(
    Level = factor(
      Level,
      levels = rev(unique(Level))
    )
  )

p_icc <- ggplot(
  icc_data,
  aes(
    x = ICC,
    y = Level
  )
) +
  geom_col(
    fill = "#56B4E9",
    width = 0.65
  ) +
  geom_text(
    aes(
      label = scales::percent(
        ICC,
        accuracy = 0.1
      )
    ),
    hjust = -0.15,
    size = 3.5
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(
      mult = c(0, 0.12)
    )
  ) +
  labs(
    x = "Variance contribution",
    y = NULL,
    title = "Variance Partition in the Null Model",
    subtitle = "Latent-scale variance attributable to student and item heterogeneity"
  ) +
  PUB_THEME

print(p_icc)

save_figure(
  p_icc,
  "fig11_variance_partition",
  width = 7,
  height = 4.5
)

save_table(
  icc_data,
  "table11_variance_partition"
)

############################################
### 12. MODEL INFORMATION TABLE
############################################

model_information <- tibble::tibble(
  Model = c(
    "Null",
    "Attempt",
    "Learning",
    "Growth",
    "Full"
  ),
  AIC = c(
    AIC(model_null),
    AIC(model_attempt),
    AIC(model_learning),
    AIC(model_growth),
    AIC(model_full)
  ),
  BIC = c(
    BIC(model_null),
    BIC(model_attempt),
    BIC(model_learning),
    BIC(model_growth),
    BIC(model_full)
  ),
  logLik = c(
    as.numeric(logLik(model_null)),
    as.numeric(logLik(model_attempt)),
    as.numeric(logLik(model_learning)),
    as.numeric(logLik(model_growth)),
    as.numeric(logLik(model_full))
  ),
  nobs = c(
    stats::nobs(model_null),
    stats::nobs(model_attempt),
    stats::nobs(model_learning),
    stats::nobs(model_growth),
    stats::nobs(model_full)
  )
) |>
  dplyr::mutate(
    Delta_AIC = AIC - min(AIC)
  ) |>
  dplyr::arrange(AIC)

save_table(
  model_information,
  "table12_model_comparison"
)

############################################
### 13. LEARNING-GAIN STUDENT TABLE
############################################

gain_student_table <- gain_data |>
  dplyr::arrange(desc(gain))

save_table(
  gain_student_table,
  "table13_student_learning_gain"
)

############################################
### FINAL MESSAGE
############################################

message(
  "\nPublication figures and tables saved to:\n",
  "  Figures: ",
  normalizePath(DIR_FIGURES),
  "\n",
  "  Tables : ",
  normalizePath(DIR_TABLES),
  "\n"
)
