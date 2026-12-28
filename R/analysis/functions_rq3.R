############################################################
# ANALYSIS : RQ3 BETWEEN-STUDENT AND BETWEEN-ITEM VARIATION
# Reuses the fitted RQ2 model (README 7.3)
############################################################

run_rq3_analysis <- function(model, null_model) {
  validate_model_fit(model, "RQ3 source model")
  message("\nRunning RQ3 random-effects analysis...")

  list(
    random_effects = extract_rq3_random_effects(model),
    variance_components = calculate_rq3_variance_components(model),
    icc = calculate_rq3_icc(model),
    # variance before and after adding the three predictors
    variance_comparison = dplyr::inner_join(
      calculate_rq3_variance_components(null_model) |>
        dplyr::select(grouping_factor, variance_null = variance),
      calculate_rq3_variance_components(model) |>
        dplyr::select(grouping_factor, variance_full = variance),
      by = "grouping_factor"
    )
  )
}

run_model_analysis <- function(rq1_dataset, rq2_dataset) {
  rq1 <- run_rq1_analysis(rq1_dataset)
  rq2 <- run_rq2_analysis(rq2_dataset)
  rq3 <- run_rq3_analysis(rq2$model, rq2$null_model)

  list(rq1 = rq1, rq2 = rq2, rq3 = rq3)
}
