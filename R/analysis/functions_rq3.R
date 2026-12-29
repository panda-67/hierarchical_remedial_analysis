############################################################
# ANALYSIS : RQ3 BETWEEN-STUDENT AND BETWEEN-ITEM VARIATION
#
# Reuses RQ2 null and learning models.
############################################################

run_rq3_analysis <- function(
  model,
  null_model
) {
  validate_model_fit(model, "RQ3 learning model")

  validate_model_fit(null_model, "RQ3 null model")

  message("\nRunning RQ3 variance decomposition...")

  null_variance_partition <- calculate_rq3_variance_partition(
    null_model
  )

  learning_variance_partition <- calculate_rq3_variance_partition(
    model
  )

  variance_comparison <- compare_rq3_variance_components(
    null_model = null_model,
    learning_model = model
  )

  list(
    random_effects = extract_rq3_random_effects(model),

    # Random-effect variances from the learning model.
    variance_components = calculate_rq3_variance_components(model),

    # ICCs for student and package-item random intercepts.
    icc = calculate_rq3_icc(model),

    # Full latent-scale partition, including logistic residual.
    variance_partition_null = null_variance_partition,

    variance_partition_learning = learning_variance_partition,

    # Change in random-effect variance after adjustment.
    variance_comparison = variance_comparison
  )
}


# MAIN MODEL ANALYSIS ----------------------------------------

run_model_analysis <- function(
  rq1_dataset,
  rq2_dataset
) {
  rq1 <- run_rq1_analysis(rq1_dataset)

  rq2 <- run_rq2_analysis(rq2_dataset)

  rq3 <- run_rq3_analysis(
    model = rq2$model,
    null_model = rq2$null_model
  )

  list(rq1 = rq1, rq2 = rq2, rq3 = rq3)
}
