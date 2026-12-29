############################################################
# EXPORT : RQ1 STATISTICAL RESULTS
############################################################

export_rq1_results <- function(
  rq1_results,
  tables_directory,
  models_directory = NULL
) {
  required <- c(
    "descriptive",
    "trajectories",
    "normality",
    "paired_t_test",
    "wilcoxon_test",
    "effect_sizes"
  )
  missing <- setdiff(required, names(rq1_results))

  if (length(missing)) {
    stop(
      "RQ1 results are missing components: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  ensure_output_directory(tables_directory)

  paths <- list(
    descriptive = file.path(tables_directory, "rq1_descriptive.csv"),
    trajectory_individual = file.path(
      tables_directory,
      "rq1_trajectory_individual.csv"
    ),
    trajectory_summary = file.path(
      tables_directory,
      "rq1_trajectory_summary.csv"
    ),
    normality = file.path(tables_directory, "rq1_normality.csv"),
    paired_t_test = file.path(tables_directory, "rq1_paired_t_test.csv"),
    wilcoxon_test = file.path(tables_directory, "rq1_wilcoxon_test.csv"),
    effect_sizes = file.path(tables_directory, "rq1_effect_sizes.csv"),
    complete_results = file.path(tables_directory, "rq1_results.rds")
  )

  export_csv(rq1_results$descriptive, paths$descriptive)
  export_csv(rq1_results$trajectories$individual, paths$trajectory_individual)
  export_csv(rq1_results$trajectories$summary, paths$trajectory_summary)
  export_csv(rq1_results$normality, paths$normality)
  export_csv(rq1_results$paired_t_test, paths$paired_t_test)
  export_csv(rq1_results$wilcoxon_test, paths$wilcoxon_test)
  export_csv(rq1_results$effect_sizes, paths$effect_sizes)
  export_rds(rq1_results, paths$complete_results)

  if (!is.null(models_directory)) {
    ensure_output_directory(models_directory)
    export_rds(rq1_results, file.path(models_directory, "rq1_results.rds"))
  }

  invisible(paths)
}
