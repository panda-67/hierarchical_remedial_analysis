############################################################
# FUNCTIONS: PIPELINE PROVENANCE, TRANSFORMATION & ATTRITION
############################################################

# This module records pipeline execution without changing the
# existing import, identity, adaptive-audit, merge, or long logic.

new_pipeline_audit <- function(run_id = NULL) {
  if (is.null(run_id)) {
    run_id <- format(Sys.time(), "%Y%m%dT%H%M%S%z")
  }

  if (length(run_id) != 1L || is.na(run_id) || !nzchar(run_id)) {
    stop("run_id must be one non-empty string.", call. = FALSE)
  }

  list(
    run_id = as.character(run_id),
    provenance = tibble::tibble(
      run_id = character(),
      stage = character(),
      dataset = character(),
      input_artifact = character(),
      output_artifact = character(),
      input_rows = integer(),
      output_rows = integer(),
      input_unit = character(),
      output_unit = character(),
      function_name = character(),
      status = character(),
      timestamp = as.POSIXct(character(), tz = "UTC"),
      notes = character()
    ),
    transformations = tibble::tibble(
      run_id = character(),
      transformation_id = character(),
      stage = character(),
      dataset = character(),
      transformation = character(),
      rule = character(),
      input_rows = integer(),
      output_rows = integer(),
      unit = character(),
      affected_ids = list(),
      timestamp = as.POSIXct(character(), tz = "UTC")
    ),
    attrition = tibble::tibble(
      run_id = character(),
      attrition_id = character(),
      stage = character(),
      dataset = character(),
      criterion = character(),
      rationale = character(),
      unit = character(),
      observations_before = integer(),
      observations_after = integer(),
      observations_excluded = integer(),
      affected_ids = list(),
      timestamp = as.POSIXct(character(), tz = "UTC")
    )
  )
}

.pipeline_n_rows <- function(x) {
  if (is.null(x)) {
    return(NA_integer_)
  }
  if (is.data.frame(x)) {
    return(as.integer(nrow(x)))
  }
  if (is.atomic(x)) {
    return(as.integer(length(x)))
  }
  NA_integer_
}

.pipeline_n_units <- function(x, unit) {
  if (is.null(x) || !is.data.frame(x) || is.null(unit) || !unit %in% names(x)) {
    return(NA_integer_)
  }
  dplyr::n_distinct(x[[unit]], na.rm = TRUE)
}

record_pipeline_stage <- function(
  audit,
  stage,
  dataset,
  input_artifact,
  output_artifact,
  input_data = NULL,
  output_data = NULL,
  unit = NULL,
  function_name = NA_character_,
  status = "completed",
  notes = NA_character_
) {
  stopifnot(is.list(audit), !is.null(audit$run_id))

  entry <- tibble::tibble(
    run_id = audit$run_id,
    stage = as.character(stage),
    dataset = as.character(dataset),
    input_artifact = as.character(input_artifact),
    output_artifact = as.character(output_artifact),
    input_rows = .pipeline_n_rows(input_data),
    output_rows = .pipeline_n_rows(output_data),
    input_unit = as.character(unit %||% NA_character_),
    output_unit = as.character(unit %||% NA_character_),
    function_name = as.character(function_name),
    status = as.character(status),
    timestamp = Sys.time(),
    notes = as.character(notes)
  )

  audit$provenance <- dplyr::bind_rows(audit$provenance, entry)
  audit
}

record_pipeline_transformation <- function(
  audit,
  transformation_id,
  stage,
  dataset,
  transformation,
  rule,
  input_data = NULL,
  output_data = NULL,
  unit = "row",
  affected_ids = character()
) {
  stopifnot(is.list(audit), !is.null(audit$run_id))

  entry <- tibble::tibble(
    run_id = audit$run_id,
    transformation_id = as.character(transformation_id),
    stage = as.character(stage),
    dataset = as.character(dataset),
    transformation = as.character(transformation),
    rule = as.character(rule),
    input_rows = .pipeline_n_rows(input_data),
    output_rows = .pipeline_n_rows(output_data),
    unit = as.character(unit),
    affected_ids = list(unique(as.character(affected_ids))),
    timestamp = Sys.time()
  )

  audit$transformations <- dplyr::bind_rows(audit$transformations, entry)
  audit
}

record_pipeline_attrition <- function(
  audit,
  attrition_id,
  stage,
  dataset,
  criterion,
  rationale,
  observations_before,
  observations_after,
  unit = "row",
  affected_ids = character()
) {
  stopifnot(is.list(audit), !is.null(audit$run_id))

  before <- as.integer(observations_before)
  after <- as.integer(observations_after)
  excluded <- before - after

  if (anyNA(c(before, after)) || before < 0L || after < 0L || excluded < 0L) {
    stop(
      "Invalid attrition counts: require before >= after >= 0.",
      call. = FALSE
    )
  }

  ids <- unique(as.character(affected_ids))
  ids <- ids[!is.na(ids) & nzchar(ids)]

  entry <- tibble::tibble(
    run_id = audit$run_id,
    attrition_id = as.character(attrition_id),
    stage = as.character(stage),
    dataset = as.character(dataset),
    criterion = as.character(criterion),
    rationale = as.character(rationale),
    unit = as.character(unit),
    observations_before = before,
    observations_after = after,
    observations_excluded = excluded,
    affected_ids = list(ids),
    timestamp = Sys.time()
  )

  audit$attrition <- dplyr::bind_rows(audit$attrition, entry)
  audit
}

# Convert the existing adaptive audit log to the common schema.
# The original adaptive objects remain unchanged and are preserved.

adapt_existing_adaptive_logs <- function(audit, adaptive_audit) {
  if (
    !is.null(adaptive_audit$transformation_log) &&
      nrow(adaptive_audit$transformation_log) > 0L
  ) {
    x <- adaptive_audit$transformation_log
    ids <- if ("affected_student_ids" %in% names(x)) {
      x$affected_student_ids[[1L]]
    } else {
      character()
    }

    audit <- record_pipeline_transformation(
      audit = audit,
      transformation_id = "TR_ADAPTIVE_001",
      stage = "adaptive_normalization",
      dataset = "Remedial item-level audit",
      transformation = as.character(x$transformation[[1L]]),
      rule = as.character(x$rule[[1L]]),
      input_data = adaptive_audit$remedial,
      output_data = adaptive_audit$normalized_remedial,
      unit = "response",
      affected_ids = ids
    )
  }

  if (
    !is.null(adaptive_audit$attrition_log) &&
      nrow(adaptive_audit$attrition_log) > 0L
  ) {
    x <- adaptive_audit$attrition_log
    ids <- if ("affected_student_ids" %in% names(x)) {
      x$affected_student_ids[[1L]]
    } else {
      character()
    }

    audit <- record_pipeline_attrition(
      audit = audit,
      attrition_id = "AT_ADAPTIVE_001",
      stage = "adaptive_normalization",
      dataset = "Remedial item-level analysis",
      criterion = as.character(x$criterion[[1L]]),
      rationale = as.character(x$rationale[[1L]]),
      observations_before = x$observations_before[[1L]],
      observations_after = x$observations_after[[1L]],
      unit = "response",
      affected_ids = ids
    )
  }

  audit
}

# Convert the existing RQ1/RQ2 summary log. Detailed affected IDs
# are separately derived from the source and final datasets below.

record_analysis_attrition <- function(
  audit,
  student_paired,
  remedial_long,
  rq1_dataset,
  rq2_dataset
) {
  audit <- record_pipeline_attrition(
    audit,
    attrition_id = "AT_RQ1_001",
    stage = "rq1_preparation",
    dataset = "student_paired",
    criterion = "No valid Diagnostic and terminal Remedial score pair",
    rationale = "RQ1 requires a valid paired Diagnostic and terminal Remedial score.",
    observations_before = nrow(student_paired),
    observations_after = nrow(rq1_dataset),
    unit = "student",
    affected_ids = setdiff(student_paired$student_id, rq1_dataset$student_id)
  )

  rq2_initial <- remedial_long |>
    dplyr::filter(.data$analysis_included %in% TRUE)

  rq2_complete_case_excluded <- rq2_initial |>
    dplyr::filter(
      is.na(.data$correctness_analysis) |
        is.na(.data$diagnostic_score) |
        is.na(.data$duration_diagnostic_seconds) |
        is.na(.data$duration_item_seconds)
    )

  audit <- record_pipeline_attrition(
    audit,
    attrition_id = "AT_RQ2_001",
    stage = "rq2_preparation",
    dataset = "remedial_long analysis-included observations",
    criterion = "Missing one or more required RQ2 model variables",
    rationale = "RQ2 uses complete cases for outcome and all model predictors.",
    observations_before = nrow(rq2_initial),
    observations_after = nrow(rq2_dataset),
    unit = "response",
    affected_ids = unique(rq2_complete_case_excluded$student_id)
  )

  audit
}

export_pipeline_audit <- function(audit, output_dir = DIR_INTERIM) {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }

  outputs <- list(
    provenance = file.path(output_dir, "provenance_log.rds"),
    transformation = file.path(output_dir, "transformation_log.rds"),
    attrition = file.path(output_dir, "attrition_log.rds")
  )

  saveRDS(audit$provenance, outputs$provenance)
  saveRDS(audit$transformations, outputs$transformation)
  saveRDS(audit$attrition, outputs$attrition)

  invisible(outputs)
}

# Null-coalescing helper kept local to this module.
`%||%` <- function(x, y) if (is.null(x)) y else x
