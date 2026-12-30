# ============================================================
# ADAPTIVE REMEDIAL AUDIT FUNCTIONS
# ============================================================

# ------------------------------------------------------------
# 1. Build Diagnostic response audit
# ------------------------------------------------------------

build_diagnostic_response_audit <- function(diagnostic_data) {
  required_columns <- c("student_id", "skor")

  missing_columns <- setdiff(
    required_columns,
    names(diagnostic_data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Diagnostic data is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  response_columns <- grep(
    "^q[0-9]+$",
    names(diagnostic_data),
    value = TRUE
  )

  if (length(response_columns) != 15L) {
    stop(
      "Expected 15 Diagnostic item columns; found ",
      length(response_columns),
      ".",
      call. = FALSE
    )
  }

  diagnostic_audit <- diagnostic_data |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(response_columns),
      names_to = "item",
      values_to = "response"
    ) |>
    dplyr::mutate(
      response = stringr::str_squish(
        as.character(response)
      ),
      response = dplyr::na_if(response, ""),
      correctness = dplyr::case_when(
        stringr::str_detect(
          response,
          "\\(BENAR\\)\\s*$"
        ) ~ 1L,
        stringr::str_detect(
          response,
          "\\(SALAH\\)\\s*$"
        ) ~ 0L,
        response == "-" ~ NA_integer_,
        TRUE ~ NA_integer_
      ),
      response_status = dplyr::case_when(
        is.na(response) ~ "Missing",
        response == "-" ~ "Unanswered",
        correctness == 1L ~ "Correct",
        correctness == 0L ~ "Incorrect",
        TRUE ~ "Unrecognized"
      )
    )

  diagnostic_audit
}

# ------------------------------------------------------------
# 2. Build Remedial response audit
# ------------------------------------------------------------

build_remedial_response_audit <- function(remedial_data) {
  response_columns <- grep(
    "^soal_[0-9]+_paket_[abc]_jawaban$",
    names(remedial_data),
    value = TRUE
  )

  required_columns <- c(
    "student_id",
    "status_remedial"
  )

  missing_columns <- setdiff(
    required_columns,
    names(remedial_data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Missing required Remedial columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (length(response_columns) != 30L) {
    stop(
      "Expected 30 Remedial response columns; found ",
      length(response_columns),
      ".",
      call. = FALSE
    )
  }

  remedial_data |>
    dplyr::select(
      student_id,
      status_remedial,
      dplyr::all_of(response_columns)
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(response_columns),
      names_to = c("item", "package"),
      names_pattern = "^soal_([0-9]+)_paket_([abc])_jawaban$",
      values_to = "response"
    ) |>
    dplyr::mutate(
      item = paste0("soal_", item),

      package = factor(
        package,
        levels = c("a", "b", "c")
      ),

      response = stringr::str_squish(
        as.character(response)
      ),

      response = dplyr::na_if(response, ""),

      correctness = dplyr::case_when(
        stringr::str_detect(response, "✓\\s*$") ~ 1L,
        stringr::str_detect(response, "✗\\s*$") ~ 0L,
        response == "-" ~ NA_integer_,
        TRUE ~ NA_integer_
      ),

      response_status = dplyr::case_when(
        is.na(response) ~ "Missing",
        response == "-" ~ "Unanswered",
        correctness == 1L ~ "Correct",
        correctness == 0L ~ "Incorrect",
        TRUE ~ "Unrecognized"
      )
    )
}

# ------------------------------------------------------------
# 3. Build Diagnostic eligibility audit
# ------------------------------------------------------------

build_diagnostic_eligibility <- function(
  diagnostic_data,
  kkm = 75
) {
  if (!is.numeric(kkm) || length(kkm) != 1L || is.na(kkm)) {
    stop("KKM must be one valid numeric value.")
  }

  diagnostic_eligibility <- diagnostic_data |>
    dplyr::transmute(
      student_id,

      diagnostic_score_raw = stringr::str_trim(
        as.character(skor)
      ),

      diagnostic_score = readr::parse_number(
        dplyr::na_if(diagnostic_score_raw, "-")
      ),

      diagnostic_pass = dplyr::case_when(
        is.na(diagnostic_score) ~ NA,
        diagnostic_score >= kkm ~ TRUE,
        TRUE ~ FALSE
      ),

      remedial_eligible = dplyr::case_when(
        is.na(diagnostic_pass) ~ NA,
        diagnostic_pass ~ FALSE,
        TRUE ~ TRUE
      )
    )

  if (
    nrow(diagnostic_eligibility) !=
      dplyr::n_distinct(diagnostic_eligibility$student_id)
  ) {
    stop(
      "Diagnostic eligibility must contain one row per student."
    )
  }

  diagnostic_eligibility
}

# ------------------------------------------------------------
# 4. Build item-level adaptive routing audit
# ------------------------------------------------------------

build_adaptive_item_audit <- function(remedial_audit) {
  required_columns <- c(
    "student_id",
    "item",
    "package",
    "response",
    "correctness",
    "response_status"
  )

  missing_columns <- setdiff(
    required_columns,
    names(remedial_audit)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Missing columns in remedial_audit: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      remedial_audit[
        c("student_id", "item", "package")
      ]
    ) >
      0L
  ) {
    stop(
      "Duplicate student-item-package records detected.",
      call. = FALSE
    )
  }

  item_audit <- remedial_audit |>
    dplyr::mutate(
      package = as.character(package),
      response_observed = !is.na(response) &
        response != "-"
    ) |>
    dplyr::select(
      student_id,
      item,
      package,
      response_observed,
      response_status,
      correctness
    ) |>
    tidyr::pivot_wider(
      id_cols = c(student_id, item),
      names_from = package,
      values_from = c(
        response_observed,
        response_status,
        correctness
      ),
      names_glue = "{.value}_{package}"
    ) |>
    dplyr::mutate(
      observed_a = dplyr::coalesce(
        response_observed_a,
        FALSE
      ),
      observed_b = dplyr::coalesce(
        response_observed_b,
        FALSE
      ),
      observed_c = dplyr::coalesce(
        response_observed_c,
        FALSE
      ),

      # ------------------------------------------------------
      # Expected B: A must be explicitly incorrect.
      # ------------------------------------------------------

      expected_b = dplyr::case_when(
        response_status_a == "Incorrect" ~ TRUE,
        response_status_a == "Correct" ~ FALSE,
        TRUE ~ NA
      ),

      # ------------------------------------------------------
      # Expected C:
      # A and B must both be explicitly incorrect.
      # An unanswered/missing B does not authorize C.
      # An unrecognized B makes C routing indeterminate.
      # ------------------------------------------------------

      expected_c = dplyr::case_when(
        response_status_a == "Correct" ~ FALSE,

        response_status_a == "Incorrect" &
          response_status_b == "Incorrect" ~ TRUE,

        response_status_a == "Incorrect" &
          response_status_b %in%
            c(
              "Correct",
              "Missing",
              "Unanswered"
            ) ~ FALSE,

        TRUE ~ NA
      ),

      # ------------------------------------------------------
      # Proven routing violations
      # ------------------------------------------------------

      unexpected_b = (observed_b &
        !is.na(expected_b) &
        !expected_b),

      unexpected_c = (observed_c &
        !is.na(expected_c) &
        !expected_c),

      # ------------------------------------------------------
      # Indeterminate routing
      # ------------------------------------------------------

      route_b_indeterminate = (observed_b &
        is.na(expected_b)),

      route_c_indeterminate = (observed_c &
        is.na(expected_c)),

      # ------------------------------------------------------
      # Expected responses that were not provided
      # ------------------------------------------------------

      expected_b_missing = (!is.na(expected_b) &
        expected_b &
        !observed_b),

      expected_c_missing = (!is.na(expected_c) &
        expected_c &
        !observed_c),

      route_indeterminate = (route_b_indeterminate |
        route_c_indeterminate),

      # ------------------------------------------------------
      # Overall item-level routing status
      # ------------------------------------------------------

      route_status = dplyr::case_when(
        unexpected_b | unexpected_c ~
          "Unexpected response",

        route_indeterminate ~
          "Route indeterminate",

        expected_b_missing | expected_c_missing ~
          "Expected response missing",

        !observed_a & !observed_b & !observed_c ~
          "Not started",

        TRUE ~ "Consistent"
      )
    )

  item_audit
}

# ------------------------------------------------------------
# 5. Normalize adaptive responses at item level
# ------------------------------------------------------------

normalize_adaptive_remedial_data <- function(
  remedial_audit,
  item_audit
) {
  routing_columns <- c(
    "student_id",
    "item",
    "expected_b",
    "expected_c",
    "unexpected_b",
    "unexpected_c",
    "route_b_indeterminate",
    "route_c_indeterminate",
    "expected_b_missing",
    "expected_c_missing",
    "route_indeterminate",
    "route_status"
  )

  missing_columns <- setdiff(
    routing_columns,
    names(item_audit)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Missing routing columns in item_audit: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      item_audit[c("student_id", "item")]
    ) >
      0L
  ) {
    stop(
      "Duplicate student-item keys in item_audit.",
      call. = FALSE
    )
  }

  normalized_remedial_audit <- remedial_audit |>
    dplyr::left_join(
      item_audit |>
        dplyr::select(
          dplyr::all_of(routing_columns)
        ),
      by = c("student_id", "item")
    ) |>
    dplyr::mutate(
      correctness_raw = correctness,

      # ------------------------------------------------------
      # Exclusion at response level
      # ------------------------------------------------------

      adaptive_exclusion = dplyr::case_when(
        package == "b" ~ (unexpected_b |
          route_b_indeterminate),

        package == "c" ~ (unexpected_c |
          route_c_indeterminate),

        TRUE ~ FALSE
      ),

      adaptive_exclusion = dplyr::coalesce(
        adaptive_exclusion,
        FALSE
      ),

      adaptive_exclusion_type = dplyr::case_when(
        package == "b" & unexpected_b ~
          "Unexpected routing",

        package == "c" & unexpected_c ~
          "Unexpected routing",

        package == "b" & route_b_indeterminate ~
          "Indeterminate routing",

        package == "c" & route_c_indeterminate ~
          "Indeterminate routing",

        TRUE ~ NA_character_
      ),

      correctness_analysis = dplyr::if_else(
        adaptive_exclusion,
        NA_integer_,
        correctness
      ),

      analysis_exclusion_reason = dplyr::case_when(
        adaptive_exclusion_type == "Unexpected routing" ~
          "Observed response violates item-level adaptive routing",

        adaptive_exclusion_type == "Indeterminate routing" ~
          "Observed response has indeterminate adaptive routing",

        response_status == "Unanswered" ~
          "Unanswered response",

        response_status == "Missing" ~
          "Missing response",

        response_status == "Unrecognized" ~
          "Unrecognized response coding",

        TRUE ~ NA_character_
      ),

      analysis_included = (!adaptive_exclusion &
        response_status %in%
          c(
            "Correct",
            "Incorrect"
          ))
    )

  # ----------------------------------------------------------
  # Audit subsets
  # ----------------------------------------------------------

  affected_rows <- normalized_remedial_audit |>
    dplyr::filter(adaptive_exclusion)

  affected_answered_rows <- affected_rows |>
    dplyr::filter(
      response_status %in%
        c(
          "Correct",
          "Incorrect"
        )
    )

  anomaly_audit <- item_audit |>
    dplyr::filter(
      unexpected_b | unexpected_c
    ) |>
    dplyr::arrange(
      student_id,
      item
    )

  indeterminate_audit <- item_audit |>
    dplyr::filter(
      route_b_indeterminate |
        route_c_indeterminate
    ) |>
    dplyr::arrange(
      student_id,
      item
    )

  excluded_student_ids <- affected_rows |>
    dplyr::pull(student_id) |>
    unique()

  affected_response_ids <- affected_rows |>
    dplyr::transmute(
      response_id = paste(
        student_id,
        item,
        as.character(package),
        sep = "_"
      )
    ) |>
    dplyr::pull(response_id)

  list(
    data = normalized_remedial_audit,
    anomaly_audit = anomaly_audit,
    indeterminate_audit = indeterminate_audit,
    affected_rows = affected_rows,
    affected_answered_rows = affected_answered_rows,
    excluded_student_ids = excluded_student_ids,
    affected_response_ids = affected_response_ids
  )
}

# ------------------------------------------------------------
# 6. Build transformation and attrition logs
# ------------------------------------------------------------

build_audit_logs <- function(
  remedial_audit,
  normalized_data,
  affected_rows,
  affected_answered_rows,
  excluded_student_ids,
  affected_response_ids
) {
  n_answered_before <- sum(
    remedial_audit$response_status %in%
      c("Correct", "Incorrect")
  )

  n_answered_after <- sum(
    normalized_data$analysis_included
  )

  n_excluded_unexpected <- sum(
    affected_answered_rows$adaptive_exclusion_type == "Unexpected routing",
    na.rm = TRUE
  )

  n_excluded_indeterminate <- sum(
    affected_answered_rows$adaptive_exclusion_type == "Indeterminate routing",
    na.rm = TRUE
  )

  n_routing_excluded <- nrow(
    affected_answered_rows
  )

  n_unrecognized_excluded <- sum(
    normalized_data$response_status == "Unrecognized",
    na.rm = TRUE
  )

  transformation_log <- tibble::tibble(
    transformation_id = "TR_ADAPTIVE_001",
    dataset = "Remedial item-level audit",
    transformation = paste(
      "Exclude observed B/C responses with",
      "unexpected or indeterminate item-level routing"
    ),
    rule = paste(
      "B requires incorrect A;",
      "C requires incorrect A and incorrect B;",
      "indeterminate routing is excluded separately."
    ),
    affected_students = length(excluded_student_ids),
    affected_cells = nrow(affected_rows),
    affected_answered_observations = n_routing_excluded,
    unexpected_answered_observations = n_excluded_unexpected,
    indeterminate_answered_observations = n_excluded_indeterminate,
    unrecognized_observations = n_unrecognized_excluded,
    source_rows = nrow(remedial_audit),
    output_rows = nrow(normalized_data),
    original_response_preserved = TRUE,
    reason = paste(
      "Only observed B/C responses with invalid or",
      "unverifiable routing are excluded from the model;",
      "raw response records are retained."
    )
  ) |>
    dplyr::mutate(
      affected_student_ids = list(excluded_student_ids),
      affected_response_ids = list(affected_response_ids)
    )

  attrition_log <- tibble::tibble(
    attrition_id = "AT_ADAPTIVE_001",
    dataset = "Remedial item-level analysis",
    analysis_stage = "Item-level adaptive routing normalization",
    criterion = paste(
      "Observed Package B/C response has unexpected",
      "or indeterminate item-level routing"
    ),
    rationale = paste(
      "B requires incorrect A; C requires incorrect A",
      "and incorrect B. Unverifiable routing is treated",
      "separately from a proven routing violation."
    ),
    observations_before = n_answered_before,
    observations_after = n_answered_after,
    observations_excluded = n_routing_excluded,
    unexpected_observations_excluded = n_excluded_unexpected,
    indeterminate_observations_excluded = n_excluded_indeterminate,
    students_affected = length(excluded_student_ids),
    records_preserved_in_raw_data = TRUE
  ) |>
    dplyr::mutate(
      affected_student_ids = list(excluded_student_ids),
      affected_response_ids = list(affected_response_ids)
    )

  if (n_answered_before - n_answered_after != n_routing_excluded) {
    stop(
      "Adaptive attrition reconciliation failed.",
      call. = FALSE
    )
  }

  if (
    n_excluded_unexpected +
      n_excluded_indeterminate !=
      n_routing_excluded
  ) {
    stop(
      "Adaptive routing exclusion categories do not reconcile.",
      call. = FALSE
    )
  }

  list(
    transformation = transformation_log,
    attrition = attrition_log
  )
}

# ------------------------------------------------------------
# 7. Run complete adaptive audit
# ------------------------------------------------------------

run_adaptive_audit <- function(
  diagnostic_data,
  remedial_data,
  kkm = 75
) {
  diagnostic_audit <- build_diagnostic_response_audit(
    diagnostic_data
  )

  remedial_audit <- build_remedial_response_audit(
    remedial_data
  )

  diagnostic_eligibility <- build_diagnostic_eligibility(
    diagnostic_data,
    kkm = kkm
  )

  item_audit <- build_adaptive_item_audit(
    remedial_audit
  )

  normalized <- normalize_adaptive_remedial_data(
    remedial_audit = remedial_audit,
    item_audit = item_audit
  )

  logs <- build_audit_logs(
    remedial_audit = remedial_audit,
    normalized_data = normalized$data,
    affected_rows = normalized$affected_rows,
    affected_answered_rows = normalized$affected_answered_rows,
    excluded_student_ids = normalized$excluded_student_ids,
    affected_response_ids = normalized$affected_response_ids
  )

  list(
    diagnostic = diagnostic_audit,
    remedial = remedial_audit,
    eligibility = diagnostic_eligibility,
    item_audit = item_audit,
    normalized_remedial = normalized$data,
    anomaly_audit = normalized$anomaly_audit,
    indeterminate_audit = normalized$indeterminate_audit,
    affected_rows = normalized$affected_rows,
    affected_answered_rows = normalized$affected_answered_rows,
    transformation_log = logs$transformation,
    attrition_log = logs$attrition
  )
}
