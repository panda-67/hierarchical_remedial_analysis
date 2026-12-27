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
# 4. Build package-level score audit
# ------------------------------------------------------------

# ------------------------------------------------------------
# 4. Build package-level score audit
# ------------------------------------------------------------

build_package_score_audit <- function(
  remedial_audit,
  expected_items = 10L,
  kkm = 75
) {
  required_columns <- c(
    "student_id",
    "item",
    "package",
    "response_status",
    "correctness"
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
    !is.numeric(expected_items) ||
      length(expected_items) != 1L ||
      is.na(expected_items) ||
      expected_items < 1
  ) {
    stop("expected_items must be one positive number.")
  }

  if (
    !is.numeric(kkm) ||
      length(kkm) != 1L ||
      is.na(kkm) ||
      kkm < 0 ||
      kkm > 100
  ) {
    stop("KKM must be one numeric value between 0 and 100.")
  }

  if (
    anyDuplicated(
      remedial_audit[c("student_id", "package", "item")]
    ) >
      0L
  ) {
    stop(
      "Duplicate student-package-item records detected.",
      call. = FALSE
    )
  }

  package_counts <- remedial_audit |>
    dplyr::group_by(
      student_id,
      status_remedial,
      package
    ) |>
    dplyr::summarise(
      n_items = dplyr::n(),

      n_answered = sum(
        response_status %in% c("Correct", "Incorrect")
      ),

      n_correct = sum(
        correctness == 1L,
        na.rm = TRUE
      ),

      n_incorrect = sum(
        correctness == 0L,
        na.rm = TRUE
      ),

      n_unanswered = sum(
        response_status == "Unanswered",
        na.rm = TRUE
      ),

      n_missing = sum(
        response_status == "Missing",
        na.rm = TRUE
      ),

      n_unrecognized = sum(
        response_status == "Unrecognized",
        na.rm = TRUE
      ),

      .groups = "drop"
    )

  invalid_item_counts <- package_counts |>
    dplyr::filter(n_items != expected_items)

  if (nrow(invalid_item_counts) > 0L) {
    stop(
      "Some student-package combinations do not contain exactly ",
      expected_items,
      " item records. Inspect package_counts.",
      call. = FALSE
    )
  }

  package_wide <- package_counts |>
    tidyr::pivot_wider(
      id_cols = c(student_id, status_remedial),
      names_from = package,
      values_from = c(
        n_items,
        n_answered,
        n_correct,
        n_incorrect,
        n_unanswered,
        n_missing,
        n_unrecognized
      ),
      names_glue = "{.value}_{package}",
      values_fill = 0
    ) |>
    dplyr::mutate(
      # Progress is determined only by actual answered items.
      has_a = n_answered_a > 0L,
      has_b = n_answered_b > 0L,
      has_c = n_answered_c > 0L,

      # All ten responses must be "-" to classify as Not Started.
      # No actual answers with missing/unrecognized values is a
      # data-quality issue, not evidence of no participation.
      package_status_a = dplyr::case_when(
        has_a ~ "Started",
        n_unanswered_a == expected_items ~ "Not Started",
        TRUE ~ "Data Issue"
      ),

      package_status_b = dplyr::case_when(
        has_b ~ "Started",
        n_unanswered_b == expected_items ~ "Not Started",
        TRUE ~ "Data Issue"
      ),

      package_status_c = dplyr::case_when(
        has_c ~ "Started",
        n_unanswered_c == expected_items ~ "Not Started",
        TRUE ~ "Data Issue"
      )
    )

  package_score_long <- package_wide |>
    dplyr::select(
      student_id,
      status_remedial,
      dplyr::starts_with("n_items_"),
      dplyr::starts_with("n_answered_"),
      dplyr::starts_with("n_correct_"),
      dplyr::starts_with("n_incorrect_"),
      dplyr::starts_with("n_unanswered_"),
      dplyr::starts_with("n_missing_"),
      dplyr::starts_with("n_unrecognized_"),
      dplyr::starts_with("package_status_")
    ) |>
    tidyr::pivot_longer(
      cols = -c(student_id, status_remedial),
      names_to = c(".value", "package"),
      names_pattern = paste0(
        "^(n_items|n_answered|n_correct|n_incorrect|",
        "n_unanswered|n_missing|n_unrecognized|",
        "package_status)_([abc])$"
      )
    ) |>
    dplyr::mutate(
      package = factor(
        package,
        levels = c("a", "b", "c")
      ),

      # Fixed denominator: all unanswered items contribute zero.
      package_score = dplyr::if_else(
        package_status == "Started",
        (n_correct / expected_items) * 100,
        NA_real_
      ),

      # Completion status from GetSmart is not used.
      score_is_provisional = dplyr::if_else(
        package_status == "Started",
        FALSE,
        NA
      ),

      package_pass = dplyr::case_when(
        package_status != "Started" ~ NA,
        package_score >= kkm ~ TRUE,
        TRUE ~ FALSE
      )
    )

  package_score_wide <- package_score_long |>
    tidyr::pivot_wider(
      id_cols = student_id,
      names_from = package,
      values_from = c(
        n_items,
        n_answered,
        n_correct,
        n_incorrect,
        n_unanswered,
        n_missing,
        n_unrecognized,
        package_status,
        package_score,
        score_is_provisional,
        package_pass
      ),
      names_glue = "{.value}_{package}"
    )

  expected_students <- dplyr::n_distinct(
    remedial_audit$student_id
  )

  if (
    nrow(package_score_wide) != expected_students ||
      dplyr::n_distinct(package_score_wide$student_id) != expected_students
  ) {
    stop(
      "Package score audit does not contain one row per student.",
      call. = FALSE
    )
  }

  list(
    long = package_score_long,
    wide = package_score_wide
  )
}

# ------------------------------------------------------------
# 5. Build adaptive progression audit
# ------------------------------------------------------------

build_adaptive_progression_audit <- function(
  diagnostic_eligibility,
  package_score_audit
) {
  required_diagnostic <- c(
    "student_id",
    "diagnostic_score",
    "remedial_eligible"
  )

  required_package <- c(
    "student_id",
    "package_status_a",
    "package_score_a",
    "package_pass_a",
    "package_status_b",
    "package_score_b",
    "package_pass_b",
    "package_status_c",
    "package_score_c",
    "package_pass_c",
    "n_answered_a",
    "n_answered_b",
    "n_answered_c"
  )

  missing_diagnostic <- setdiff(
    required_diagnostic,
    names(diagnostic_eligibility)
  )

  missing_package <- setdiff(
    required_package,
    names(package_score_audit)
  )

  if (length(missing_diagnostic) > 0L) {
    stop(
      "Missing columns in diagnostic_eligibility: ",
      paste(missing_diagnostic, collapse = ", "),
      call. = FALSE
    )
  }

  if (length(missing_package) > 0L) {
    stop(
      "Missing columns in package_score_audit: ",
      paste(missing_package, collapse = ", "),
      call. = FALSE
    )
  }

  if (anyDuplicated(diagnostic_eligibility$student_id) > 0L) {
    stop("Duplicate student_id in diagnostic_eligibility.")
  }

  if (anyDuplicated(package_score_audit$student_id) > 0L) {
    stop("Duplicate student_id in package_score_audit.")
  }

  progression <- diagnostic_eligibility |>
    dplyr::select(
      student_id,
      diagnostic_score,
      remedial_eligible
    ) |>
    dplyr::left_join(
      package_score_audit,
      by = "student_id"
    ) |>
    dplyr::mutate(
      # Actual participation is based on answered items.
      has_package_a = n_answered_a > 0L,
      has_package_b = n_answered_b > 0L,
      has_package_c = n_answered_c > 0L,

      # Data-quality flags are kept separate from progression.
      package_data_issue = (package_status_a == "Data Issue" |
        package_status_b == "Data Issue" |
        package_status_c == "Data Issue"),

      package_data_issue = dplyr::coalesce(
        package_data_issue,
        FALSE
      ),

      # Expected next stage after a started package is failed.
      expected_b = (has_package_a &
        package_pass_a %in% FALSE),

      expected_c = (has_package_b &
        package_pass_b %in% FALSE),

      # Progression anomalies.
      mismatch_b_before_a = (has_package_b & !has_package_a),

      mismatch_c_before_b = (has_package_c & !has_package_b),

      mismatch_b = (has_package_b &
        package_pass_a %in% TRUE),

      mismatch_c = (has_package_c &
        package_pass_b %in% TRUE),

      has_remedial_response = (has_package_a |
        has_package_b |
        has_package_c),

      mismatch_diagnostic = (has_remedial_response &
        remedial_eligible %in% FALSE),

      mismatch_b_before_a = dplyr::coalesce(
        mismatch_b_before_a,
        FALSE
      ),

      mismatch_c_before_b = dplyr::coalesce(
        mismatch_c_before_b,
        FALSE
      ),

      mismatch_b = dplyr::coalesce(
        mismatch_b,
        FALSE
      ),

      mismatch_c = dplyr::coalesce(
        mismatch_c,
        FALSE
      ),

      mismatch_diagnostic = dplyr::coalesce(
        mismatch_diagnostic,
        FALSE
      ),

      progression_valid = dplyr::if_else(
        package_data_issue,
        NA,
        !(mismatch_b_before_a |
          mismatch_c_before_b |
          mismatch_b |
          mismatch_c |
          mismatch_diagnostic)
      ),

      progression_issue = dplyr::case_when(
        package_data_issue ~
          "Package response data incomplete or unrecognized",

        mismatch_diagnostic ~
          "Remedial attempted despite passing Diagnostic",

        mismatch_b_before_a ~
          "Package B response recorded without Package A progress",

        mismatch_c_before_b ~
          "Package C response recorded without Package B progress",

        mismatch_b & mismatch_c ~
          "Continued after passing Package A and Package B",

        mismatch_b ~
          "Continued to Package B after passing Package A",

        mismatch_c ~
          "Continued to Package C after passing Package B",

        TRUE ~ NA_character_
      ),

      participation_status = dplyr::case_when(
        is.na(remedial_eligible) ~
          "Diagnostic score unavailable",

        remedial_eligible == FALSE &
          !has_remedial_response ~
          "Passed Diagnostic - No remedial required",

        remedial_eligible == FALSE &
          has_remedial_response ~
          "Passed Diagnostic - Remedial response recorded",

        remedial_eligible == TRUE &
          !has_remedial_response ~
          "Failed Diagnostic - No remedial response",

        remedial_eligible == TRUE &
          has_remedial_response ~
          "Failed Diagnostic - Remedial attempted",

        TRUE ~ "Unclassified"
      )
    ) |>
    dplyr::arrange(student_id)

  if (nrow(progression) != dplyr::n_distinct(progression$student_id)) {
    stop(
      "Progression audit does not contain unique student records."
    )
  }

  progression
}

# ------------------------------------------------------------
# 6. Normalize the 11 Package-A pass cases
# ------------------------------------------------------------

# ------------------------------------------------------------
# 6. Normalize the 11 Package-A pass cases
# ------------------------------------------------------------

normalize_adaptive_remedial_data <- function(
  remedial_audit,
  progression_audit
) {
  # Students who:
  # 1. Are eligible for remedial assessment.
  # 2. Have started Package A.
  # 3. Passed Package A based on the fixed 10-item score.
  # 4. Have responses recorded in Package B and/or C.

  package_a_pass_ids <- progression_audit |>
    dplyr::filter(
      remedial_eligible %in% TRUE,
      package_status_a == "Started",
      package_pass_a %in% TRUE,
      has_package_b | has_package_c
    ) |>
    dplyr::pull(student_id)

  affected_rows <- remedial_audit |>
    dplyr::filter(
      student_id %in% package_a_pass_ids,
      package %in% c("b", "c")
    )

  affected_answered_rows <- affected_rows |>
    dplyr::filter(
      response_status %in% c("Correct", "Incorrect")
    )

  normalized_remedial_audit <- remedial_audit |>
    dplyr::mutate(
      # Preserve original response coding.
      correctness_raw = correctness,

      # Exclude subsequent packages for Package-A pass cases.
      adaptive_exclusion = (student_id %in%
        package_a_pass_ids &
        package %in% c("b", "c")),

      correctness_analysis = dplyr::if_else(
        adaptive_exclusion,
        NA_integer_,
        correctness
      ),

      analysis_exclusion_reason = dplyr::case_when(
        adaptive_exclusion ~
          "Package A passed: subsequent package excluded by adaptive rule",

        response_status == "Unanswered" ~
          "Unanswered item: excluded from item-level response model",

        response_status == "Missing" ~
          "Missing response",

        response_status == "Unrecognized" ~
          "Unrecognized response coding",

        TRUE ~ NA_character_
      ),

      analysis_included = (!adaptive_exclusion &
        response_status %in% c("Correct", "Incorrect"))
    )

  anomaly_audit <- progression_audit |>
    dplyr::filter(
      student_id %in% package_a_pass_ids
    ) |>
    dplyr::select(
      student_id,
      diagnostic_score,
      package_status_a,
      package_score_a,
      package_pass_a,
      n_answered_b,
      n_answered_c,
      progression_valid,
      mismatch_b,
      mismatch_c
    )

  if (nrow(anomaly_audit) != length(package_a_pass_ids)) {
    stop(
      "Adaptive anomaly identification is inconsistent."
    )
  }

  list(
    data = normalized_remedial_audit,
    anomaly_audit = anomaly_audit,
    affected_rows = affected_rows,
    affected_answered_rows = affected_answered_rows,
    excluded_student_ids = package_a_pass_ids
  )
}

# ------------------------------------------------------------
# 7. Build transformation and attrition logs
# ------------------------------------------------------------

build_audit_logs <- function(
  remedial_audit,
  normalized_data,
  affected_rows,
  affected_answered_rows,
  excluded_student_ids
) {
  n_students <- dplyr::n_distinct(
    remedial_audit$student_id
  )

  n_answered_before <- sum(
    remedial_audit$response_status %in%
      c("Correct", "Incorrect")
  )

  n_answered_after <- sum(
    normalized_data$analysis_included
  )

  n_adaptive_excluded <- nrow(
    affected_answered_rows
  )

  transformation_log <- tibble::tibble(
    transformation_id = "TR_ADAPTIVE_001",
    dataset = "Remedial item-level audit",
    transformation = "Exclude Package B/C responses after passing Package A",
    rule = "Students who pass completed Package A must not proceed to Package B or C.",
    affected_students = length(excluded_student_ids),
    affected_cells = nrow(affected_rows),
    affected_answered_observations = n_adaptive_excluded,
    source_rows = nrow(remedial_audit),
    output_rows = nrow(normalized_data),
    original_response_preserved = TRUE,
    reason = "Enforce the agreed adaptive progression rule."
  ) |>
    dplyr::mutate(
      affected_student_ids = list(excluded_student_ids)
    )

  attrition_log <- tibble::tibble(
    attrition_id = "AT_ADAPTIVE_001",
    dataset = "Remedial item-level analysis",
    analysis_stage = "Adaptive progression normalization",
    criterion = "Package B/C response from a student who passed Package A",
    rationale = "A student who passes Package A must stop and must not continue to B or C.",
    observations_before = n_answered_before,
    observations_after = n_answered_after,
    observations_excluded = n_adaptive_excluded,
    students_affected = length(excluded_student_ids),
    records_preserved_in_raw_data = TRUE
  ) |>
    dplyr::mutate(
      affected_student_ids = list(excluded_student_ids)
    )

  stopifnot(
    n_answered_before - n_answered_after == n_adaptive_excluded
  )

  list(
    transformation = transformation_log,
    attrition = attrition_log
  )
}


# ------------------------------------------------------------
# 8. Run complete adaptive audit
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

  package_scores <- build_package_score_audit(
    remedial_audit,
    expected_items = 10L,
    kkm = kkm
  )

  progression_audit <- build_adaptive_progression_audit(
    diagnostic_eligibility,
    package_scores$wide
  )

  normalized <- normalize_adaptive_remedial_data(
    remedial_audit,
    progression_audit
  )

  logs <- build_audit_logs(
    remedial_audit = remedial_audit,
    normalized_data = normalized$data,
    affected_rows = normalized$affected_rows,
    affected_answered_rows = normalized$affected_answered_rows,
    excluded_student_ids = normalized$excluded_student_ids
  )

  list(
    diagnostic = diagnostic_audit,
    remedial = remedial_audit,
    eligibility = diagnostic_eligibility,
    package_score_long = package_scores$long,
    package_score_wide = package_scores$wide,
    progression = progression_audit,
    normalized_remedial = normalized$data,
    anomaly_audit = normalized$anomaly_audit,
    transformation_log = logs$transformation,
    attrition_log = logs$attrition
  )
}
