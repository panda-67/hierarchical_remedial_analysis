# ============================================================
# FUNCTIONS LONG
# Bilangan Bulat Remedial Learning Analysis
# ============================================================

# ------------------------------------------------------------
# 1. PARSE DURATION
# ------------------------------------------------------------

parse_duration_seconds <- function(x) {
  x <- stringr::str_trim(as.character(x))

  result <- rep(NA_real_, length(x))

  valid <- !is.na(x) & x != "" & x != "-"

  if (!any(valid)) {
    return(result)
  }

  values <- x[valid]

  # Format MM:SS
  match_mmss <- stringr::str_match(
    values,
    "^(\\d+):(\\d{1,2})$"
  )

  valid_mmss <- !is.na(match_mmss[, 1])

  if (any(valid_mmss)) {
    minutes <- as.numeric(match_mmss[valid_mmss, 2])
    seconds <- as.numeric(match_mmss[valid_mmss, 3])

    valid_seconds <- seconds < 60

    parsed <- rep(NA_real_, length(minutes))
    parsed[valid_seconds] <-
      minutes[valid_seconds] * 60 + seconds[valid_seconds]

    result[which(valid)[valid_mmss]] <- parsed
  }

  # Format HH:MM:SS
  match_hhmmss <- stringr::str_match(
    values,
    "^(\\d+):([0-5]?\\d):([0-5]?\\d)$"
  )

  valid_hhmmss <- !is.na(match_hhmmss[, 1])

  if (any(valid_hhmmss)) {
    hours <- as.numeric(match_hhmmss[valid_hhmmss, 2])
    minutes <- as.numeric(match_hhmmss[valid_hhmmss, 3])
    seconds <- as.numeric(match_hhmmss[valid_hhmmss, 4])

    parsed <-
      hours * 3600 + minutes * 60 + seconds

    result[which(valid)[valid_hhmmss]] <- parsed
  }

  result
}

# ------------------------------------------------------------
# 2. BUILD DIAGNOSTIC LONG
# ------------------------------------------------------------

build_diagnostic_long <- function(
  diagnostic_data,
  diagnostic_eligibility
) {
  item_columns <- names(diagnostic_data)[
    stringr::str_detect(
      names(diagnostic_data),
      "^q[0-9]+$"
    )
  ]

  if (length(item_columns) != 15L) {
    stop(
      "Diagnostic must contain exactly 15 item columns.",
      call. = FALSE
    )
  }

  diagnostic_long <- diagnostic_data |>
    dplyr::select(
      student_id,
      source_type,
      source_name,
      school,
      analysis_group,
      topic,
      source_file,
      source_relative_path,
      dplyr::all_of(item_columns)
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(item_columns),
      names_to = "item",
      values_to = "response"
    ) |>
    dplyr::mutate(
      item = stringr::str_remove(item, "^q"),
      item = as.integer(item),
      response = stringr::str_trim(
        as.character(response)
      ),
      answer_option = stringr::str_extract(
        response,
        "^[A-D]"
      ),
      response_status = dplyr::case_when(
        is.na(response) ~ "Missing",
        response == "-" ~ "Unanswered",
        stringr::str_detect(
          response,
          stringr::regex("\\(BENAR\\)", ignore_case = TRUE)
        ) ~ "Correct",
        stringr::str_detect(
          response,
          stringr::regex("\\(SALAH\\)", ignore_case = TRUE)
        ) ~ "Incorrect",
        TRUE ~ "Unrecognized"
      ),
      correct = dplyr::case_when(
        response_status == "Correct" ~ 1L,
        response_status == "Incorrect" ~ 0L,
        TRUE ~ NA_integer_
      )
    ) |>
    dplyr::left_join(
      diagnostic_eligibility |>
        dplyr::select(
          student_id,
          diagnostic_score,
          diagnostic_pass,
          remedial_eligible
        ),
      by = "student_id"
    )

  if (
    anyDuplicated(
      diagnostic_long[c("student_id", "item")]
    )
  ) {
    stop(
      "Duplicate student-item keys in Diagnostic long data.",
      call. = FALSE
    )
  }

  diagnostic_long
}

# ------------------------------------------------------------
# 3. BUILD REMEDIAL AUXILIARY LONG
# ------------------------------------------------------------

build_remedial_auxiliary_long <- function(remedial_data) {
  measure_columns <- names(remedial_data)[
    stringr::str_detect(
      names(remedial_data),
      "^soal_[0-9]+_paket_[abc]_"
    )
  ]

  auxiliary_long <- remedial_data |>
    dplyr::select(
      student_id,
      dplyr::all_of(measure_columns)
    ) |>
    tidyr::pivot_longer(
      cols = -student_id,
      names_to = "variable",
      values_to = "value"
    ) |>
    tidyr::extract(
      variable,
      into = c("item", "package", "measure"),
      regex = "^soal_([0-9]+)_paket_([abc])_(.+)$",
      remove = TRUE
    ) |>
    dplyr::mutate(
      student_id = as.character(student_id),
      item = as.character(item),
      package = tolower(package),
      value = as.character(value)
    ) |>
    dplyr::filter(
      !is.na(item),
      !is.na(package),
      measure != "jawaban"
    ) |>
    tidyr::pivot_wider(
      names_from = measure,
      values_from = value
    )

  expected_auxiliary_columns <- c(
    "durasi_soal",
    "durasi_pembahasan",
    "emosi_soal",
    "emosi_pembahasan"
  )

  for (column in expected_auxiliary_columns) {
    if (!column %in% names(auxiliary_long)) {
      auxiliary_long[[column]] <- NA_character_
    }
  }

  auxiliary_long <- auxiliary_long |>
    dplyr::rename(
      duration_item = durasi_soal,
      duration_explanation = durasi_pembahasan,
      emotion_item = emosi_soal,
      emotion_explanation = emosi_pembahasan
    ) |>
    dplyr::mutate(
      duration_item_seconds = parse_duration_seconds(
        duration_item
      ),
      duration_explanation_seconds = parse_duration_seconds(
        duration_explanation
      )
    )

  if (
    anyDuplicated(
      auxiliary_long[
        c("student_id", "item", "package")
      ]
    )
  ) {
    stop(
      "Duplicate student-item-package keys in auxiliary data.",
      call. = FALSE
    )
  }

  auxiliary_long
}

# ------------------------------------------------------------
# 4. BUILD REMEDIAL LONG
# ------------------------------------------------------------

build_remedial_long <- function(
  remedial_data,
  normalized_remedial,
  diagnostic_eligibility,
  diagnostic_data
) {
  auxiliary_long <- build_remedial_auxiliary_long(
    remedial_data
  )

  normalized_long <- normalized_remedial |>
    dplyr::mutate(
      student_id = as.character(student_id),
      item = stringr::str_remove(
        as.character(item),
        "^soal_"
      ),
      package = tolower(as.character(package))
    )

  # ----------------------------------------------------------
  # 1. Validate response keys
  # ----------------------------------------------------------

  response_keys <- c(
    "student_id",
    "item",
    "package"
  )

  if (
    anyDuplicated(
      normalized_long[response_keys]
    )
  ) {
    stop(
      "Duplicate student-item-package keys in normalized audit.",
      call. = FALSE
    )
  }

  # ----------------------------------------------------------
  # 2. Validate auxiliary keys
  # ----------------------------------------------------------

  if (
    anyDuplicated(
      auxiliary_long[response_keys]
    )
  ) {
    stop(
      "Duplicate student-item-package keys in auxiliary data.",
      call. = FALSE
    )
  }

  unmatched_auxiliary_keys <- normalized_long |>
    dplyr::distinct(
      student_id,
      item,
      package
    ) |>
    dplyr::anti_join(
      auxiliary_long |>
        dplyr::distinct(
          student_id,
          item,
          package
        ),
      by = response_keys
    )

  if (nrow(unmatched_auxiliary_keys) > 0L) {
    stop(
      "Some normalized response keys have no matching auxiliary data.",
      call. = FALSE
    )
  }

  # ----------------------------------------------------------
  # 3. Validate student identity coverage
  # ----------------------------------------------------------

  normalized_students <- normalized_long |>
    dplyr::distinct(student_id)

  missing_eligibility <- normalized_students |>
    dplyr::anti_join(
      diagnostic_eligibility |>
        dplyr::distinct(student_id),
      by = "student_id"
    )

  if (nrow(missing_eligibility) > 0L) {
    stop(
      "Some Remedial students have no Diagnostic eligibility record.",
      call. = FALSE
    )
  }

  missing_diagnostic_duration <- normalized_students |>
    dplyr::anti_join(
      diagnostic_data |>
        dplyr::distinct(student_id),
      by = "student_id"
    )

  if (nrow(missing_diagnostic_duration) > 0L) {
    stop(
      "Some Remedial students have no Diagnostic source record.",
      call. = FALSE
    )
  }

  # ----------------------------------------------------------
  # 4. Join normalized responses and auxiliary data
  # ----------------------------------------------------------

  remedial_long <- normalized_long |>
    dplyr::left_join(
      auxiliary_long,
      by = response_keys
    ) |>
    dplyr::left_join(
      diagnostic_eligibility |>
        dplyr::select(
          student_id,
          diagnostic_score,
          diagnostic_pass,
          remedial_eligible
        ),
      by = "student_id"
    )

  # ----------------------------------------------------------
  # 5. Join Diagnostic duration
  # ----------------------------------------------------------

  diagnostic_duration <- diagnostic_data |>
    dplyr::transmute(
      student_id,
      duration_diagnostic_raw = durasi_pengerjaan,
      duration_diagnostic_seconds = parse_duration_seconds(
        durasi_pengerjaan
      )
    )

  remedial_long <- remedial_long |>
    dplyr::left_join(
      diagnostic_duration,
      by = "student_id"
    ) |>
    dplyr::mutate(
      correct = correctness_analysis,
      item = as.integer(item),
      package = factor(
        package,
        levels = c("a", "b", "c"),
        labels = c("A", "B", "C")
      )
    ) |>
    dplyr::arrange(
      student_id,
      item,
      package
    )

  # ----------------------------------------------------------
  # 6. Validate final structure
  # ----------------------------------------------------------

  if (nrow(remedial_long) != 14040L) {
    stop(
      "Remedial long data must contain 14,040 rows.",
      call. = FALSE
    )
  }

  if (anyDuplicated(remedial_long[response_keys])) {
    stop(
      "Duplicate student-item-package keys in Remedial long data.",
      call. = FALSE
    )
  }

  remedial_long
}

# ------------------------------------------------------------
# 5. BUILD STUDENT PAIRED DATA FOR RQ1
# ------------------------------------------------------------

build_student_paired <- function(
  diagnostic_eligibility,
  diagnostic_data,
  remedial_data
) {
  # Validate source Remedial score columns

  validate_required_columns(
    data = remedial_data,
    required_columns = c(
      "student_id",
      "skor"
    ),
    object_name = "remedial_data"
  )

  if (anyDuplicated(remedial_data$student_id)) {
    stop(
      "Duplicate student IDs in remedial_data.",
      call. = FALSE
    )
  }

  # Extract source Remedial score directly from Excel

  remedial_score_source <- remedial_data |>
    dplyr::transmute(
      student_id,
      remedial_score_source_raw = stringr::str_trim(
        as.character(skor)
      ),
      remedial_score_source = readr::parse_number(
        dplyr::na_if(
          remedial_score_source_raw,
          "-"
        )
      )
    )

  # Validate parsed source scores

  if (
    any(
      remedial_score_source$remedial_score_source < 0 |
        remedial_score_source$remedial_score_source > 100,
      na.rm = TRUE
    )
  ) {
    stop(
      "Source Remedial score outside valid range (0-100).",
      call. = FALSE
    )
  }

  # Build paired student-level dataset

  paired_data <- diagnostic_eligibility |>
    dplyr::left_join(
      remedial_score_source,
      by = "student_id"
    ) |>
    dplyr::mutate(
      score_change_source = remedial_score_source - diagnostic_score,

      pair_included_source = !is.na(diagnostic_score) &
        !is.na(remedial_score_source),

      pair_exclusion_reason_source = dplyr::case_when(
        is.na(diagnostic_score) &
          is.na(remedial_score_source) ~
          "Missing Diagnostic and source Remedial score",

        is.na(diagnostic_score) ~
          "Missing Diagnostic score",

        is.na(remedial_score_source) ~
          "Missing source Remedial score",

        TRUE ~ NA_character_
      ),

      trajectory_source = dplyr::case_when(
        is.na(score_change_source) ~ NA_character_,
        score_change_source > 0 ~ "Naik",
        score_change_source == 0 ~ "Tetap",
        score_change_source < 0 ~ "Turun"
      )
    )

  # Attach Diagnostic duration

  diagnostic_duration <- diagnostic_data |>
    dplyr::transmute(
      student_id,
      duration_diagnostic_raw = durasi_pengerjaan,
      duration_diagnostic_seconds = parse_duration_seconds(
        durasi_pengerjaan
      )
    )

  paired_data <- paired_data |>
    dplyr::left_join(
      diagnostic_duration,
      by = "student_id"
    ) |>
    dplyr::arrange(student_id)

  # Validate paired data structure

  if (nrow(paired_data) != 468L) {
    stop(
      "Student paired data must contain 468 students.",
      call. = FALSE
    )
  }

  if (anyDuplicated(paired_data$student_id)) {
    stop(
      "Duplicate student IDs in paired data.",
      call. = FALSE
    )
  }

  # Validate source score coverage

  if (sum(!is.na(paired_data$remedial_score_source)) == 0L) {
    stop(
      "No valid source Remedial scores were matched to students.",
      call. = FALSE
    )
  }

  # Validate paired score calculation

  expected_score_change <-
    paired_data$remedial_score_source -
    paired_data$diagnostic_score

  if (
    !isTRUE(all.equal(
      paired_data$score_change_source,
      expected_score_change
    ))
  ) {
    stop(
      "Source Remedial score change calculation is inconsistent.",
      call. = FALSE
    )
  }

  paired_data
}

# ------------------------------------------------------------
# 6. VALIDATE LONG DATASETS
# ------------------------------------------------------------

validate_long_datasets <- function(
  diagnostic_long,
  remedial_long,
  student_paired
) {
  diagnostic_duplicate_keys <- diagnostic_long |>
    dplyr::count(
      student_id,
      item
    ) |>
    dplyr::filter(n > 1)

  remedial_duplicate_keys <- remedial_long |>
    dplyr::count(
      student_id,
      item,
      package
    ) |>
    dplyr::filter(n > 1)

  validation <- tibble::tibble(
    dataset = c(
      "Diagnostic long",
      "Remedial long",
      "Student paired"
    ),
    n_rows = c(
      nrow(diagnostic_long),
      nrow(remedial_long),
      nrow(student_paired)
    ),
    n_students = c(
      dplyr::n_distinct(diagnostic_long$student_id),
      dplyr::n_distinct(remedial_long$student_id),
      dplyr::n_distinct(student_paired$student_id)
    ),
    duplicate_keys = c(
      nrow(diagnostic_duplicate_keys),
      nrow(remedial_duplicate_keys),
      sum(duplicated(student_paired$student_id))
    )
  )

  if (nrow(diagnostic_long) != 7020L) {
    stop(
      "Diagnostic long data must contain 7,020 rows.",
      call. = FALSE
    )
  }

  if (nrow(remedial_long) != 14040L) {
    stop(
      "Remedial long data must contain 14,040 rows.",
      call. = FALSE
    )
  }

  if (nrow(student_paired) != 468L) {
    stop(
      "Student paired data must contain 468 rows.",
      call. = FALSE
    )
  }

  if (any(validation$duplicate_keys > 0)) {
    stop(
      "Duplicate keys detected in long datasets.",
      call. = FALSE
    )
  }

  validation
}
