############################################################
# DATA VALIDATION FUNCTIONS
# File : functions_validation.R
############################################################

# ==========================================================
# 0. VALIDATE DATA RAW
# ==========================================================
validate_raw_data_directory <- function(
  raw_dir = DIR_RAW
) {
  excel_files <- list.files(
    path = raw_dir,
    pattern = "\\.(xlsx|xls)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(excel_files) == 0) {
    stop(
      "No Excel files found in: ",
      raw_dir,
      "\nPlease place the original Excel files (.xlsx or .xls) inside data/raw/.",
      call. = FALSE
    )
  }

  message(
    "Raw data validation passed: ",
    length(excel_files),
    " Excel file(s) found."
  )

  invisible(excel_files)
}

# ==========================================================
# 1. VALIDATE BASIC DATASET STRUCTURE
# ==========================================================

validate_dataset_structure <- function(
  data,
  dataset_name,
  expected_attempt,
  required_columns
) {
  if (!is.data.frame(data)) {
    stop(
      dataset_name,
      " must be a data frame.",
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop(
      dataset_name,
      " contains no observations.",
      call. = FALSE
    )
  }

  missing_columns <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      dataset_name,
      " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  required_metadata <- c(
    METADATA_COLUMNS,
    "attempt",
    "source_file",
    "source_relative_path"
  )

  missing_metadata <- setdiff(
    required_metadata,
    names(data)
  )

  if (length(missing_metadata) > 0L) {
    stop(
      dataset_name,
      " is missing metadata columns: ",
      paste(missing_metadata, collapse = ", "),
      call. = FALSE
    )
  }

  attempt_values <- unique(
    stats::na.omit(data$attempt)
  )

  if (
    length(attempt_values) != 1L ||
      !identical(
        as.character(attempt_values),
        expected_attempt
      )
  ) {
    stop(
      dataset_name,
      " contains unexpected attempt values: ",
      paste(attempt_values, collapse = ", "),
      call. = FALSE
    )
  }

  invalid_source_types <- setdiff(
    unique(stats::na.omit(data$source_type)),
    SOURCE_TYPE_LEVELS
  )

  if (length(invalid_source_types) > 0L) {
    stop(
      dataset_name,
      " contains invalid source_type values: ",
      paste(invalid_source_types, collapse = ", "),
      call. = FALSE
    )
  }

  if (anyNA(data$source_type)) {
    stop(
      dataset_name,
      " contains missing source_type values.",
      call. = FALSE
    )
  }

  if (anyNA(data$source_name) || any(data$source_name == "")) {
    stop(
      dataset_name,
      " contains missing or empty source_name values.",
      call. = FALSE
    )
  }

  if (
    anyNA(data$topic) ||
      any(data$topic != ANALYSIS_TOPIC)
  ) {
    stop(
      dataset_name,
      " contains missing or unexpected topic values.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# ==========================================================
# 2. VALIDATE IMPORTED DATASETS
# ==========================================================

validate_imported_datasets <- function(
  diagnostic_data,
  remedial_data
) {
  diagnostic_required <- c(
    "nama_siswa",
    "nis",
    "skor",
    "durasi_pengerjaan"
  )

  remedial_required <- c(
    "nama_siswa",
    "skor",
    "status_remedial"
  )

  validate_dataset_structure(
    data = diagnostic_data,
    dataset_name = "Diagnostic dataset",
    expected_attempt = "Diagnostic",
    required_columns = diagnostic_required
  )

  validate_dataset_structure(
    data = remedial_data,
    dataset_name = "Remedial dataset",
    expected_attempt = "Remedial",
    required_columns = remedial_required
  )

  message("Dataset structure validation passed.")

  invisible(TRUE)
}


# ==========================================================
# 3. SUMMARIZE MISSING VALUES
# ==========================================================

summarize_missing_values <- function(
  data,
  dataset_name
) {
  tibble::tibble(
    dataset = dataset_name,
    column = names(data),
    n_missing = vapply(
      data,
      function(x) sum(is.na(x)),
      integer(1)
    ),
    pct_missing = vapply(
      data,
      function(x) {
        round(
          mean(is.na(x)) * 100,
          2
        )
      },
      numeric(1)
    )
  ) |>
    dplyr::arrange(
      dplyr::desc(.data$pct_missing),
      .data$column
    )
}


# ==========================================================
# 4. SUMMARIZE DUPLICATE ROWS
# ==========================================================

summarize_duplicate_rows <- function(
  data,
  dataset_name
) {
  duplicate_index <- duplicated(data)

  tibble::tibble(
    dataset = dataset_name,
    total_rows = nrow(data),
    duplicate_rows = sum(duplicate_index),
    unique_rows = nrow(data) - sum(duplicate_index)
  )
}


# ==========================================================
# 5. SUMMARIZE SOURCE METADATA
# ==========================================================

summarize_source_metadata <- function(
  data,
  dataset_name
) {
  data |>
    dplyr::count(
      source_type,
      source_name,
      school,
      analysis_group,
      topic,
      attempt,
      name = "n_observations"
    ) |>
    dplyr::mutate(
      dataset = dataset_name,
      .before = 1
    )
}


# ==========================================================
# 6. GENERATE IMPORT VALIDATION REPORT
# ==========================================================

generate_import_validation_report <- function(
  diagnostic_data,
  remedial_data
) {
  missingness <- dplyr::bind_rows(
    summarize_missing_values(
      diagnostic_data,
      "Diagnostic"
    ),
    summarize_missing_values(
      remedial_data,
      "Remedial"
    )
  )

  duplicates <- dplyr::bind_rows(
    summarize_duplicate_rows(
      diagnostic_data,
      "Diagnostic"
    ),
    summarize_duplicate_rows(
      remedial_data,
      "Remedial"
    )
  )

  metadata <- dplyr::bind_rows(
    summarize_source_metadata(
      diagnostic_data,
      "Diagnostic"
    ),
    summarize_source_metadata(
      remedial_data,
      "Remedial"
    )
  )

  list(
    missingness = missingness,
    duplicates = duplicates,
    metadata = metadata
  )
}


# ==========================================================
# 7. PREPARE STUDENT MATCHING KEYS
# ==========================================================

normalize_student_name <- function(name) {
  name |>
    as.character() |>
    stringr::str_to_upper() |>
    stringr::str_squish()
}


# ==========================================================
# 8. BUILD STUDENT REGISTRY
# ==========================================================

build_student_registry <- function(
  data,
  dataset_name
) {
  registry <- data |>
    dplyr::transmute(
      source_type,
      source_name,
      analysis_group,
      student_name = nama_siswa,
      student_name_key = normalize_student_name(nama_siswa)
    ) |>
    dplyr::filter(
      !is.na(.data$student_name_key),
      .data$student_name_key != ""
    )

  if ("nis" %in% names(data)) {
    registry$nis <- as.character(data$nis)
  } else {
    registry$nis <- NA_character_
  }

  registry |>
    dplyr::group_by(
      .data$source_type,
      .data$source_name,
      .data$analysis_group,
      .data$student_name_key
    ) |>
    dplyr::summarise(
      student_name = dplyr::first(.data$student_name),
      n_records = dplyr::n(),
      n_nis = dplyr::n_distinct(
        .data$nis,
        na.rm = TRUE
      ),
      nis_values = paste(
        sort(unique(stats::na.omit(.data$nis))),
        collapse = "; "
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      dataset = dataset_name,
      .before = 1
    )
}


# ==========================================================
# 9. SUMMARIZE STUDENT MATCHING CANDIDATES
# ==========================================================

summarize_student_matching <- function(
  diagnostic_data,
  remedial_data
) {
  diagnostic_registry <- build_student_registry(
    diagnostic_data,
    "Diagnostic"
  )

  remedial_registry <- build_student_registry(
    remedial_data,
    "Remedial"
  )

  matching_keys <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "student_name_key"
  )

  diagnostic_keys <- diagnostic_registry |>
    dplyr::select(
      dplyr::all_of(matching_keys)
    )

  remedial_keys <- remedial_registry |>
    dplyr::select(
      dplyr::all_of(matching_keys)
    )

  matched <- dplyr::inner_join(
    diagnostic_keys,
    remedial_keys,
    by = matching_keys,
    na_matches = "na"
  )

  unmatched_diagnostic <- dplyr::anti_join(
    diagnostic_keys,
    remedial_keys,
    by = matching_keys,
    na_matches = "na"
  )

  unmatched_remedial <- dplyr::anti_join(
    remedial_keys,
    diagnostic_keys,
    by = matching_keys,
    na_matches = "na"
  )

  ambiguous_diagnostic <- diagnostic_registry |>
    dplyr::filter(
      .data$n_nis > 1L
    )

  ambiguous_remedial <- remedial_registry |>
    dplyr::filter(
      .data$n_records > 1L
    )

  summary <- tibble::tibble(
    metric = c(
      "Diagnostic unique student keys",
      "Remedial unique student keys",
      "Matched student keys",
      "Unmatched Diagnostic keys",
      "Unmatched Remedial keys",
      "Diagnostic names associated with multiple NIS",
      "Remedial names repeated within source/group"
    ),
    n = c(
      nrow(diagnostic_registry),
      nrow(remedial_registry),
      nrow(matched),
      nrow(unmatched_diagnostic),
      nrow(unmatched_remedial),
      nrow(ambiguous_diagnostic),
      nrow(ambiguous_remedial)
    )
  )

  list(
    summary = summary,
    diagnostic_registry = diagnostic_registry,
    remedial_registry = remedial_registry,
    matched = matched,
    unmatched_diagnostic = unmatched_diagnostic,
    unmatched_remedial = unmatched_remedial,
    ambiguous_diagnostic = ambiguous_diagnostic,
    ambiguous_remedial = ambiguous_remedial
  )
}


# ==========================================================
# 10. INSPECT AMBIGUOUS STUDENT IDENTITIES
# ==========================================================

inspect_student_identity_cases <- function(
  diagnostic_data,
  remedial_data,
  student_matching
) {
  ambiguous_keys <- student_matching$ambiguous_diagnostic |>
    dplyr::select(
      source_type,
      source_name,
      analysis_group,
      student_name_key
    )

  extract_records <- function(data, dataset_name) {
    nis_values <- if ("nis" %in% names(data)) {
      as.character(data$nis)
    } else {
      rep(NA_character_, nrow(data))
    }

    dplyr::tibble(
      dataset = dataset_name,
      source_type = data$source_type,
      source_name = data$source_name,
      analysis_group = data$analysis_group,
      no = as.character(data$no),
      student_name = data$nama_siswa,
      student_name_key = normalize_student_name(
        data$nama_siswa
      ),
      nis = nis_values,
      source_file = data$source_file,
      source_relative_path = data$source_relative_path
    ) |>
      dplyr::semi_join(
        ambiguous_keys,
        by = c(
          "source_type",
          "source_name",
          "analysis_group",
          "student_name_key"
        ),
        na_matches = "na"
      )
  }

  dplyr::bind_rows(
    extract_records(
      diagnostic_data,
      "Diagnostic"
    ),
    extract_records(
      remedial_data,
      "Remedial"
    )
  ) |>
    dplyr::arrange(
      .data$source_type,
      .data$source_name,
      .data$analysis_group,
      .data$student_name_key,
      .data$dataset,
      .data$source_file,
      .data$no
    )
}


# ==========================================================
# 11. EXCLUDE AMBIGUOUS STUDENT IDENTITIES
# ==========================================================

exclude_ambiguous_students <- function(
  diagnostic_data,
  remedial_data,
  student_matching,
  expected_students = 468L
) {
  matching_keys <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "student_name_key"
  )

  ambiguous_keys <- dplyr::bind_rows(
    student_matching$ambiguous_diagnostic,
    student_matching$ambiguous_remedial
  ) |>
    dplyr::select(
      dplyr::all_of(matching_keys)
    ) |>
    dplyr::distinct()

  diagnostic_tagged <- diagnostic_data |>
    dplyr::mutate(
      student_name_key = normalize_student_name(
        .data$nama_siswa
      )
    )

  remedial_tagged <- remedial_data |>
    dplyr::mutate(
      student_name_key = normalize_student_name(
        .data$nama_siswa
      )
    )

  # Extract records to be excluded
  excluded_diagnostic <- diagnostic_tagged |>
    dplyr::semi_join(
      ambiguous_keys,
      by = matching_keys,
      na_matches = "na"
    ) |>
    dplyr::mutate(
      dataset = "Diagnostic",
      exclusion_reason = "Ambiguous student identity",
      .before = 1
    )

  excluded_remedial <- remedial_tagged |>
    dplyr::semi_join(
      ambiguous_keys,
      by = matching_keys,
      na_matches = "na"
    ) |>
    dplyr::mutate(
      dataset = "Remedial",
      exclusion_reason = "Ambiguous student identity",
      .before = 1
    )

  excluded_records <- dplyr::bind_rows(
    excluded_diagnostic,
    excluded_remedial
  )

  # Remove ambiguous records
  clean_diagnostic <- diagnostic_tagged |>
    dplyr::anti_join(
      ambiguous_keys,
      by = matching_keys,
      na_matches = "na"
    ) |>
    dplyr::select(
      -dplyr::all_of("student_name_key")
    )

  clean_remedial <- remedial_tagged |>
    dplyr::anti_join(
      ambiguous_keys,
      by = matching_keys,
      na_matches = "na"
    ) |>
    dplyr::select(
      -dplyr::all_of("student_name_key")
    )

  # Validate expected row counts
  if (
    nrow(clean_diagnostic) != expected_students ||
      nrow(clean_remedial) != expected_students
  ) {
    stop(
      "Unexpected number of students after exclusion. ",
      "Diagnostic: ",
      nrow(clean_diagnostic),
      "; Remedial: ",
      nrow(clean_remedial),
      "; Expected: ",
      expected_students,
      call. = FALSE
    )
  }

  # Validate uniqueness of matching keys
  diagnostic_keys <- clean_diagnostic |>
    dplyr::mutate(
      student_name_key = normalize_student_name(
        .data$nama_siswa
      )
    ) |>
    dplyr::select(
      dplyr::all_of(matching_keys)
    )

  remedial_keys <- clean_remedial |>
    dplyr::mutate(
      student_name_key = normalize_student_name(
        .data$nama_siswa
      )
    ) |>
    dplyr::select(
      dplyr::all_of(matching_keys)
    )

  if (
    anyDuplicated(diagnostic_keys) > 0L ||
      anyDuplicated(remedial_keys) > 0L
  ) {
    stop(
      "Duplicate student identity keys remain after exclusion.",
      call. = FALSE
    )
  }

  # Validate exact correspondence between datasets
  unmatched_diagnostic <- dplyr::anti_join(
    diagnostic_keys,
    remedial_keys,
    by = matching_keys,
    na_matches = "na"
  )

  unmatched_remedial <- dplyr::anti_join(
    remedial_keys,
    diagnostic_keys,
    by = matching_keys,
    na_matches = "na"
  )

  if (
    nrow(unmatched_diagnostic) > 0L ||
      nrow(unmatched_remedial) > 0L
  ) {
    stop(
      "Diagnostic and Remedial student identities do not match.",
      call. = FALSE
    )
  }

  list(
    diagnostic = clean_diagnostic,
    remedial = clean_remedial,
    excluded = excluded_records
  )
}
