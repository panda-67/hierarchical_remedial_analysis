############################################################
# STUDENT ID REGISTRY
############################################################

validate_student_registry <- function(registry) {
  if (!is.data.frame(registry)) {
    stop("Student ID registry must be a data frame.", call. = FALSE)
  }

  key_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "student_name_key"
  )

  required_columns <- c(key_columns, "student_id")
  missing_columns <- setdiff(required_columns, names(registry))

  if (length(missing_columns) > 0L) {
    stop(
      "Student ID registry is missing columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  registry <- registry |>
    dplyr::select(dplyr::all_of(required_columns)) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(required_columns),
        as.character
      )
    )

  invalid_keys <- registry |>
    dplyr::filter(
      is.na(.data$source_type) |
        !nzchar(trimws(.data$source_type)) |
        is.na(.data$source_name) |
        !nzchar(trimws(.data$source_name)) |
        is.na(.data$student_name_key) |
        !nzchar(trimws(.data$student_name_key))
    )

  if (nrow(invalid_keys) > 0L) {
    stop(
      "Student ID registry contains invalid identity keys.",
      call. = FALSE
    )
  }

  invalid_ids <- is.na(registry$student_id) |
    !grepl("^STU_[0-9]{4,}$", registry$student_id)

  if (any(invalid_ids)) {
    stop(
      "Student ID registry contains missing or invalid student IDs.",
      call. = FALSE
    )
  }

  if (
    anyDuplicated(registry$student_id) > 0L ||
      anyDuplicated(registry[key_columns]) > 0L
  ) {
    stop(
      "Student ID registry contains duplicate IDs or identity keys.",
      call. = FALSE
    )
  }

  invisible(registry)
}


prepare_student_keys <- function(data, dataset_name) {
  if (!is.data.frame(data)) {
    stop(
      dataset_name,
      " data must be a data frame.",
      call. = FALSE
    )
  }

  required_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "nama_siswa"
  )

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0L) {
    stop(
      dataset_name,
      " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (!exists("normalize_student_name", mode = "function")) {
    stop(
      "normalize_student_name() must be defined before using student ID functions.",
      call. = FALSE
    )
  }

  data |>
    dplyr::mutate(
      student_name_key = normalize_student_name(.data$nama_siswa)
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(
          c(
            "source_type",
            "source_name",
            "analysis_group",
            "student_name_key"
          )
        ),
        as.character
      )
    )
}


build_student_id_registry <- function(
  diagnostic_data,
  remedial_data,
  registry_path = STUDENT_ID_REGISTRY_RDS,
  expected_students = EXPECTED_N_STUDENTS
) {
  key_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "student_name_key"
  )

  if (
    length(expected_students) != 1L ||
      is.na(expected_students) ||
      expected_students < 1 ||
      expected_students != as.integer(expected_students)
  ) {
    stop(
      "expected_students must be a positive integer.",
      call. = FALSE
    )
  }

  if (
    length(registry_path) != 1L ||
      is.na(registry_path) ||
      !nzchar(trimws(registry_path))
  ) {
    stop("registry_path must be a valid file path.", call. = FALSE)
  }

  diagnostic_keys <- prepare_student_keys(
    diagnostic_data,
    "Diagnostic"
  ) |>
    dplyr::select(dplyr::all_of(key_columns)) |>
    dplyr::distinct()

  remedial_keys <- prepare_student_keys(
    remedial_data,
    "Remedial"
  ) |>
    dplyr::select(dplyr::all_of(key_columns)) |>
    dplyr::distinct()

  invalid_keys <- dplyr::bind_rows(
    diagnostic_keys,
    remedial_keys
  ) |>
    dplyr::filter(
      is.na(.data$source_type) |
        !nzchar(trimws(.data$source_type)) |
        is.na(.data$source_name) |
        !nzchar(trimws(.data$source_name)) |
        is.na(.data$student_name_key) |
        !nzchar(trimws(.data$student_name_key))
    )

  if (nrow(invalid_keys) > 0L) {
    stop(
      "Diagnostic or Remedial contains invalid student identity keys.",
      call. = FALSE
    )
  }

  diagnostic_only <- dplyr::anti_join(
    diagnostic_keys,
    remedial_keys,
    by = key_columns,
    na_matches = "na"
  )

  remedial_only <- dplyr::anti_join(
    remedial_keys,
    diagnostic_keys,
    by = key_columns,
    na_matches = "na"
  )

  if (
    nrow(diagnostic_only) > 0L ||
      nrow(remedial_only) > 0L
  ) {
    stop(
      paste(
        "Diagnostic and Remedial student identities do not match.",
        "Resolve unmatched identities before generating student IDs."
      ),
      call. = FALSE
    )
  }

  current_keys <- diagnostic_keys

  if (nrow(current_keys) != expected_students) {
    stop(
      sprintf(
        "Expected %d unique students, but found %d.",
        expected_students,
        nrow(current_keys)
      ),
      call. = FALSE
    )
  }

  if (file.exists(registry_path)) {
    registry <- readRDS(registry_path)
    validate_student_registry(registry)

    registry <- registry |>
      dplyr::select(
        dplyr::all_of(c(key_columns, "student_id"))
      ) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(key_columns),
          as.character
        )
      )
  } else {
    registry <- tibble::tibble(
      source_type = character(),
      source_name = character(),
      analysis_group = character(),
      student_name_key = character(),
      student_id = character()
    )
  }

  new_keys <- current_keys |>
    dplyr::anti_join(
      registry,
      by = key_columns,
      na_matches = "na"
    ) |>
    dplyr::arrange(
      .data$source_type,
      .data$source_name,
      dplyr::desc(is.na(.data$analysis_group)),
      dplyr::coalesce(.data$analysis_group, ""),
      .data$student_name_key
    )

  if (nrow(new_keys) > 0L) {
    existing_numbers <- if (nrow(registry) > 0L) {
      as.numeric(sub("^STU_", "", registry$student_id))
    } else {
      numeric()
    }

    next_number <- if (length(existing_numbers) > 0L) {
      max(existing_numbers) + 1
    } else {
      1
    }

    last_number <- next_number + nrow(new_keys) - 1

    if (
      !is.finite(last_number) ||
        last_number > .Machine$integer.max
    ) {
      stop(
        "Student ID sequence exceeds the supported integer range.",
        call. = FALSE
      )
    }

    new_keys <- new_keys |>
      dplyr::mutate(
        student_id = sprintf(
          "STU_%04d",
          as.integer(next_number + dplyr::row_number() - 1L)
        )
      )

    registry <- dplyr::bind_rows(
      registry,
      new_keys
    )
  }

  validate_student_registry(registry)

  registry
}


############################################################
# ASSIGN STUDENT ID
############################################################

assign_student_id <- function(
  data,
  registry,
  dataset_name
) {
  key_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "student_name_key"
  )

  validate_student_registry(registry)

  data_with_key <- prepare_student_keys(
    data,
    dataset_name
  ) |>
    dplyr::select(-dplyr::any_of("student_id"))

  invalid_keys <- data_with_key |>
    dplyr::filter(
      is.na(.data$source_type) |
        !nzchar(trimws(.data$source_type)) |
        is.na(.data$source_name) |
        !nzchar(trimws(.data$source_name)) |
        is.na(.data$student_name_key) |
        !nzchar(trimws(.data$student_name_key))
    )

  if (nrow(invalid_keys) > 0L) {
    stop(
      dataset_name,
      " contains invalid student identity keys.",
      call. = FALSE
    )
  }

  assigned_data <- data_with_key |>
    dplyr::left_join(
      registry,
      by = key_columns,
      relationship = "many-to-one",
      na_matches = "na"
    )

  if (nrow(assigned_data) != nrow(data)) {
    stop(
      dataset_name,
      ": row count changed during student ID assignment.",
      call. = FALSE
    )
  }

  unmatched_records <- assigned_data |>
    dplyr::filter(is.na(.data$student_id))

  if (nrow(unmatched_records) > 0L) {
    stop(
      sprintf(
        "%s: %d records could not be assigned a student_id.",
        dataset_name,
        nrow(unmatched_records)
      ),
      call. = FALSE
    )
  }

  assigned_data |>
    dplyr::select(-dplyr::all_of("student_name_key"))
}


############################################################
# MERGE DIAGNOSTIC AND REMEDIAL
############################################################

merge_student_data <- function(diagnostic, remedial) {
  if (
    !is.data.frame(diagnostic) ||
      !is.data.frame(remedial)
  ) {
    stop(
      "Diagnostic and Remedial must both be data frames.",
      call. = FALSE
    )
  }

  if (
    !"student_id" %in% names(diagnostic) ||
      !"student_id" %in% names(remedial)
  ) {
    stop(
      "Both datasets must contain student_id.",
      call. = FALSE
    )
  }

  diagnostic_check <- validate_student_id(diagnostic)
  remedial_check <- validate_student_id(remedial)

  if (
    diagnostic_check$missing_student_id > 0L ||
      diagnostic_check$duplicate_id > 0L ||
      remedial_check$missing_student_id > 0L ||
      remedial_check$duplicate_id > 0L
  ) {
    stop(
      "Diagnostic or Remedial contains missing or duplicate student IDs.",
      call. = FALSE
    )
  }
  diagnostic_ids <- unique(diagnostic$student_id)
  remedial_ids <- unique(remedial$student_id)

  diagnostic_only <- setdiff(diagnostic_ids, remedial_ids)
  remedial_only <- setdiff(remedial_ids, diagnostic_ids)

  if (
    length(diagnostic_only) > 0L ||
      length(remedial_only) > 0L
  ) {
    stop(
      sprintf(
        paste(
          "Student ID sets do not match.",
          "Diagnostic only: %d; Remedial only: %d."
        ),
        length(diagnostic_only),
        length(remedial_only)
      ),
      call. = FALSE
    )
  }

  merged <- diagnostic |>
    dplyr::left_join(
      remedial,
      by = "student_id",
      suffix = c("_diag", "_rem"),
      relationship = "one-to-one"
    )

  if (nrow(merged) != nrow(diagnostic)) {
    stop(
      "Row count changed during Diagnostic–Remedial merge.",
      call. = FALSE
    )
  }

  if (anyDuplicated(merged$student_id) > 0L) {
    stop(
      "Merged dataset contains duplicate student IDs.",
      call. = FALSE
    )
  }

  merged
}


############################################################
# STUDENT ID VALIDATION
############################################################

validate_student_id <- function(data) {
  if (!is.data.frame(data) || !"student_id" %in% names(data)) {
    stop(
      "Input must be a data frame containing student_id.",
      call. = FALSE
    )
  }

  student_ids <- as.character(data$student_id)

  missing_ids <- is.na(student_ids) |
    !nzchar(trimws(student_ids))

  valid_ids <- student_ids[!missing_ids]

  list(
    n_rows = nrow(data),
    n_unique_students = length(unique(valid_ids)),
    missing_student_id = sum(missing_ids),
    duplicate_id = sum(duplicated(valid_ids))
  )
}


check_merge <- function(master) {
  validate_student_id(master)
}


############################################################
# TOPIC FILTERING
############################################################

filter_topic <- function(data, topic_filter = NULL) {
  if (is.null(topic_filter)) {
    return(data)
  }

  if (
    length(topic_filter) != 1L ||
      is.na(topic_filter) ||
      !nzchar(trimws(topic_filter))
  ) {
    stop(
      "topic_filter must be NULL or one non-empty string.",
      call. = FALSE
    )
  }

  if (!"topic" %in% names(data)) {
    stop(
      "Cannot filter topic: input data has no topic column.",
      call. = FALSE
    )
  }

  data |>
    dplyr::filter(
      stringr::str_detect(
        stringr::str_to_lower(
          dplyr::coalesce(as.character(.data$topic), "")
        ),
        stringr::fixed(
          stringr::str_to_lower(topic_filter)
        )
      )
    )
}


############################################################
# MERGE ALL
############################################################

merge_all <- function(
  data_raw,
  topic_filter = NULL
) {
  required_datasets <- c("diagnostic", "remedial")

  if (
    !is.list(data_raw) ||
      !all(required_datasets %in% names(data_raw))
  ) {
    stop(
      "data_raw must contain diagnostic and remedial datasets.",
      call. = FALSE
    )
  }

  diagnostic <- filter_topic(
    data_raw$diagnostic,
    topic_filter
  )

  remedial <- filter_topic(
    data_raw$remedial,
    topic_filter
  )

  if (
    nrow(diagnostic) == 0L ||
      nrow(remedial) == 0L
  ) {
    stop(
      "Topic filtering resulted in an empty Diagnostic or Remedial dataset.",
      call. = FALSE
    )
  }

  merged <- merge_student_data(
    diagnostic,
    remedial
  )

  list(
    diagnostic = diagnostic,
    remedial = remedial,
    master = merged,
    report = check_merge(merged)
  )
}
