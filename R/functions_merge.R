build_student_id_registry <- function(
  diagnostic_data,
  remedial_data,
  registry_path,
  expected_students = 468L
) {
  key_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "student_name_key"
  )

  required_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "nama_siswa"
  )

  validate_input <- function(data, dataset_name) {
    missing_columns <- setdiff(required_columns, names(data))

    if (length(missing_columns) > 0L) {
      stop(
        sprintf(
          "%s is missing required columns: %s",
          dataset_name,
          paste(missing_columns, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    if (nrow(data) == 0L) {
      stop(
        sprintf("%s is empty.", dataset_name),
        call. = FALSE
      )
    }
  }

  validate_input(diagnostic_data, "Diagnostic")
  validate_input(remedial_data, "Remedial")

  prepare_keys <- function(data) {
    data |>
      dplyr::mutate(
        student_name_key = normalize_student_name(.data$nama_siswa)
      ) |>
      dplyr::select(dplyr::all_of(key_columns)) |>
      dplyr::distinct()
  }

  diagnostic_keys <- prepare_keys(diagnostic_data)
  remedial_keys <- prepare_keys(remedial_data)

  invalid_keys <- dplyr::bind_rows(
    diagnostic_keys,
    remedial_keys
  ) |>
    dplyr::filter(
      is.na(.data$source_type) |
        is.na(.data$source_name) |
        is.na(.data$student_name_key) |
        .data$student_name_key == ""
    )

  if (nrow(invalid_keys) > 0L) {
    stop(
      "Student identity keys contain missing or empty identity fields.",
      call. = FALSE
    )
  }

  diagnostic_only <- dplyr::anti_join(
    diagnostic_keys,
    remedial_keys,
    by = key_columns
  )

  remedial_only <- dplyr::anti_join(
    remedial_keys,
    diagnostic_keys,
    by = key_columns
  )

  if (nrow(diagnostic_only) > 0L || nrow(remedial_only) > 0L) {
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

    missing_registry_columns <- setdiff(
      c(key_columns, "student_id"),
      names(registry)
    )

    if (length(missing_registry_columns) > 0L) {
      stop(
        "Existing student ID registry has an invalid structure.",
        call. = FALSE
      )
    }

    registry <- registry |>
      dplyr::select(
        dplyr::all_of(c(key_columns, "student_id"))
      )

    if (
      anyDuplicated(registry$student_id) > 0L ||
        anyDuplicated(registry[key_columns]) > 0L
    ) {
      stop(
        "Existing student ID registry contains duplicate IDs or identities.",
        call. = FALSE
      )
    }

    valid_id_format <- grepl(
      "^STU_[0-9]{4,}$",
      registry$student_id
    )

    if (!all(valid_id_format)) {
      stop(
        "Existing registry contains invalid student ID formats.",
        call. = FALSE
      )
    }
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
      by = key_columns
    ) |>
    dplyr::arrange(
      .data$source_type,
      .data$source_name,
      .data$analysis_group,
      .data$student_name_key
    )

  if (nrow(new_keys) > 0L) {
    existing_numbers <- if (nrow(registry) > 0L) {
      as.integer(sub("^STU_", "", registry$student_id))
    } else {
      integer()
    }

    next_number <- if (length(existing_numbers) > 0L) {
      max(existing_numbers) + 1L
    } else {
      1L
    }

    new_keys <- new_keys |>
      dplyr::mutate(
        student_id = sprintf(
          "STU_%04d",
          next_number + seq_len(dplyr::n()) - 1L
        )
      )

    registry <- dplyr::bind_rows(
      registry,
      new_keys
    )
  }

  registry
}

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

  required_columns <- c(
    "source_type",
    "source_name",
    "analysis_group",
    "nama_siswa"
  )

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0L) {
    stop(
      sprintf(
        "%s is missing required columns: %s",
        dataset_name,
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  data_with_key <- data |>
    dplyr::select(-dplyr::any_of("student_id")) |>
    dplyr::mutate(
      student_name_key = normalize_student_name(.data$nama_siswa)
    )

  assigned_data <- data_with_key |>
    dplyr::left_join(
      registry,
      by = key_columns
    )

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
# MERGE STUDENT DATA
############################################################

merge_student_data <- function(diagnostic, remedial) {
  if (!"student_id" %in% names(diagnostic)) {
    stop("Diagnostic data does not contain student_id.")
  }

  if (!"student_id" %in% names(remedial)) {
    stop("Remedial data does not contain student_id.")
  }

  diagnostic |>
    dplyr::left_join(
      remedial,
      by = "student_id",
      suffix = c("_diag", "_rem"),
      relationship = "one-to-one"
    )
}


############################################################
# VALIDATE STUDENT ID
############################################################

validate_student_id <- function(master) {
  required_columns <- "student_id"

  missing_columns <- setdiff(
    required_columns,
    names(master)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  list(
    missing_student_id = sum(is.na(master$student_id)),
    duplicate_id = sum(
      duplicated(master$student_id[!is.na(master$student_id)])
    )
  )
}

############################################################
# CHECK MERGE
############################################################

check_merge <- function(master) {
  id_check <- validate_student_id(master)

  list(
    n_rows = nrow(master),
    n_unique_students = dplyr::n_distinct(master$student_id),
    missing_remedial = sum(is.na(master$status_remedial_rem)),
    missing_score_rem = sum(is.na(master$skor_rem)),
    missing_student_id = id_check$missing_student_id,
    duplicate_id = id_check$duplicate_id
  )
}

############################################################
# FILTER TOPIC
############################################################

filter_topic <- function(data, topic_filter = NULL) {
  if (is.null(topic_filter)) {
    return(data)
  }

  data |>
    dplyr::filter(
      stringr::str_detect(
        stringr::str_to_lower(.data$topic),
        stringr::str_to_lower(topic_filter)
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
  diagnostic <-
    filter_topic(
      data_raw$diagnostic,
      topic_filter
    )

  remedial <-
    filter_topic(
      data_raw$remedial,
      topic_filter
    )

  merged <-
    merge_student_data(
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

attach_student_id <- function(diagnostic, remedial) {
  student_key <-
    diagnostic |>
    dplyr::select(
      school,
      class,
      topic,
      nis,
      nama_siswa,
      jenis_kelamin,
      tanggal_lahir
    ) |>
    dplyr::distinct()

  remedial |>
    dplyr::left_join(
      student_key,
      by = c(
        "school",
        "class",
        "topic",
        "nama_siswa"
      )
    )
}
