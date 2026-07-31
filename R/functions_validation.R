validate_inventory <- function(inventory) {
  inventory |>
    dplyr::mutate(
      diagnostic_exist = !is.na(diagnostic_file),
      remedial_exist = !is.na(remedial_file),
      status = dplyr::if_else(
        diagnostic_exist & remedial_exist,
        "OK",
        "MISSING FILE"
      )
    )
}

validate_diagnostic <- function(data) {
  list(
    n_rows = nrow(data),
    duplicate_nis = sum(duplicated(data$nis)),
    duplicate_student = sum(duplicated(
      paste(data$school, data$class, data$topic, data$nama_siswa)
    )),
    missing_name = sum(is.na(data$nama_siswa) | data$nama_siswa == ""),
    missing_score = sum(is.na(data$skor)),
    missing_gender = sum(is.na(data$jenis_kelamin)),
    missing_status = sum(is.na(data$status_remedial))
  )
}

validate_remedial <- function(data) {
  list(
    n_rows = nrow(data),
    duplicate_student = sum(duplicated(
      paste(data$school, data$class, data$topic, data$nama_siswa)
    )),
    missing_name = sum(is.na(data$nama_siswa) | data$nama_siswa == ""),
    missing_score = sum(is.na(data$skor)),
    missing_status = sum(is.na(data$status_remedial)),
    missing_pass = sum(is.na(data$lulus))
  )
}

validate_students <- function(diagnostic, remedial) {
  key_diag <-
    diagnostic |>
    dplyr::transmute(
      school,
      class,
      topic,
      nama_siswa
    )

  key_rem <-
    remedial |>
    dplyr::transmute(
      school,
      class,
      topic,
      nama_siswa
    )

  only_diag <-
    dplyr::anti_join(
      key_diag,
      key_rem,
      by = c(
        "school",
        "class",
        "topic",
        "nama_siswa"
      )
    )

  only_rem <-
    dplyr::anti_join(
      key_rem,
      key_diag,
      by = c(
        "school",
        "class",
        "topic",
        "nama_siswa"
      )
    )

  list(
    diagnostic_only = only_diag,
    remedial_only = only_rem,
    n_missing_in_remedial = nrow(only_diag),
    n_missing_in_diagnostic = nrow(only_rem)
  )
}

validate_topics <- function(inventory) {
  inventory |>
    dplyr::count(
      school,
      class,
      topic
    )
}

validate_all <- function(data_raw) {
  list(
    inventory = validate_inventory(
      data_raw$inventory
    ),
    diagnostic = validate_diagnostic(
      data_raw$diagnostic
    ),
    remedial = validate_remedial(
      data_raw$remedial
    ),
    students = validate_students(
      data_raw$diagnostic,
      data_raw$remedial
    ),
    topics = validate_topics(
      data_raw$inventory
    )
  )
}

print_validation_report <- function(report) {
  cat("\n")
  cat("=============================\n")
  cat("VALIDATION REPORT\n")
  cat("=============================\n\n")

  cat("Diagnostic\n")
  print(report$diagnostic)

  cat("\n")

  cat("Remedial\n")
  print(report$remedial)

  cat("\n")

  cat("Student Matching\n")
  cat(
    "Missing in Remedial :",
    report$students$n_missing_in_remedial,
    "\n"
  )

  cat(
    "Missing in Diagnostic :",
    report$students$n_missing_in_diagnostic,
    "\n"
  )

  cat("\nInventory\n")
  print(report$inventory)
}
