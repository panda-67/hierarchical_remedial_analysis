merge_student_data <- function(diagnostic, remedial) {
  remedial <- attach_student_id(diagnostic, remedial)

  diagnostic |>
    dplyr::left_join(
      remedial,
      by = c(
        "school",
        "class",
        "topic",
        # "nama_siswa",
        "nis"
      ),
      suffix = c("_diag", "_rem")
    )
}

check_merge <- function(master) {
  id_check <- validate_student_id(master)

  list(
    n_rows = nrow(master),
    missing_remedial = sum(is.na(master$status_remedial_rem)),
    missing_score_rem = sum(is.na(master$skor_rem)),
    missing_nis = id_check$missing_nis,
    duplicate_id = id_check$duplicate_id
  )
}

merge_all <- function(data_raw) {
  merged <-
    merge_student_data(
      data_raw$diagnostic,
      data_raw$remedial
    )

  list(
    diagnostic = data_raw$diagnostic,
    remedial = data_raw$remedial,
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

validate_student_id <- function(master) {
  list(
    missing_nis = sum(is.na(master$nis)),
    duplicate_id = sum(duplicated(
      master |>
        dplyr::select(
          school,
          class,
          topic,
          nis
        )
    ))
  )
}
