merge_student_data <- function(diagnostic, remedial) {
  remedial <- attach_student_id(diagnostic, remedial)

  diagnostic |>
    dplyr::left_join(
      remedial,
      by = c(
        "school",
        "class",
        "topic",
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
        stringr::str_to_lower(topic),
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
