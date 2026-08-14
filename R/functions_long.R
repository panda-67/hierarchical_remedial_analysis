get_item_columns <- function(data) {
  grep(
    "^soal_",
    names(data),
    value = TRUE
  )
}

pivot_remedial_long <- function(master) {
  item_cols <- get_item_columns(master)

  master |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(item_cols),
      names_to = "variable",
      values_to = "value"
    )
}

separate_variable <- function(data) {
  data |>
    tidyr::extract(
      variable,
      into = c(
        "item",
        "package",
        "measure"
      ),
      regex = "^soal_(\\d+)_paket_([abc])_(.*)$"
    ) |>
    dplyr::mutate(
      item = as.integer(item),
      package = toupper(package)
    )
}

pivot_analysis_ready <- function(data) {
  data |>
    tidyr::pivot_wider(
      id_cols = c(
        school,
        class,
        topic,
        nis,
        nama_siswa_diag,
        item,
        package
      ),
      names_from = measure,
      values_from = value,
      values_fn = dplyr::first
    )
}

parse_answer <- function(data) {
  data |>
    dplyr::mutate(
      answer = stringr::str_extract(
        jawaban,
        "^[A-D]"
      ),
      correct = dplyr::case_when(
        stringr::str_detect(
          jawaban,
          "✓|Benar"
        ) ~ 1L,
        stringr::str_detect(
          jawaban,
          "✗|Salah"
        ) ~ 0L,
        TRUE ~ NA_integer_
      )
    ) |>
    dplyr::select(
      -jawaban
    )
}

convert_duration <- function(data) {
  to_seconds <- function(x) {
    ifelse(
      is.na(x) | x == "-",
      NA,
      sapply(
        strsplit(x, ":"),
        function(z) {
          if (length(z) == 2) {
            as.numeric(z[1]) * 60 + as.numeric(z[2])
          } else {
            NA
          }
        }
      )
    )
  }

  data <- data |>
    dplyr::mutate(
      durasi_soal = to_seconds(durasi_soal),
      durasi_pembahasan = to_seconds(durasi_pembahasan)
    )

  data |>
    dplyr::mutate(
      durasi_soal_z = as.numeric(scale(durasi_soal)),
      durasi_pembahasan_z = as.numeric(scale(durasi_pembahasan))
    )
}

clean_emotion <- function(data) {
  data |>
    dplyr::mutate(
      emosi_soal = dplyr::na_if(
        emosi_soal,
        "-"
      ),
      emosi_pembahasan = dplyr::na_if(
        emosi_pembahasan,
        "-"
      )
    )
}

############################################################
# REMEDIAL -> LONG
############################################################
make_remedial_long <- function(
  data,
  attempt = "Remedial1",
  attempt_order = 1L
) {
  data |>
    pivot_remedial_long() |>
    separate_variable() |>
    pivot_analysis_ready() |>
    parse_answer() |>
    convert_duration() |>
    clean_emotion() |>
    dplyr::rename(
      nama_siswa = nama_siswa_diag
    ) |>
    dplyr::relocate(
      school,
      class,
      topic,
      nis,
      nama_siswa,
      item,
      package,
      answer,
      correct,
      durasi_soal,
      durasi_pembahasan,
      emosi_soal,
      emosi_pembahasan
    ) |>
    dplyr::mutate(
      attempt = "Remedial1",
      attempt_order = 1L
    ) |>
    dplyr::relocate(
      attempt,
      attempt_order,
      .after = nama_siswa
    )
}

############################################################
# DIAGNOSTIC -> LONG
############################################################
make_diagnostic_long <- function(diagnostic) {
  item_cols <- grep("^q[0-9]+$", names(diagnostic), value = TRUE)

  diagnostic |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(item_cols),
      names_to = "item",
      values_to = "response"
    ) |>
    dplyr::mutate(
      item = readr::parse_number(item),
      answer = stringr::str_extract(response, "[A-D]"),
      correct = dplyr::case_when(
        stringr::str_detect(response, "✓") ~ 1L,
        stringr::str_detect(response, "✗") ~ 0L,
        stringr::str_detect(
          stringr::str_to_lower(response),
          "benar"
        ) ~ 1L,
        stringr::str_detect(
          stringr::str_to_lower(response),
          "salah"
        ) ~ 0L,
        TRUE ~ NA_integer_
      ),
      package = NA_character_,
      attempt = "Diagnostic",
      attempt_order = 0L,
      durasi_soal = NA_real_,
      durasi_pembahasan = NA_real_,
      emosi_soal = NA_character_,
      emosi_pembahasan = NA_character_
    ) |>
    dplyr::select(
      school,
      class,
      topic,
      nis,
      nama_siswa,
      attempt,
      attempt_order,
      item,
      package,
      answer,
      correct,
      durasi_soal,
      durasi_pembahasan,
      emosi_soal,
      emosi_pembahasan,
      skor,
      status_remedial
    )
}

############################################################
# BUILD ANALYSIS DATASET
############################################################
make_analysis_dataset <- function(data) {
  diagnostic_long <- make_diagnostic_long(data$diagnostic)

  remedial_long <- make_remedial_long(data$master)

  dplyr::bind_rows(
    diagnostic_long,
    remedial_long
  ) |>
    dplyr::mutate(
      school = factor(school),
      class = factor(class),
      topic = factor(topic),
      nis = factor(nis),
      attempt = factor(
        attempt,
        levels = c(
          "Diagnostic",
          "Remedial1"
        ),
      ),
      package = factor(
        package,
        levels = c("A", "B", "C")
      ),
      item = factor(item),
      correct = as.integer(correct),
      # skor = as.numeric(skor),
      status_remedial = factor(status_remedial)
    ) |>
    dplyr::arrange(
      school,
      class,
      topic,
      nis,
      attempt,
      item,
      package
    )
}
