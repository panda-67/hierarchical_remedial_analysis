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
    x <- as.character(x)

    vapply(
      x,
      function(z) {
        if (
          is.na(z) ||
            z == "-" ||
            z == ""
        ) {
          return(NA_real_)
        }

        parts <- strsplit(z, ":", fixed = TRUE)[[1]]

        if (length(parts) != 2) {
          return(NA_real_)
        }

        as.numeric(parts[1]) * 60 + as.numeric(parts[2])
      },
      numeric(1)
    )
  }

  data |>
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(c(
          "durasi_soal",
          "durasi_pembahasan",
          "durasi_diagnostic"
        )),
        to_seconds
      )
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

standardize_analysis_variables <- function(data) {
  data |>
    dplyr::mutate(
      skor_diag_z = as.numeric(
        scale(skor_diag)
      ),
      durasi_diag_z = as.numeric(
        scale(durasi_diag)
      ),
      durasi_soal_z = as.numeric(
        scale(durasi_soal)
      ),
      durasi_pembahasan_z = as.numeric(
        scale(durasi_pembahasan)
      )
    )
}

attach_diagnostic_predictors <- function(
  analysis_data,
  diagnostic_student
) {
  analysis_data |>
    dplyr::left_join(
      diagnostic_student,
      by = c(
        "school",
        "class",
        "topic",
        "nis"
      )
    )
}

remove_empty_remedial_records <- function(data) {
  answer_cols <- grep(
    "^soal_.*_jawaban$",
    names(data),
    value = TRUE
  )

  data |>
    dplyr::filter(
      dplyr::if_any(
        dplyr::all_of(answer_cols),
        ~ !is.na(.x) & .x != "-"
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
  data <- remove_empty_remedial_records(data)
  # skor remedial pada level siswa
  remedial_score <- data |>
    dplyr::distinct(
      nis,
      skor_rem
    ) |>
    dplyr::mutate(
      skor_rem = readr::parse_number(
        dplyr::na_if(
          as.character(skor_rem),
          "-"
        )
      )
    )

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
    dplyr::left_join(
      remedial_score,
      by = "nis"
    ) |>
    dplyr::relocate(
      school,
      class,
      topic,
      nis,
      nama_siswa,
      skor_rem,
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
      attempt = attempt,
      attempt_order = attempt_order
    ) |>
    dplyr::relocate(
      attempt,
      attempt_order,
      .after = nama_siswa
    )
}

############################################################
## DIAGNOSTIC -> LONG
############################################################

make_diagnostic_long <- function(
  diagnostic,
  duration_col = "durasi_pengerjaan"
) {
  item_cols <-
    grep(
      "^q[0-9]+$",
      names(diagnostic),
      value = TRUE
    )

  diagnostic |>
    dplyr::mutate(
      durasi_diagnostic = .data[[duration_col]]
    ) |>
    convert_duration() |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(item_cols),
      names_to = "item",
      values_to = "response"
    ) |>
    dplyr::mutate(
      skor = as.numeric(na_if(trimws(as.character(skor)), "-")),
      durasi_diagnostic = as.numeric(na_if(
        trimws(as.character(durasi_diagnostic)),
        "-"
      )),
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
      durasi_diagnostic,
      status_remedial
    )
}

make_diagnostic_student <- function(diagnostic_long) {
  diagnostic_long |>
    dplyr::group_by(
      school,
      class,
      topic,
      nis
    ) |>
    dplyr::summarise(
      skor_diag = dplyr::first(
        skor[!is.na(skor)]
      ),
      durasi_diag = dplyr::first(
        durasi_diagnostic[
          !is.na(durasi_diagnostic)
        ]
      ),
      n_item_diag = sum(
        !is.na(correct)
      ),
      prop_correct_diag = mean(
        correct,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
}

############################################################
# BUILD ANALYSIS DATASET
############################################################

make_analysis_dataset <- function(
  data,
  diagnostic_duration_col = "durasi_pengerjaan"
) {
  # -----------------------------
  # Diagnostic item-level
  # -----------------------------

  diagnostic_long <-
    make_diagnostic_long(
      diagnostic = data$diagnostic,
      duration_col = diagnostic_duration_col
    )

  # -----------------------------
  # Diagnostic student-level
  # -----------------------------

  diagnostic_student <-
    make_diagnostic_student(
      diagnostic_long
    )

  # -----------------------------
  # Remedial item-level
  # -----------------------------

  remedial_long <-
    make_remedial_long(
      data$master,
      attempt = "Remedial1",
      attempt_order = 1L
    )

  # -----------------------------
  # Gabungkan
  # -----------------------------

  analysis_data <-
    dplyr::bind_rows(
      diagnostic_long,
      remedial_long
    ) |>
    dplyr::left_join(
      diagnostic_student,
      by = c("school", "class", "topic", "nis")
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
        )
      ),
      package = factor(
        package,
        levels = c("A", "B", "C")
      ),
      item = factor(item),
      correct = as.integer(correct),
      status_remedial = factor(status_remedial)
    ) |>
    standardize_analysis_variables() |>
    dplyr::arrange(
      school,
      class,
      topic,
      nis,
      attempt_order,
      item,
      package
    )

  analysis_data
}
