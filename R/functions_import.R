discover_schools <- function(raw_dir = DIR_RAW) {
  schools <- list.dirs(
    raw_dir,
    recursive = FALSE,
    full.names = TRUE
  )

  tibble::tibble(
    school = basename(schools),
    path = schools
  )
}

discover_classes <- function(school_path) {
  classes <- list.dirs(
    school_path,
    recursive = FALSE,
    full.names = TRUE
  )

  tibble::tibble(
    class = basename(classes),
    path = classes
  )
}

discover_topics <- function(class_path) {
  topics <- list.dirs(
    class_path,
    recursive = FALSE,
    full.names = TRUE
  )

  tibble::tibble(
    topic = basename(topics),
    path = topics
  )
}

discover_files <- function(topic_path) {
  files <- list.files(
    topic_path,
    pattern = "\\.xlsx$",
    full.names = TRUE
  )

  tibble::tibble(
    file = basename(files),
    path = files
  )
}

read_diagnostic <- function(file, school, class, topic) {
  dat <- import_diagnostic(file)

  dat$school <- school
  dat$class <- class
  dat$topic <- topic
  dat$attempt <- "Diagnostic"

  dat
}

read_remedial <- function(file, school, class, topic) {
  dat <- import_remedial(file)

  dat$school <- school
  dat$class <- class
  dat$topic <- topic

  dat
}

import_diagnostic <- function(path, sheet = 1, skip = 4, clean_names = TRUE) {
  data <- readxl::read_excel(
    path = path,
    sheet = sheet,
    skip = skip
  )

  if (clean_names) {
    data <- janitor::clean_names(data)
  }

  data
}

import_remedial <- function(path, sheet = 1, skip = 8, n_soal = 10) {
  data <- readxl::read_excel(
    path = path,
    sheet = sheet,
    skip = skip,
    col_names = FALSE
  )

  col_names <- generate_remedial_names(n_soal)

  if (ncol(data) != length(col_names)) {
    stop(
      "Jumlah kolom tidak sesuai.\n",
      "Expected : ",
      length(col_names),
      "\n",
      "Found    : ",
      ncol(data)
    )
  }

  names(data) <- col_names

  data
}

generate_remedial_names <- function(n_soal = 10) {
  cols <- c(
    "no",
    "nama_siswa",
    "status_remedial",
    "skor",
    "lulus"
  )

  paket_a <- c(
    "jawaban",
    "durasi_soal",
    "durasi_pembahasan",
    "emosi_soal",
    "emosi_pembahasan"
  )

  paket_b <- paket_a

  paket_c <- c(
    "jawaban",
    "durasi_soal",
    "emosi_soal"
  )

  for (i in seq_len(n_soal)) {
    cols <- c(
      cols,
      paste0("soal_", i, "_paket_a_", paket_a),
      paste0("soal_", i, "_paket_b_", paket_b),
      paste0("soal_", i, "_paket_c_", paket_c)
    )
  }

  cols
}

import_topic <- function(topic_path, school, class) {
  files <- discover_files(topic_path)

  diagnostic_file <- files |>
    dplyr::filter(grepl("diagnostik", file, ignore.case = TRUE))

  remedial_file <- files |>
    dplyr::filter(grepl("remedial", file, ignore.case = TRUE))

  diagnostic <- read_diagnostic(
    diagnostic_file$path,
    school,
    class,
    basename(topic_path)
  )

  remedial <- read_remedial(
    remedial_file$path,
    school,
    class,
    basename(topic_path)
  )

  list(
    diagnostic = diagnostic,
    remedial = remedial
  )
}

import_class <- function(class_path, school) {
  topics <- discover_topics(class_path)

  purrr::map(
    topics$path,
    \(tp) {
      import_topic(
        tp,
        school,
        basename(class_path)
      )
    }
  )
}

import_school <- function(school_path) {
  classes <- discover_classes(school_path)

  purrr::map(
    classes$path,
    \(cl) {
      import_class(
        cl,
        basename(school_path)
      )
    }
  )
}

import_all <- function(raw_dir = DIR_RAW) {
  schools <- discover_schools(raw_dir)

  diagnostic_master <- list()
  remedial_master <- list()
  inventory <- list()

  diag_id <- 1
  rem_id <- 1
  inv_id <- 1

  for (i in seq_len(nrow(schools))) {
    school_name <- schools$school[i]
    school_path <- schools$path[i]

    classes <- discover_classes(school_path)

    for (j in seq_len(nrow(classes))) {
      class_name <- classes$class[j]
      class_path <- classes$path[j]

      topics <- discover_topics(class_path)

      for (k in seq_len(nrow(topics))) {
        topic_name <- topics$topic[k]
        topic_path <- topics$path[k]

        files <- discover_files(topic_path)

        diagnostic_file <- files$path[
          grepl("diagnostik", files$file, ignore.case = TRUE)
        ]

        remedial_file <- files$path[
          grepl("remedial", files$file, ignore.case = TRUE)
        ]

        ############################################################
        ## Inventory
        ############################################################

        inventory[[inv_id]] <- data.frame(
          school = school_name,
          class = class_name,
          topic = topic_name,
          diagnostic_file = ifelse(
            length(diagnostic_file) == 0,
            NA,
            basename(diagnostic_file)
          ),
          remedial_file = ifelse(
            length(remedial_file) == 0,
            NA,
            basename(remedial_file)
          ),
          stringsAsFactors = FALSE
        )

        inv_id <- inv_id + 1

        ############################################################
        ## Diagnostic
        ############################################################

        if (length(diagnostic_file) == 1) {
          dat <- import_diagnostic(diagnostic_file)

          dat$school <- school_name
          dat$class <- class_name
          dat$topic <- topic_name

          diagnostic_master[[diag_id]] <- dat

          diag_id <- diag_id + 1
        }

        ############################################################
        ## Remedial
        ############################################################

        if (length(remedial_file) == 1) {
          dat <- import_remedial(remedial_file)

          dat$school <- school_name
          dat$class <- class_name
          dat$topic <- topic_name

          remedial_master[[rem_id]] <- dat

          rem_id <- rem_id + 1
        }
      }
    }
  }

  diagnostic_master <- dplyr::bind_rows(diagnostic_master)
  remedial_master <- dplyr::bind_rows(remedial_master)
  inventory <- dplyr::bind_rows(inventory)

  list(
    diagnostic = diagnostic_master,
    remedial = remedial_master,
    inventory = inventory
  )
}
