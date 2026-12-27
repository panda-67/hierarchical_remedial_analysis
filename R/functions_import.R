############################################################
# DATA DISCOVERY AND IMPORT FUNCTIONS
# File : functions_import.R
############################################################

# ==========================================================
# FILE DISCOVERY
# ==========================================================

discover_files <- function(raw_dir = DATA_DISCOVERY_ROOT) {
  if (!dir.exists(raw_dir)) {
    stop(
      "Direktori data tidak ditemukan: ",
      raw_dir
    )
  }

  files <- list.files(
    path = raw_dir,
    pattern = EXCEL_FILE_PATTERN,
    recursive = RECURSIVE_DISCOVERY,
    full.names = TRUE,
    ignore.case = TRUE,
    include.dirs = FALSE
  )

  # Exclude temporary Excel files.
  files <- files[
    !grepl(
      EXCEL_TEMP_PATTERN,
      basename(files),
      ignore.case = TRUE
    )
  ]

  tibble::tibble(
    file_name = basename(files),
    path = files
  )
}


# ==========================================================
# PATH COMPONENT EXTRACTION
# ==========================================================

get_path_components <- function(path, raw_dir) {
  root_path <- normalizePath(
    raw_dir,
    winslash = "/",
    mustWork = TRUE
  )

  file_path <- normalizePath(
    path,
    winslash = "/",
    mustWork = TRUE
  )

  prefix <- paste0(root_path, "/")

  if (!startsWith(file_path, prefix)) {
    stop(
      "File berada di luar direktori data: ",
      file_path
    )
  }

  relative_path <- substring(
    file_path,
    nchar(prefix) + 1L
  )

  components <- strsplit(
    relative_path,
    "/",
    fixed = TRUE
  )[[1]]

  list(
    directories = head(components, -1L),
    file_name = tail(components, 1L),
    relative_path = relative_path
  )
}


# ==========================================================
# TOPIC EXTRACTION
# ==========================================================

extract_topic <- function(path) {
  path_lower <- tolower(path)

  if (grepl(TOPIC_PATTERN, path_lower, perl = TRUE)) {
    return(ANALYSIS_TOPIC)
  }

  # Recognize known non-target topic.
  if (grepl("pecahan", path_lower)) {
    return("Pecahan")
  }

  NA_character_
}


# ==========================================================
# ATTEMPT CLASSIFICATION
# ==========================================================

classify_attempt <- function(file_name) {
  is_remedial_primary <- grepl(
    "^remedial([ _-]|$)",
    file_name,
    ignore.case = TRUE,
    perl = TRUE
  )

  is_diagnostic <- grepl(
    DIAGNOSTIC_FILE_PATTERN,
    file_name,
    ignore.case = TRUE,
    perl = TRUE
  )

  is_remedial <- grepl(
    REMEDIAL_FILE_PATTERN,
    file_name,
    ignore.case = TRUE,
    perl = TRUE
  )

  # A filename beginning with Remedial is classified as Remedial.
  if (is_remedial_primary) {
    return("Remedial")
  }

  # Other files containing both terms remain ambiguous.
  if (is_diagnostic && is_remedial) {
    return(NA_character_)
  }

  if (is_diagnostic) {
    return("Diagnostic")
  }

  if (is_remedial) {
    return("Remedial")
  }

  NA_character_
}


# ==========================================================
# SOURCE METADATA EXTRACTION
# ==========================================================

extract_source_metadata <- function(directories) {
  if (length(directories) == 0L) {
    return(
      list(
        source_type = NA_character_,
        source_name = NA_character_,
        school = NA_character_,
        analysis_group = NA_character_
      )
    )
  }

  source_name <- directories[[1]]

  is_pilot <- grepl(
    "uji[ _-]?coba|ujicoba|pilot",
    source_name,
    ignore.case = TRUE
  )

  source_type <- if (is_pilot) {
    "pilot"
  } else {
    "school"
  }

  # A pilot activity name is not automatically a school name.
  school <- if (source_type == "school") {
    source_name
  } else {
    NA_character_
  }

  # Remove source directory and topic directories.
  nested_directories <- if (length(directories) > 1L) {
    directories[-1L]
  } else {
    character()
  }

  nested_directories <- nested_directories[
    !grepl(
      TOPIC_PATTERN,
      nested_directories,
      ignore.case = TRUE,
      perl = TRUE
    )
  ]

  # Keep the first available nested directory as group identity.
  analysis_group <- if (length(nested_directories) > 0L) {
    nested_directories[[1]]
  } else {
    NA_character_
  }

  list(
    source_type = source_type,
    source_name = source_name,
    school = school,
    analysis_group = analysis_group
  )
}


# ==========================================================
# FILE METADATA EXTRACTION
# ==========================================================

extract_file_metadata <- function(
  path,
  raw_dir = DATA_DISCOVERY_ROOT
) {
  components <- get_path_components(
    path = path,
    raw_dir = raw_dir
  )

  source <- extract_source_metadata(
    components$directories
  )

  topic <- extract_topic(
    components$relative_path
  )

  attempt <- classify_attempt(
    components$file_name
  )

  list(
    file_name = components$file_name,
    path = path,
    relative_path = components$relative_path,
    source_type = source$source_type,
    source_name = source$source_name,
    school = source$school,
    analysis_group = source$analysis_group,
    topic = topic,
    attempt = attempt
  )
}


# ==========================================================
# FILE CLASSIFICATION STATUS
# ==========================================================

classify_file_status <- function(
  source_type,
  topic,
  attempt,
  file_name = NULL
) {
  if (is.na(source_type)) {
    return("UNKNOWN_SOURCE")
  }

  if (is.na(topic)) {
    return("UNKNOWN_TOPIC")
  }

  if (topic != ANALYSIS_TOPIC) {
    return("EXCLUDED_TOPIC")
  }

  if (is.na(attempt)) {
    return("UNKNOWN_ATTEMPT")
  }

  if (!attempt %in% ATTEMPT_LEVELS) {
    return("INVALID_ATTEMPT")
  }

  "READY"
}


# ==========================================================
# INVENTORY CONSTRUCTION
# ==========================================================

build_file_inventory <- function(
  raw_dir = DATA_DISCOVERY_ROOT
) {
  files <- discover_files(raw_dir)

  if (nrow(files) == 0L) {
    warning(
      "Tidak ditemukan file XLSX di: ",
      raw_dir
    )

    return(
      tibble::tibble(
        file_name = character(),
        path = character(),
        relative_path = character(),
        source_type = character(),
        source_name = character(),
        school = character(),
        analysis_group = character(),
        topic = character(),
        attempt = character(),
        classification_status = character()
      )
    )
  }

  metadata <- purrr::map(
    files$path,
    extract_file_metadata,
    raw_dir = raw_dir
  )

  inventory <- dplyr::bind_rows(metadata)

  inventory <- inventory |>
    dplyr::mutate(
      classification_status = purrr::pmap_chr(
        list(
          source_type,
          topic,
          attempt,
          file_name
        ),
        classify_file_status
      )
    ) |>
    dplyr::arrange(
      source_type,
      source_name,
      analysis_group,
      topic,
      attempt,
      file_name
    )

  inventory
}


# ==========================================================
# INVENTORY SUMMARY
# ==========================================================

summarize_file_inventory <- function(inventory) {
  inventory |>
    dplyr::count(
      classification_status,
      name = "n_files"
    ) |>
    dplyr::arrange(
      classification_status
    )
}


# ==========================================================
# INVENTORY COMPLETENESS CHECK
# ==========================================================

check_inventory_completeness <- function(inventory) {
  required_columns <- c(
    "source_type",
    "source_name",
    "school",
    "analysis_group",
    "topic",
    "attempt",
    "classification_status"
  )

  missing_columns <- setdiff(
    required_columns,
    names(inventory)
  )

  if (length(missing_columns) > 0L) {
    stop(
      "Kolom inventory tidak lengkap: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  ready_files <- inventory |>
    dplyr::filter(
      classification_status == "READY"
    )

  if (nrow(ready_files) == 0L) {
    warning(
      "Tidak ada file READY untuk diperiksa."
    )

    return(
      tibble::tibble(
        source_type = character(),
        source_name = character(),
        school = character(),
        analysis_group = character(),
        topic = character(),
        n_diagnostic = integer(),
        n_remedial = integer(),
        inventory_status = character()
      )
    )
  }

  completeness <- ready_files |>
    dplyr::group_by(
      source_type,
      source_name,
      school,
      analysis_group,
      topic
    ) |>
    dplyr::summarise(
      n_diagnostic = sum(
        attempt == "Diagnostic",
        na.rm = TRUE
      ),
      n_remedial = sum(
        attempt == "Remedial",
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      inventory_status = dplyr::case_when(
        n_diagnostic > 1L | n_remedial > 1L ~
          "DUPLICATE_ATTEMPT",

        n_diagnostic == 1L & n_remedial == 1L ~
          "COMPLETE",

        n_diagnostic > 0L & n_remedial == 0L ~
          "MISSING_REMEDIAL",

        n_diagnostic == 0L & n_remedial > 0L ~
          "MISSING_DIAGNOSTIC",

        TRUE ~ "MISSING_BOTH"
      )
    ) |>
    dplyr::arrange(
      inventory_status,
      source_type,
      source_name,
      analysis_group
    )

  completeness
}


# ==========================================================
# INVENTORY VALIDATION SUMMARY
# ==========================================================

print_inventory_report <- function(inventory) {
  cat("\n")
  cat("==================================================\n")
  cat("FILE INVENTORY REPORT\n")
  cat("==================================================\n")

  cat("\nFile classification:\n")

  print(
    summarize_file_inventory(inventory)
  )

  cat("\nDiagnostic-Remedial completeness:\n")

  completeness <- check_inventory_completeness(
    inventory
  )

  print(
    completeness,
    n = Inf
  )

  invisible(completeness)
}


# ==========================================================
# SAVE INVENTORY
# ==========================================================

save_file_inventory <- function(
  inventory,
  output_path = INVENTORY_RDS
) {
  output_dir <- dirname(output_path)

  if (!dir.exists(output_dir)) {
    dir.create(
      output_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  saveRDS(
    inventory,
    output_path
  )

  message(
    "Inventory saved: ",
    output_path
  )

  invisible(output_path)
}


# ==========================================================
# DIAGNOSTIC IMPORT
# ==========================================================

import_diagnostic <- function(
  path,
  sheet = DIAGNOSTIC_SHEET,
  skip = DIAGNOSTIC_SKIP,
  clean_names = DIAGNOSTIC_CLEAN_NAMES
) {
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


# ==========================================================
# REMEDIAL IMPORT
# ==========================================================

import_remedial <- function(
  path,
  sheet = REMEDIAL_SHEET,
  skip = REMEDIAL_SKIP,
  n_soal = REMEDIAL_N_SOAL
) {
  data <- readxl::read_excel(
    path = path,
    sheet = sheet,
    skip = skip,
    col_names = FALSE
  )

  col_names <- generate_remedial_names(
    n_soal
  )

  if (ncol(data) != length(col_names)) {
    stop(
      "Jumlah kolom tidak sesuai.\n",
      "File     : ",
      basename(path),
      "\n",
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


# ==========================================================
# REMEDIAL COLUMN GENERATION
# ==========================================================

generate_remedial_names <- function(
  n_soal = REMEDIAL_N_SOAL
) {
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
      paste0(
        "soal_",
        i,
        "_paket_a_",
        paket_a
      ),
      paste0(
        "soal_",
        i,
        "_paket_b_",
        paket_b
      ),
      paste0(
        "soal_",
        i,
        "_paket_c_",
        paket_c
      )
    )
  }

  cols
}


# ==========================================================
# IMPORT DISPATCHER
# ==========================================================

import_file_by_attempt <- function(
  path,
  attempt
) {
  if (
    length(attempt) != 1L ||
      is.na(attempt) ||
      !attempt %in% ATTEMPT_LEVELS
  ) {
    stop(
      "Attempt tidak valid untuk file: ",
      basename(path)
    )
  }

  if (!file.exists(path)) {
    stop(
      "File tidak ditemukan: ",
      path
    )
  }

  message(
    "Importing [",
    attempt,
    "]: ",
    basename(path)
  )

  imported_data <- switch(
    attempt,

    Diagnostic = import_diagnostic(
      path = path
    ),

    Remedial = import_remedial(
      path = path
    ),

    stop(
      "Importer tidak tersedia untuk attempt: ",
      attempt
    )
  )

  imported_data
}


# ==========================================================
# IMPORT FILES FROM INVENTORY
# ==========================================================

import_inventory_attempt <- function(
  inventory,
  attempt
) {
  if (
    length(attempt) != 1L ||
      is.na(attempt) ||
      !attempt %in% ATTEMPT_LEVELS
  ) {
    stop(
      "Attempt tidak valid: ",
      paste(attempt, collapse = ", ")
    )
  }

  # Explicitly reference the function argument using .env.
  files <- inventory |>
    dplyr::filter(
      .data$classification_status == "READY",
      .data$attempt == .env$attempt
    )

  if (nrow(files) == 0L) {
    warning(
      "Tidak ada file untuk attempt: ",
      attempt
    )

    return(
      tibble::tibble()
    )
  }

  # Additional safeguard: ensure selected files belong
  # exclusively to the requested attempt.
  if (any(files$attempt != attempt)) {
    stop(
      "Kesalahan filter inventory: ditemukan file ",
      "dengan attempt yang tidak sesuai."
    )
  }

  imported_data <- purrr::map(
    seq_len(nrow(files)),
    function(i) {
      file <- files[i, ]

      file_path <- file$path[[1]]

      data <- tryCatch(
        import_file_by_attempt(
          path = file_path,
          attempt = file$attempt[[1]]
        ),
        error = function(e) {
          stop(
            "\nGagal mengimpor file.\n",
            "File    : ",
            file_path,
            "\n",
            "Attempt : ",
            file$attempt[[1]],
            "\n",
            "Penyebab: ",
            conditionMessage(e),
            call. = FALSE
          )
        }
      )

      # Attach source metadata to every imported row.
      data <- data |>
        dplyr::mutate(
          source_type = file$source_type[[1]],
          source_name = file$source_name[[1]],
          school = file$school[[1]],
          analysis_group = file$analysis_group[[1]],
          topic = file$topic[[1]],
          attempt = file$attempt[[1]],
          source_file = file$file_name[[1]],
          source_relative_path = file$relative_path[[1]]
        )

      data
    }
  )

  result <- dplyr::bind_rows(imported_data)

  # Validate the resulting dataset.
  if (
    nrow(result) > 0L &&
      any(result$attempt != attempt)
  ) {
    stop(
      "Hasil import mengandung attempt yang tidak sesuai: ",
      attempt
    )
  }

  result
}


# ==========================================================
# IMPORT ALL ANALYSIS DATA
# ==========================================================

import_inventory_data <- function(inventory) {
  diagnostic_data <- import_inventory_attempt(
    inventory = inventory,
    attempt = "Diagnostic"
  )

  remedial_data <- import_inventory_attempt(
    inventory = inventory,
    attempt = "Remedial"
  )

  # Ensure the two datasets are separated correctly.
  if (any(diagnostic_data$attempt != "Diagnostic")) {
    stop(
      "Diagnostic dataset mengandung data non-Diagnostic."
    )
  }

  if (any(remedial_data$attempt != "Remedial")) {
    stop(
      "Remedial dataset mengandung data non-Remedial."
    )
  }

  # Ensure the two datasets are not accidentally identical.
  if (
    nrow(diagnostic_data) > 0L &&
      nrow(remedial_data) > 0L &&
      identical(diagnostic_data, remedial_data)
  ) {
    stop(
      "Diagnostic dan Remedial dataset identik. ",
      "Periksa kembali proses import."
    )
  }

  list(
    diagnostic = diagnostic_data,
    remedial = remedial_data
  )
}

# ==========================================================
# SAVE IMPORTED DATASETS
# ==========================================================

save_imported_datasets <- function(imported_data) {
  required_objects <- c(
    "diagnostic",
    "remedial"
  )

  missing_objects <- setdiff(
    required_objects,
    names(imported_data)
  )

  if (length(missing_objects) > 0L) {
    stop(
      "Objek hasil impor tidak lengkap: ",
      paste(missing_objects, collapse = ", ")
    )
  }

  output_paths <- c(
    diagnostic = DIAGNOSTIC_RDS,
    remedial = REMEDIAL_RDS
  )

  for (dataset_name in required_objects) {
    output_path <- output_paths[[dataset_name]]

    output_dir <- dirname(output_path)

    if (!dir.exists(output_dir)) {
      dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
      )
    }

    saveRDS(
      imported_data[[dataset_name]],
      output_path
    )

    message(
      dataset_name,
      " data saved: ",
      output_path
    )
  }

  invisible(output_paths)
}
