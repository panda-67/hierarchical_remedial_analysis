############################################################
# FUNCTIONS: DATA AND MODEL EXPORT
############################################################

# DIRECTORY MANAGEMENT --------------------------------------

ensure_output_directory <- function(directory) {
  if (
    length(directory) != 1L ||
      is.na(directory) ||
      !nzchar(trimws(directory))
  ) {
    stop(
      "Output directory must be a non-empty character value.",
      call. = FALSE
    )
  }

  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(directory)) {
    stop(
      "Failed to create output directory: ",
      directory,
      call. = FALSE
    )
  }

  invisible(directory)
}


ensure_output_parent <- function(path) {
  if (
    length(path) != 1L ||
      is.na(path) ||
      !nzchar(trimws(path))
  ) {
    stop(
      "Output path must be a non-empty character value.",
      call. = FALSE
    )
  }

  ensure_output_directory(dirname(path))

  invisible(path)
}


# EXPORT EXCEL ----------------------------------------------

export_excel <- function(data, path) {
  if (!is.data.frame(data)) {
    stop(
      "Excel export requires a data frame.",
      call. = FALSE
    )
  }

  ensure_output_parent(path)

  writexl::write_xlsx(
    data,
    path
  )

  invisible(path)
}


# EXPORT RDS -------------------------------------------------

export_rds <- function(object, path) {
  ensure_output_parent(path)

  saveRDS(
    object,
    path
  )

  invisible(path)
}


# EXPORT CSV -------------------------------------------------

export_csv <- function(data, path) {
  if (!is.data.frame(data)) {
    stop(
      "CSV export requires a data frame.",
      call. = FALSE
    )
  }

  ensure_output_parent(path)

  readr::write_csv(
    data,
    path
  )

  invisible(path)
}


# SAVE MODEL -------------------------------------------------

save_model <- function(model, path) {
  export_rds(
    object = model,
    path = path
  )
}


# EXPORT DATASET --------------------------------------------

export_dataset <- function(
  data,
  name,
  folder = DIR_PROCESSED
) {
  if (!is.data.frame(data)) {
    stop(
      "Dataset export requires a data frame.",
      call. = FALSE
    )
  }

  if (
    length(name) != 1L ||
      is.na(name) ||
      !nzchar(trimws(name)) ||
      name %in% c(".", "..") ||
      grepl("[/\\\\]", name)
  ) {
    stop(
      "Dataset name must be a valid filename without directory separators.",
      call. = FALSE
    )
  }

  ensure_output_directory(folder)

  rds_path <- file.path(
    folder,
    paste0(name, ".rds")
  )

  csv_path <- file.path(
    folder,
    paste0(name, ".csv")
  )

  export_rds(
    object = data,
    path = rds_path
  )

  export_csv(
    data = data,
    path = csv_path
  )

  invisible(
    list(
      rds = rds_path,
      csv = csv_path
    )
  )
}
