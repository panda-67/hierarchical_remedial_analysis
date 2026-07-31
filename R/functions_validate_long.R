############################################################
# VALIDATION : LONG DATASET
############################################################

#-----------------------------------------------------------
# Number of observations
#-----------------------------------------------------------

validate_rows <- function(data) {
  list(
    n_rows = nrow(data),
    n_students = dplyr::n_distinct(data$nis),
    n_items = dplyr::n_distinct(data$item),
    n_packages = dplyr::n_distinct(data$package)
  )
}

#-----------------------------------------------------------
# Duplicate observations
#-----------------------------------------------------------

validate_duplicate <- function(data) {
  dup <- data |>
    dplyr::count(
      school,
      class,
      topic,
      nis,
      item,
      package
    ) |>
    dplyr::filter(n > 1)

  list(
    duplicate_rows = nrow(dup),
    duplicate_data = dup
  )
}

#-----------------------------------------------------------
# Missing values
#-----------------------------------------------------------

validate_missing <- function(data) {
  tibble::tibble(
    variable = names(data),
    missing = sapply(
      data,
      function(x) sum(is.na(x))
    ),
    percent = round(
      100 * missing / nrow(data),
      2
    )
  )
}

#-----------------------------------------------------------
# Correct values
#-----------------------------------------------------------

validate_correct <- function(data) {
  invalid <- data |>
    dplyr::filter(
      !is.na(correct),
      !correct %in% c(0, 1)
    )

  list(
    invalid_correct = nrow(invalid),
    data = invalid
  )
}

#-----------------------------------------------------------
# Duration
#-----------------------------------------------------------

validate_duration <- function(data) {
  negative_soal <- sum(
    data$durasi_soal < 0,
    na.rm = TRUE
  )

  negative_review <- sum(
    data$durasi_pembahasan < 0,
    na.rm = TRUE
  )

  list(
    negative_durasi_soal = negative_soal,
    negative_durasi_pembahasan = negative_review
  )
}

#-----------------------------------------------------------
# Expected observations
#-----------------------------------------------------------

validate_expected_rows <- function(data) {
  expected <- data |>
    dplyr::count(
      school,
      class,
      topic,
      nis,
      name = "observed"
    ) |>
    dplyr::mutate(
      expected = 30,
      complete = observed == expected
    )

  list(
    incomplete_student = sum(!expected$complete),
    data = expected
  )
}

#-----------------------------------------------------------
# Main Validation
#-----------------------------------------------------------

validate_long_dataset <- function(data) {
  list(
    rows = validate_rows(data),
    duplicate = validate_duplicate(data),
    missing = validate_missing(data),
    correct = validate_correct(data),
    duration = validate_duration(data),
    expected = validate_expected_rows(data)
  )
}

#-----------------------------------------------------------
# Print report
#-----------------------------------------------------------

print_long_validation <- function(report) {
  cat("\n")
  cat("===============================\n")
  cat("LONG DATA VALIDATION REPORT\n")
  cat("===============================\n\n")

  cat("Rows\n")
  print(report$rows)

  cat("\nDuplicate Observations\n")
  print(report$duplicate$duplicate_rows)

  cat("\nInvalid Correct Values\n")
  print(report$correct$invalid_correct)

  cat("\nNegative Duration\n")
  print(report$duration)

  cat("\nIncomplete Student Records\n")
  print(report$expected$incomplete_student)

  cat("\nMissing Values\n")
  print(report$missing)
}
