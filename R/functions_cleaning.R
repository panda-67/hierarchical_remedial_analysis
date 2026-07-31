############################################################
# FUNCTIONS : DATA CLEANING
############################################################

# Remove duplicate ---------------------------------------------------------

remove_duplicates <- function(data) {
  data |>
    dplyr::distinct()
}

# Convert character to factor ----------------------------------------------

convert_factor <- function(data, vars) {
  data |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(vars),
        as.factor
      )
    )
}

# Missing value summary ----------------------------------------------------

missing_summary <- function(data) {
  naniar::miss_var_summary(data)
}

# Basic cleaning -----------------------------------------------------------

clean_dataset <- function(data) {
  data |>
    remove_duplicates()
}
