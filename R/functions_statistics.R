############################################################
# FUNCTIONS : DESCRIPTIVE STATISTICS
############################################################

# Summary ------------------------------------------------------------------

summary_statistics <- function(data) {
  skimr::skim(data)
}

# Numeric summary ----------------------------------------------------------

numeric_summary <- function(data) {
  data |>
    dplyr::summarise(
      dplyr::across(
        where(is.numeric),
        list(
          mean = mean,
          sd = sd,
          min = min,
          max = max
        ),
        na.rm = TRUE
      )
    )
}

# Frequency ----------------------------------------------------------------

frequency_table <- function(data, variable) {
  data |>
    dplyr::count({{ variable }})
}
