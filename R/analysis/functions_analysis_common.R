############################################################
# ANALYSIS : SHARED UTILITIES
############################################################

validate_model_input <- function(data, required_columns, object_name) {
  if (!is.data.frame(data)) {
    stop(object_name, " must be a data frame.", call. = FALSE)
  }

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0L) {
    stop(
      object_name,
      " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop(object_name, " contains no observations.", call. = FALSE)
  }

  invisible(TRUE)
}
