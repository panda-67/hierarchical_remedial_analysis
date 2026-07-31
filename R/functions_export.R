############################################################
# FUNCTIONS : EXPORT RESULTS
############################################################

# Export Excel -------------------------------------------------------------

export_excel <- function(data, path) {
  writexl::write_xlsx(
    data,
    path
  )
}

# Save Model ---------------------------------------------------------------

save_model <- function(model, path) {
  saveRDS(
    model,
    path
  )
}
#-----------------------------------------------------------
# Export RDS
#-----------------------------------------------------------

export_rds <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  saveRDS(
    object,
    path
  )
}

# Export CSV ---------------------------------------------------------------

export_csv <- function(data, path) {
  readr::write_csv(
    data,
    path
  )
}

# Save Figure --------------------------------------------------------------

save_figure <- function(filename, width = 8, height = 6) {
  ggplot2::ggsave(
    filename = filename,
    width = width,
    height = height,
    dpi = 300
  )
}

export_dataset <- function(data, name, folder = DIR_INTERIM) {
  export_rds(
    data,
    file.path(folder, paste0(name, ".rds"))
  )

  export_csv(
    data,
    file.path(folder, paste0(name, ".csv"))
  )
}
