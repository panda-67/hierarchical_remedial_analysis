############################################################
# FUNCTIONS: COMMON VISUALIZATION
############################################################

# Publication palette -----------------------------------------------------

PUB_COLORS <- c(
  Diagnostic = "#0072B2",
  Remedial = "#D55E00",
  Correct = "#009E73",
  Wrong = "#CC79A7",
  Neutral = "#6C757D",
  Reference = "#6B7280"
)


# Publication theme -------------------------------------------------------

PUB_THEME <- ggplot2::theme_minimal(
  base_size = 12
) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      face = "bold",
      size = 14,
      margin = ggplot2::margin(b = 8)
    ),
    plot.subtitle = ggplot2::element_text(
      size = 11,
      colour = "grey30",
      margin = ggplot2::margin(b = 12)
    ),
    axis.title = ggplot2::element_text(
      face = "bold"
    ),
    axis.text = ggplot2::element_text(
      colour = "grey20"
    ),
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major.x = ggplot2::element_line(
      colour = "grey88",
      linewidth = 0.35
    ),
    panel.grid.major.y = ggplot2::element_line(
      colour = "grey92",
      linewidth = 0.35
    ),
    legend.title = ggplot2::element_text(
      face = "bold"
    ),
    legend.position = "top",
    plot.caption = ggplot2::element_text(
      size = 9,
      colour = "grey35",
      hjust = 0
    )
  )


# Save figure -------------------------------------------------------------

save_figure <- function(
  plot,
  filename,
  output_dir = DIR_FIGURES,
  width = FIGURE_WIDTH,
  height = FIGURE_HEIGHT,
  dpi = FIGURE_DPI,
  formats = c("png", "pdf")
) {
  if (!inherits(plot, "ggplot")) {
    stop("'plot' must be a ggplot object.")
  }

  if (
    length(filename) != 1L ||
      is.na(filename) ||
      !nzchar(trimws(filename))
  ) {
    stop("'filename' must be a non-empty character value.")
  }

  if (
    length(output_dir) != 1L ||
      is.na(output_dir) ||
      !nzchar(trimws(output_dir))
  ) {
    stop("'output_dir' must be a non-empty character value.")
  }

  if (
    length(width) != 1L ||
      !is.finite(width) ||
      width <= 0 ||
      length(height) != 1L ||
      !is.finite(height) ||
      height <= 0
  ) {
    stop("Figure width and height must be positive finite values.")
  }

  if (
    length(dpi) != 1L ||
      !is.finite(dpi) ||
      dpi <= 0
  ) {
    stop("'dpi' must be a positive finite value.")
  }

  allowed_formats <- c("png", "pdf")
  formats <- unique(tolower(formats))

  invalid_formats <- setdiff(
    formats,
    allowed_formats
  )

  if (
    length(formats) == 0L ||
      length(invalid_formats) > 0L
  ) {
    stop(
      "Unsupported figure format(s): ",
      paste(invalid_formats, collapse = ", "),
      ". Allowed formats: png, pdf."
    )
  }

  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(output_dir)) {
    stop(
      "Failed to create figure directory: ",
      output_dir
    )
  }

  stem <- tools::file_path_sans_ext(
    basename(filename)
  )

  if (!nzchar(stem)) {
    stop("Figure filename must have a valid basename.")
  }

  if ("png" %in% formats) {
    ggplot2::ggsave(
      filename = file.path(
        output_dir,
        paste0(stem, ".png")
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      dpi = dpi,
      bg = "white"
    )
  }

  if ("pdf" %in% formats) {
    ggplot2::ggsave(
      filename = file.path(
        output_dir,
        paste0(stem, ".pdf")
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      device = grDevices::cairo_pdf,
      bg = "white"
    )
  }

  invisible(plot)
}


# Save table --------------------------------------------------------------

save_table <- function(
  x,
  filename,
  output_dir = DIR_TABLES,
  digits = 3
) {
  if (
    length(filename) != 1L ||
      is.na(filename) ||
      !nzchar(trimws(filename))
  ) {
    stop("'filename' must be a non-empty character value.")
  }

  if (
    length(output_dir) != 1L ||
      is.na(output_dir) ||
      !nzchar(trimws(output_dir))
  ) {
    stop("'output_dir' must be a non-empty character value.")
  }

  if (
    length(digits) != 1L ||
      !is.finite(digits) ||
      digits < 0
  ) {
    stop("'digits' must be a non-negative finite value.")
  }

  if (
    !is.data.frame(x) &&
      !is.matrix(x)
  ) {
    stop("'x' must be a data frame or matrix.")
  }

  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(output_dir)) {
    stop(
      "Failed to create table directory: ",
      output_dir
    )
  }

  path <- file.path(
    output_dir,
    paste0(
      tools::file_path_sans_ext(
        basename(filename)
      ),
      ".csv"
    )
  )

  x_out <- as.data.frame(x)

  if (is.data.frame(x)) {
    x_out <- x_out |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, digits)
        )
      )
  }

  utils::write.csv(
    x_out,
    path,
    row.names = FALSE,
    na = ""
  )

  invisible(x)
}
