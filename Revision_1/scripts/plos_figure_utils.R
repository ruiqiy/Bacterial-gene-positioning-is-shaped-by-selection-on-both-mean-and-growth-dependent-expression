# Shared PLOS Genetics figure styling and editable-PDF export helpers.
#
# The R pipeline deliberately writes only editable PDFs at final physical size.
# Submission TIFFs are exported later from the edited PDFs in Adobe Illustrator.

PLOS_MIN_WIDTH_IN <- 2.63
PLOS_MAX_WIDTH_IN <- 7.50
PLOS_MAX_HEIGHT_IN <- 8.75
PLOS_COLUMN_WIDTH_IN <- 5.20

PLOS_MAX_FILE_MB <- 10

# Arial is installed in C:/Windows/Fonts and resolved by R's systemfonts/Cairo.
PLOS_FONT_FAMILY <- "Arial"
PLOS_BASE_SIZE_PT <- 9
PLOS_MIN_TEXT_PT <- 8
PLOS_MAX_TEXT_PT <- 12

# ggplot2 text geoms use millimetres, whereas theme text uses points.
plos_pt_to_mm <- function(points) points * 25.4 / 72.27
PLOS_GEOM_TEXT_8 <- plos_pt_to_mm(8)
PLOS_GEOM_TEXT_9 <- plos_pt_to_mm(9)
PLOS_GEOM_TEXT_10 <- plos_pt_to_mm(10)
PLOS_GEOM_TEXT_12 <- plos_pt_to_mm(12)

theme_plos <- function(base_size = PLOS_BASE_SIZE_PT) {
  if (!is.numeric(base_size) || length(base_size) != 1L ||
      base_size < PLOS_MIN_TEXT_PT || base_size > PLOS_MAX_TEXT_PT) {
    stop("PLOS base_size must be a single value between 8 and 12 pt.")
  }

  ggplot2::theme_classic(
    base_size = base_size,
    base_family = PLOS_FONT_FAMILY
  ) +
    ggplot2::theme(
      text = ggplot2::element_text(
        family = PLOS_FONT_FAMILY,
        size = base_size,
        colour = "black"
      ),
      axis.text = ggplot2::element_text(size = 8, colour = "black"),
      axis.title = ggplot2::element_text(size = 9, face = "plain"),
      strip.background = ggplot2::element_rect(
        fill = "grey95", colour = "grey70", linewidth = 0.3
      ),
      strip.text = ggplot2::element_text(size = 8, face = "bold"),
      legend.text = ggplot2::element_text(size = 8),
      legend.title = ggplot2::element_text(size = 9),
      plot.title = ggplot2::element_text(size = 10, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 8),
      plot.caption = ggplot2::element_text(size = 8, hjust = 0),
      plot.tag = ggplot2::element_text(size = 12, face = "bold"),
      panel.spacing = grid::unit(4, "pt"),
      plot.margin = ggplot2::margin(2, 2, 2, 2, unit = "pt")
    )
}

# Larger type for dense full-page figures requested at final manuscript size.
# Every explicit size remains within PLOS Genetics' permitted 8-12 pt range.
theme_plos_large <- function() {
  theme_plos(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(
        family = PLOS_FONT_FAMILY, size = 11, colour = "black"
      ),
      axis.text = ggplot2::element_text(size = 10, colour = "black"),
      axis.title = ggplot2::element_text(size = 11, face = "plain"),
      strip.text = ggplot2::element_text(size = 10, face = "bold"),
      legend.text = ggplot2::element_text(size = 10),
      legend.title = ggplot2::element_text(size = 11),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 10),
      plot.caption = ggplot2::element_text(size = 10, hjust = 0),
      plot.tag = ggplot2::element_text(size = 12, face = "bold")
    )
}

validate_plos_dimensions <- function(width, height) {
  if (!is.numeric(width) || length(width) != 1L ||
      width < PLOS_MIN_WIDTH_IN || width > PLOS_MAX_WIDTH_IN) {
    stop(
      "PLOS figure width must be between ", PLOS_MIN_WIDTH_IN,
      " and ", PLOS_MAX_WIDTH_IN, " inches."
    )
  }
  if (!is.numeric(height) || length(height) != 1L ||
      height <= 0 || height > PLOS_MAX_HEIGHT_IN) {
    stop(
      "PLOS figure height must be greater than 0 and no more than ",
      PLOS_MAX_HEIGHT_IN, " inches."
    )
  }
  invisible(TRUE)
}

plos_file_size_mb <- function(path) {
  unname(file.info(path)$size) / 1024^2
}

check_plos_file_size <- function(path, strict = FALSE) {
  size_mb <- plos_file_size_mb(path)
  if (is.finite(size_mb) && size_mb >= PLOS_MAX_FILE_MB) {
    msg <- sprintf(
      "%s is %.2f MB; PLOS main figures must be below 10 MB and SI files are recommended below 10 MB.",
      basename(path), size_mb
    )
    if (strict) stop(msg) else warning(msg, call. = FALSE)
  }
  invisible(size_mb)
}

render_plot_to_device <- function(open_device, plot) {
  open_device()
  tryCatch(
    print(plot),
    finally = grDevices::dev.off()
  )
  invisible(NULL)
}

save_plos_figure <- function(
    plot,
    pdf_path,
    width,
    height) {
  validate_plos_dimensions(width, height)
  dir.create(dirname(pdf_path), recursive = TRUE, showWarnings = FALSE)

  render_plot_to_device(
    function() grDevices::cairo_pdf(
      filename = pdf_path,
      width = width,
      height = height,
      family = PLOS_FONT_FAMILY,
      bg = "white",
      onefile = TRUE
    ),
    plot
  )
  check_plos_file_size(pdf_path, strict = FALSE)

  message("Editable PDF: ", pdf_path)
  invisible(pdf_path)
}

open_plos_multipage_pdf <- function(path, width, height) {
  validate_plos_dimensions(width, height)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::cairo_pdf(
    filename = path,
    width = width,
    height = height,
    family = PLOS_FONT_FAMILY,
    bg = "white",
    onefile = TRUE
  )
  invisible(path)
}
