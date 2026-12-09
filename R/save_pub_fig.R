#' Save a figure for publication
#'
#' @description
#' A wrapper around [ggplot2::ggsave()] with defaults chosen for journal
#' submission: 600 dpi, inches, a white background, LZW-compressed TIFF, and a
#' suitable graphics device for each file type. One call can write the same
#' figure in several formats (e.g. a TIFF for the journal and a PDF for
#' yourself).
#'
#' ggsurvfit plots are detected and built with [ggsurvfit::ggsurvfit_build()]
#' before saving, so risk tables line up with the plot. Ordinary ggplot and
#' patchwork objects are saved unchanged.
#'
#' @param plot A ggplot, patchwork, or ggsurvfit object.
#' @param file_stem File name without an extension, e.g.
#'   `"fig_2_km_healing"`. One file is written per entry in `formats`.
#' @param formats One or more of `"tiff"`, `"png"`, `"pdf"`, `"eps"`,
#'   `"svg"`. Case-insensitive. Default `"tiff"`.
#' @param width,height Figure size in `units`. Defaults are 7 x 3.5, a
#'   full-width (double-column) figure in most biomedical journals. For a
#'   Kaplan-Meier plot with a risk table, 7 x 7 usually reads better.
#' @param units One of `"in"`, `"cm"`, `"mm"`. Default `"in"`.
#' @param dpi Resolution for raster formats (TIFF, PNG). Vector formats (PDF,
#'   EPS, SVG) ignore it. Default 600.
#' @param dir Output directory, created if it does not exist. Default
#'   `here::here("figures")`.
#' @param bg Background colour. Default `"white"`; a transparent background
#'   shows up black in some viewers.
#' @param ... Passed on to [ggplot2::ggsave()] and then to the graphics device.
#'
#' @return The paths of the files written, invisibly.
#'
#' @section Devices:
#' * TIFF: [ragg::agg_tiff()] with LZW compression (lossless, smaller files)
#' * PNG: [ragg::agg_png()]
#' * PDF: [grDevices::cairo_pdf()], which embeds fonts and draws Unicode
#'   characters such as the "greater than or equal" sign correctly
#' * EPS: [grDevices::cairo_ps()]
#' * SVG: [svglite::svglite()] (requires the svglite package)
#'
#' @section Caveats:
#' Check the result at 100% zoom before you submit. If the axis text, legend
#' text, or line widths look too small at the final size, adjust the theme
#' (e.g. `theme(text = element_text(size = 10))`) rather than the dimensions.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#'
#' # Full-width TIFF at 600 dpi
#' save_pub_fig(p, "fig_1_scatter")
#'
#' # TIFF for the journal plus a vector PDF
#' save_pub_fig(p, "fig_1_scatter", formats = c("tiff", "pdf"))
#'
#' # Single-column figure
#' save_pub_fig(p, "fig_1_scatter_single", width = 3.5, height = 3.5)
#'
#' # Kaplan-Meier plot with a risk table: square works better
#' p_km <- ggsurvfit::survfit2(survival::Surv(time, status) ~ sex,
#'                             data = ggsurvfit::df_lung) |>
#'   ggsurvfit::ggsurvfit(linewidth = 1) +
#'   ggsurvfit::add_confidence_interval() +
#'   ggsurvfit::add_risktable()
#'
#' save_pub_fig(p_km, "fig_2_km_lung", width = 7, height = 7)
#' }
save_pub_fig <- function(plot,
                         file_stem,
                         formats = "tiff",
                         width = 7,
                         height = 3.5,
                         units = c("in", "cm", "mm"),
                         dpi = 600,
                         dir = here::here("figures"),
                         bg = "white",
                         ...) {

  formats <- match.arg(tolower(formats),
                       c("tiff", "png", "pdf", "eps", "svg"),
                       several.ok = TRUE)
  units <- match.arg(units)

  fs::dir_create(dir)

  # ggsurvfit plots (esp. with risk tables) must be built first so the table
  # is aligned; ordinary ggplot / patchwork objects pass through untouched.
  if (inherits(plot, "ggsurvfit")) {
    rlang::check_installed("ggsurvfit")
    plot <- ggsurvfit::ggsurvfit_build(plot)
  }

  # (fs::path(..., ext = formats) does not recycle over `ext`, so build the
  # file names first)
  paths <- fs::path(dir, paste0(file_stem, ".", formats))

  purrr::walk2(paths, formats, \(path, fmt) {
    ggplot2::ggsave(
      filename = path,
      plot     = plot,
      device   = .pub_fig_device(fmt),
      width    = width,
      height   = height,
      units    = units,
      dpi      = dpi,       # ignored by vector formats
      bg       = bg,
      ...
    )
  })

  invisible(paths)

  # NOTES / possible future additions:
  # - Size presets, e.g. width = "single" (~3.5 in) / "double" (~7 in).
  #   Deferred; not sure it would get used. If added, resolve the character
  #   value to a number before calling ggsave().
}


# Internal: graphics device for each format.
#
# The TIFF wrapper must name `units` and `res` in its arguments. ggsave()
# looks at the device's argument names and only passes units/dpi if they are
# declared; a bare function(...) wrapper gets neither, falls back to ragg's
# default of pixels, and writes a 7 x 3.5 *pixel* image.
.pub_fig_device <- function(fmt) {
  switch(fmt,
    tiff = function(filename, width, height, units = "in", res = 600, ...) {
      ragg::agg_tiff(filename, width = width, height = height,
                     units = units, res = res, compression = "lzw", ...)
    },
    png = ragg::agg_png,
    pdf = grDevices::cairo_pdf,
    eps = grDevices::cairo_ps,
    svg = {
      rlang::check_installed("svglite")
      svglite::svglite
    }
  )
}
