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
#' @param scale Shrinks text, points, and lines by this factor while keeping
#'   the file at `width` x `height`. Use it when a figure looks right in the
#'   RStudio plot pane but too heavy at journal size: `scale = 1.5` makes a
#'   7 x 3 file look like the plot drawn at 10.5 x 4.5. Default 1 (no change).
#'   Not the same as `ggsave(scale = )`, which enlarges the file instead.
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
#' With `scale` other than 1, TIFF, PNG, and SVG use the device's own
#' `scaling` argument. `cairo_pdf()` and `cairo_ps()` have no such argument,
#' so PDF and EPS are drawn with [svglite::svglite()] at the scaled size and
#' converted with [rsvg::rsvg_pdf()] / [rsvg::rsvg_eps()] (requires the
#' svglite and rsvg packages). The result is still vector with embedded
#' fonts. rsvg finds fonts through the system, so a font registered only
#' inside R (e.g. with showtext) may be substituted; check the PDF.
#'
#' @section Caveats:
#' Check the result at 100% zoom before you submit, or use [preview_pub_fig()]
#' to see the figure at its real size before saving.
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
#' # Looked good in the plot pane but heavy at 7 x 3? Shrink the contents.
#' save_pub_fig(p, "fig_1_scatter", width = 7, height = 3, scale = 1.5)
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
                         scale = 1,
                         dir = here::here("figures"),
                         bg = "white",
                         ...) {

  formats <- match.arg(tolower(formats),
                       c("tiff", "png", "pdf", "eps", "svg"),
                       several.ok = TRUE)
  units <- match.arg(units)
  .check_scale(scale)

  fs::dir_create(dir)

  plot <- .pub_fig_prepare(plot)

  # (fs::path(..., ext = formats) does not recycle over `ext`, so build the
  # file names first)
  paths <- fs::path(dir, paste0(file_stem, ".", formats))

  purrr::walk2(paths, formats, \(path, fmt) {
    .pub_fig_write(plot, path, fmt,
                   width = width, height = height, units = units,
                   dpi = dpi, scale = scale, bg = bg, ...)
  })

  invisible(paths)

  # NOTES / possible future additions:
  # - Size presets, e.g. width = "single" (~3.5 in) / "double" (~7 in).
  #   Deferred; not sure it would get used. If added, resolve the character
  #   value to a number before calling ggsave().
}


#' Preview a figure at its publication size
#'
#' @description
#' Draws the figure exactly as [save_pub_fig()] would (same size, same
#' `scale`) and shows it in the RStudio Viewer, or the browser outside
#' RStudio, scaled to fill the pane. Proportions (text and points relative to
#' the panels) match the saved file, so you see the journal version instead
#' of the plot pane's version. Pass the same `width`, `height`, and `scale`
#' you will give [save_pub_fig()].
#'
#' @inheritParams save_pub_fig
#' @param dpi Resolution of the preview image. Default 300, sharp enough to
#'   judge small text once the Viewer shrinks it.
#' @param open Where to show the preview. `"viewer"` (default) fills the
#'   RStudio Viewer pane; good for judging proportions while you work.
#'   `"system"` opens the PNG in the system image viewer (Preview on macOS),
#'   where View > Actual Size (Cmd+0) uses the image's dpi to show it at
#'   about its printed size, and you can zoom in on small text.
#'
#' @return The path to the preview PNG, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' preview_pub_fig(combo_fig, width = 7, height = 3, scale = 1.5)
#'
#' # Check at print size in Preview (then Cmd+0)
#' preview_pub_fig(combo_fig, width = 7, height = 3, scale = 1.5,
#'                 open = "system")
#' }
preview_pub_fig <- function(plot,
                            width = 7,
                            height = 3.5,
                            units = c("in", "cm", "mm"),
                            scale = 1,
                            dpi = 300,
                            open = c("viewer", "system"),
                            bg = "white",
                            ...) {
  units <- match.arg(units)
  open <- match.arg(open)
  .check_scale(scale)

  plot <- .pub_fig_prepare(plot)

  # A fresh folder each call so the Viewer never shows a cached image
  dir <- tempfile("pub_fig_preview_")
  fs::dir_create(dir)
  png_path <- fs::path(dir, "preview.png")

  .pub_fig_write(plot, png_path, "png",
                 width = width, height = height, units = units,
                 dpi = dpi, scale = scale, bg = bg, ...)

  if (open == "system") {
    .open_with_system(png_path)
    return(invisible(png_path))
  }

  # Fill the Viewer pane. Text, points and lines keep their proportions to the
  # panel at any display size, and proportions are what the preview is for.
  # (Showing "true size" in CSS inches looked tiny and blurry on Mac screens.)
  html_path <- fs::path(dir, "preview.html")
  writeLines(c(
    "<!DOCTYPE html><html><body style='margin:12px;background:#f2f2f2'>",
    "<img src='preview.png' style='width:100%;height:auto;background:white;box-shadow:0 0 0 1px #ccc'>",
    sprintf("<p style='font:12px sans-serif;color:#666'>%s x %s %s, scale = %s</p>",
            width, height, units, scale),
    "</body></html>"
  ), html_path)

  viewer <- getOption("viewer", utils::browseURL)
  viewer(html_path)

  invisible(png_path)
}


# Internal ---------------------------------------------------------------

# Open a file with the operating system's default application.
.open_with_system <- function(path) {
  sys <- Sys.info()[["sysname"]]
  if (sys == "Darwin") {
    system2("open", shQuote(path))
  } else if (sys == "Windows") {
    shell.exec(path)
  } else {
    system2("xdg-open", shQuote(path), wait = FALSE)
  }
  invisible(path)
}

.check_scale <- function(scale) {
  if (!is.numeric(scale) || length(scale) != 1 || is.na(scale) || scale <= 0) {
    rlang::abort("`scale` must be a single positive number.")
  }
}

# ggsurvfit plots (esp. with risk tables) must be built first so the table
# is aligned; ordinary ggplot / patchwork objects pass through untouched.
.pub_fig_prepare <- function(plot) {
  if (inherits(plot, "ggsurvfit")) {
    rlang::check_installed("ggsurvfit")
    plot <- ggsurvfit::ggsurvfit_build(plot)
  }
  plot
}

# Write one file. With scale == 1 every format uses its usual device.
# Otherwise raster/SVG devices get `scaling = 1/scale`; PDF/EPS go through
# svglite + rsvg because cairo_pdf()/cairo_ps() cannot scale.
.pub_fig_write <- function(plot, path, fmt, width, height, units, dpi,
                           scale, bg, ...) {

  if (scale != 1 && fmt %in% c("pdf", "eps")) {
    rlang::check_installed(c("svglite", "rsvg"),
                           reason = "to save a scaled PDF or EPS.")
    svg_tmp <- tempfile(fileext = ".svg")
    on.exit(unlink(svg_tmp), add = TRUE)

    ggplot2::ggsave(filename = svg_tmp, plot = plot,
                    device = svglite::svglite,
                    width = width, height = height, units = units,
                    bg = bg, scaling = 1 / scale, ...)

    convert <- if (fmt == "pdf") rsvg::rsvg_pdf else rsvg::rsvg_eps
    convert(svg_tmp, file = path)
    return(invisible(path))
  }

  args <- list(filename = path, plot = plot,
               device = .pub_fig_device(fmt),
               width = width, height = height, units = units,
               dpi = dpi,         # ignored by vector formats
               bg = bg, ...)
  if (scale != 1) args$scaling <- 1 / scale

  do.call(ggplot2::ggsave, args)
  invisible(path)
}

# Graphics device for each format.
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
