test_that("TIFF has the expected pixel size and resolution", {
  skip_if_not_installed("tiff")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  dir <- withr::local_tempdir()

  path <- save_pub_fig(p, "fig", dir = dir)   # defaults: 7 x 3.5 in, 600 dpi

  img <- tiff::readTIFF(path, info = TRUE)
  expect_equal(dim(img)[2:1], c(7 * 600, 3.5 * 600))   # width, height in px
  expect_equal(attr(img, "x.resolution"), 600)
})

test_that("units other than inches are respected", {
  skip_if_not_installed("tiff")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  dir <- withr::local_tempdir()

  path <- save_pub_fig(p, "fig", width = 2.54, height = 2.54,
                       units = "cm", dpi = 300, dir = dir)

  img <- tiff::readTIFF(path)
  expect_equal(dim(img)[2:1], c(300, 300))
})

test_that("multiple formats write one file each and return paths", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  dir <- withr::local_tempdir()

  fmts <- c("tiff", "png", "pdf", "eps")
  if (rlang::is_installed("svglite")) fmts <- c(fmts, "svg")

  paths <- save_pub_fig(p, "fig", formats = toupper(fmts), dir = dir)

  expect_equal(as.character(fs::path_ext(paths)), fmts)
  expect_true(all(fs::file_exists(paths)))
  expect_true(all(fs::file_size(paths) > 0))
})

test_that("unknown formats are rejected", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  expect_error(save_pub_fig(p, "fig", formats = "bmp",
                            dir = withr::local_tempdir()))
})
