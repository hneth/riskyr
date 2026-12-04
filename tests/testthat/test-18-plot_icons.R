# Tests (18): plot_icons()
# 2026 12 04
# ------------------------

# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {

  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))

}


test_that("plot_icons() runs across its option values", {

  pdf(NULL); on.exit(dev.off())

  arr_types <- c("array", "mosaic", "equal", "fillleft", "filltop", "scatter", "shuffledarray")
  for (at in arr_types)                  expect_no_error(plot_icons(arr_type = at))
  for (b  in c("all", "cd", "dc", "ac")) expect_no_error(plot_icons(by = b))

})


test_that("plot_icons() runs for all arrangement types and perspectives", {

  for (ty in c("array", "shuffledarray", "mosaic", "fillequal", "fillleft",
               "filltop", "scatter")) {
    run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100, arr_type = ty))
  }

  for (by in c("all", "cd", "dc", "ac")) {

    run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100, by = by))

  }

  run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100,
                      block_d = .5, nblocks_row = 2, nblocks_col = 2,
                      fill_array = "top", fill_blocks = "colwise"))
  run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100,
                      icon_types = c(21, 22, 23, 24), icon_size = 1.2,
                      ident_order = c("cr", "fa", "mi", "hi"), transparency = .3,
                      sample = TRUE, mar_notes = TRUE))

})


test_that("plot_icons() accepts arr_type aliases and rejects invalid types", {

  for (at in c("def", "default", "shuffled", "shuffle", "scattered", "left", "top", "equal", "ARRAY")) {

    run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100, arr_type = at))

  }

  expect_error(suppressWarnings(plot_icons(prev = .15, sens = .85, spec = .75, N = 100, arr_type = "bad")),
               "Invalid \"arr_type\"")

})


test_that("plot_icons() corrects an invalid perspective and unusual titles", {

  pp <- list(prev = .15, sens = .85, spec = .75, N = 100)
  call_fn <- function(...) run_plot(do.call(plot_icons, c(pp, list(...))))

  call_fn(by = "xx")
  call_fn(main = NA)
  call_fn(main = NULL, sub = NULL)
  call_fn(sub = NA)

  # Deprecated title_lbl:
  pdf(NULL); on.exit(dev.off())

  expect_message(suppressWarnings(do.call(plot_icons, c(pp, list(title_lbl = "Old title")))),
                 "deprecated")

})


test_that("plot_icons() handles equal colors (pal_bwp) for all perspectives", {

  for (by in c("all", "cd", "dc", "ac")) {

    run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100, by = by, col_pal = pal_bwp))

  }

})


test_that("plot_icons() scales large populations (N >= 100000) and notes the scaling", {

  run_plot(plot_icons(prev = .1, sens = .8, spec = .9, N = 100000))

  run_plot(plot_icons(prev = .1, sens = .8, spec = .9, N = 100000, mar_notes = TRUE))

  run_plot(plot_icons(prev = .15, sens = .85, spec = .75, N = 100, mar_notes = TRUE))

})


test_that("plot_icons() uses existing frequencies if no valid probabilities are given", {

  run_plot(plot_icons(prev = NA))

  run_plot(plot_icons(prev = .5, sens = 2, spec = .5))

})


test_that("plot_icons() handles icon types, border widths, blocks and fill orders", {

  pp <- list(prev = .15, sens = .85, spec = .75, N = 100)
  call_fn <- function(...) run_plot(do.call(plot_icons, c(pp, list(...))))

  # Icon types (recycled to the number of colors, or without borders):
  pdf(NULL); on.exit(dev.off())

  expect_warning(do.call(plot_icons, c(pp, list(icon_types = c(21, 22)))), "recycled")

  call_fn(icon_types = c(1, 2, 3, 4))
  call_fn(icon_types = 21)

  # Border widths:
  call_fn(icon_brd_lwd = 0)
  call_fn(icon_brd_lwd = NA)

  # Blocks and fill orders:
  call_fn(block_d = 5)
  call_fn(nblocks_row = 1, nblocks_col = 1)
  call_fn(fill_array = "top", fill_blocks = "colwise")
  call_fn(fill_array = "top", fill_blocks = "rowwise", nblocks_row = 2, nblocks_col = 5)
  call_fn(arr_type = "mosaic", nblocks_row = 2, nblocks_col = 5)

  # Too few blocks for the population:
  expect_error(suppressWarnings(do.call(plot_icons, c(pp, list(nblocks_row = 1, nblocks_col = 1, block_size_row = 2, block_size_col = 2)))),
               "too small")

})


# ----------
# eof.
