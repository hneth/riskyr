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


# ----------
# eof.
