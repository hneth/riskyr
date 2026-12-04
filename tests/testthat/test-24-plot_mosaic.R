# Tests (24): plot_mosaic() (deprecated)
# 2026 12 04
# --------------------------------------


test_that("plot_mosaic() is deprecated, but still runs", {

  pdf(NULL); on.exit(dev.off())

  expect_no_error(expect_message(plot_mosaic(), "is deprecated"))  # deprecated -> delegates to plot_area()

})


# ----------
# eof.
