# Tests (23): plot_tree() (deprecated)
# 2026 12 04
# ------------------------------------


test_that("plot_tree() is deprecated, but still runs", {

  pdf(NULL); on.exit(dev.off())

  expect_no_error(expect_message(plot_tree(), "is deprecated"))    # deprecated -> delegates to plot_prism()

})


# ----------
# eof.
