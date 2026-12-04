# Tests (28): Start-up functions (start_riskyr(), .onAttach(), riskyr.guide())
# 2026 12 04
# ----------------------------------------------------------------------------


test_that("start_riskyr() returns a list of default objects", {

  expect_message(lst <- start_riskyr(), "Ready to riskyr it")

  expect_type(lst, "list")
  expect_named(lst, c("txt", "pal", "num", "prob", "freq", "accu"))
  expect_false(any(vapply(lst, is.null, logical(1))))

})


test_that(".onAttach() shows a welcome message (and a random banner)", {

  op <- options(rmarkdown.html_vignette.check_title = TRUE)
  on.exit(options(op))

  on_attach <- get(".onAttach", envir = asNamespace("riskyr"))

  set.seed(2026)
  msgs <- character(0)

  # Repeat to reach all random branches:
  for (i in 1:80) {

    withCallingHandlers(
      on_attach(libname = NULL, pkgname = "riskyr"),
      packageStartupMessage = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      })

  }

  expect_true(any(grepl("^Welcome to riskyr \\(v", msgs)))
  expect_true(any(grepl("riskyr.guide\\(\\) opens user guides", msgs)))
  expect_true(any(grepl("Ready to roll", msgs)))
  expect_true(any(grepl("Ready to riskyr it", msgs)))
  expect_true(any(grepl("hi  mi fa  cr", msgs)))  # tree banner
  expect_identical(getOption("rmarkdown.html_vignette.check_title"), FALSE)

})


test_that("riskyr.guide() is a function", {

  expect_true(is.function(riskyr.guide))

})


# ----------
# eof.
