# Tests (25): riskyr() and its S3 methods
# 2026 12 04
# ---------------------------------------

# Goal: Verify that riskyr() builds well-formed scenarios (from probabilities, frequencies or a 2x2 matrix),
# that its S3 methods (summary, print, plot) run, and that inconsistent inputs are handled.
#
# Note convention for arranging 2x2 matrices (riskyr(mx = ...)):
# - columns = condition          (TRUE left, FALSE right);
# - rows    = decision / outcome (positive top, negative bottom)
#
#              cond_true:     cond_false:
# => dec_pos:  hi = mx[1,1],  fa = mx[1,2],
#    dec_neg:  mi = mx[2,1],  cr = mx[2,2].


test_that("all main plot types run without error", {

  s <- riskyr(prev = .1, sens = .8, spec = .9, N = 1000)

  pdf(NULL); on.exit(dev.off())

  for (ty in c("prism", "tree", "tab", "area", "bar", "icons", "curve", "plane")) {

    expect_no_error(plot(s, type = ty))

  }

})


test_that("the default plot() and type aliases run without error", {

  s <- riskyr(prev = .10, sens = .80, spec = .90, N = 1000)

  pdf(NULL); on.exit(dev.off())

  expect_no_error(plot(s))                   # default (= "prism")
  expect_no_error(plot(s, type = "mosaic"))  # alias of "area"
  expect_no_error(plot(s, type = "net"))     # alias of "prism"
  expect_no_error(plot(s, type = "fbar"))    # alias of "bar"

})


test_that("riskyr() builds a valid object carrying its inputs", {

  s <- riskyr(prev = .1, sens = .8, spec = .9, N = 1000)

  expect_s3_class(s, "riskyr")

  expect_equal(s$prev, .1)
  expect_equal(s$sens, .8)
  expect_equal(s$spec, .9)

  expect_equal(s$N, 1000)

})


test_that("summary() and print() run without error on a riskyr object", {

  s <- riskyr(prev = .1, sens = .8, spec = .9, N = 1000)

  expect_no_error(invisible(capture.output(summary(s))))

  expect_output(print(s))  # print() runs and produces console output

})


test_that("all built-in scenarios are valid riskyr objects", {

  expect_type(scenarios, "list")

  expect_length(scenarios, 25)

  expect_true(all(vapply(scenarios, function(x) inherits(x, "riskyr"), logical(1))))

})


test_that("riskyr() builds a scenario from a 2x2 table with correct cells and labels", {

  mx <- base::margin.table(datasets::Titanic, c(4, 2))  # Survived (rows) x Sex (cols)

  s <- suppressMessages(riskyr(scen_lbl = "Titanic", mx = mx))

  # Cells mapped by the convention (columns = condition, rows = decision):
  expect_equal(s$hi, 1364)   # mx[1, 1]
  expect_equal(s$fa,  126)   # mx[1, 2]
  expect_equal(s$mi,  367)   # mx[2, 1]
  expect_equal(s$cr,  344)   # mx[2, 2]
  expect_equal(s$N,  2201)

  # Labels taken from the table's dimension names and levels:
  expect_equal(s$cond_lbl,       "Sex")       # column-dimension name
  expect_equal(s$cond_true_lbl,  "Male")      # column 1
  expect_equal(s$cond_false_lbl, "Female")    # column 2
  expect_equal(s$dec_lbl,        "Survived")  # row-dimension name
  expect_equal(s$dec_pos_lbl,    "No")        # row 1
  expect_equal(s$dec_neg_lbl,    "Yes")       # row 2

  expect_s3_class(s, "riskyr")

})


test_that("riskyr() accepts a plain matrix and keeps default labels when none are given", {

  s <- riskyr(mx = matrix(c(80, 90, 20, 810), nrow = 2, byrow = FALSE))  # column-wise

  expect_equal(s$hi, 80)   # [1, 1]
  expect_equal(s$fa, 20)   # [1, 2]
  expect_equal(s$mi, 90)   # [2, 1]
  expect_equal(s$cr, 810)  # [2, 2]
  expect_equal(s$N, 1000)

  # No dimnames on a plain matrix -> package default labels are kept:
  expect_equal(s$cond_true_lbl, txt$cond_true_lbl)
  expect_equal(s$dec_pos_lbl,   txt$dec_pos_lbl)

})


test_that("an explicit label argument overrides the matrix label (with a message)", {

  mx <- base::margin.table(datasets::Titanic, c(4, 2))

  expect_message(riskyr(mx = mx, cond_lbl = "SEX"), "cond_lbl")

  s <- suppressMessages(riskyr(mx = mx, cond_lbl = "SEX"))

  expect_equal(s$cond_lbl, "SEX")          # explicit arg wins
  expect_equal(s$cond_true_lbl, "Male")    # non-overridden labels still from mx

})


test_that("mx takes precedence over frequency/probability inputs (with a warning)", {

  mx <- base::margin.table(datasets::Titanic, c(4, 2))

  expect_warning(riskyr(mx = mx, prev = .5), "mx")

  s <- suppressWarnings(suppressMessages(riskyr(mx = mx, prev = .5)))

  expect_equal(s$prev, (1364 + 367) / 2201)  # prev from mx, not .5

})


test_that("an invalid mx is rejected with an error", {

  expect_error(suppressMessages(riskyr(mx = matrix(1:6, nrow = 2))))  # not 2x2

})


test_that("the 3 input ways (prob, freq, matrix) yield the same scenario", {

  # Same scenario defined by (1) probabilities, (2) frequencies, (3) a 2x2 matrix:
  s1 <- riskyr(prev = .50, sens = .80, spec = .60, N = 100)  # 3 prob & N
  s2 <- riskyr(hi = 40, mi = 10, fa = 20, cr = 30)           # 4 freq
  s3 <- suppressMessages(                                    # 2x2 matrix (column-major)
    riskyr(mx = matrix(c(40, 10, 20, 30), nrow = 2, byrow = FALSE)))  # column-wise

  # The matrix maps to the expected cells (hi = mx[1,1], fa = mx[1,2], ...):
  expect_equal(c(s3$hi, s3$fa, s3$mi, s3$cr), c(40, 20, 10, 30))

  # All 3 define the same riskyr scenario:
  expect_equal(s1, s2)
  expect_equal(s1, s3)

})


test_that("riskyr() uses dimension names and labels of a matrix (or messages)", {

  mx <- matrix(c(30, 10, 15, 45), nrow = 2,
               dimnames = list(Decision = c("pos", "neg"), Condition = c("sick", "healthy")))

  s <- riskyr(mx = mx)

  expect_s3_class(s, "riskyr")

  expect_equal(s$cond_lbl, "Condition")
  expect_equal(s$dec_lbl, "Decision")

  expect_equal(s$cond_true_lbl, "sick")
  expect_equal(s$dec_pos_lbl, "pos")

  expect_equal(c(s$hi, s$mi, s$fa, s$cr), c(30, 10, 15, 45))

  # Explicit labels override those of the matrix (with a message):
  expect_message(expect_message(riskyr(mx = mx, cond_lbl = "C", dec_lbl = "D"),
                                "Using the provided 'cond_lbl'"),
                 "Using the provided 'dec_lbl'")

  expect_message(expect_message(expect_message(expect_message(
    riskyr(mx = mx, cond_true_lbl = "T", cond_false_lbl = "F",
           dec_pos_lbl = "P", dec_neg_lbl = "N"),
    "Using the provided 'cond_true_lbl'"),
    "Using the provided 'cond_false_lbl'"),
    "Using the provided 'dec_pos_lbl'"),
    "Using the provided 'dec_neg_lbl'")

  # Data frames and plain matrices are coerced; invalid input errors:
  expect_equal(riskyr(mx = as.data.frame(matrix(c(30, 10, 15, 45), 2)))$hi, 30)

  expect_equal(riskyr(mx = matrix(c(30, 10, 15, 45), 2))$N, 100)

  expect_message(expect_error(riskyr(mx = matrix(1:6, 2)), "valid 2x2"),
                 "mx does not have 2 columns")

})


test_that("riskyr() warns about inconsistent or insufficient inputs", {

  # N differs from the sum of frequencies:
  expect_warning(s <- riskyr(hi = 30, mi = 10, fa = 15, cr = 45, N = 200), "sum of frequencies")
  expect_equal(s$N, 100)

  # N missing: set to the sum of frequencies:
  expect_equal(riskyr(hi = 30, mi = 10, fa = 15, cr = 45)$N, 100)

  # Probabilities that differ from those implied by the frequencies:
  expect_warning(riskyr(prev = .5, sens = .5, spec = .5, hi = 30, mi = 10, fa = 15, cr = 45),
                 "differ from")

  # Neither frequencies nor probabilities (warns, and then fails to build the object):
  expect_warning(try(riskyr(hi = 30, mi = 10), silent = TRUE), "Neither a full set")

  # Only probabilities (N derived):
  s <- riskyr(prev = .1, sens = .8, spec = .9)

  expect_true(s$N >= 1)

})


# ----------
# eof.
