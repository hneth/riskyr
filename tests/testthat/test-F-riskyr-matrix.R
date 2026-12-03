# Tests (F): Create riskyr scenarios from a 2x2 matrix
# 2026 12 03
# ----------------------------------------------------


# Goal: Create riskyr scenarios from a 2x2 matrix (riskyr(mx = ...)) and
#       testing flip_matrix() helper function.

# Note convention for arranging 2x2 matrices:
# - columns = condition          (TRUE left, FALSE right);
# - rows    = decision / outcome (positive top, negative bottom)
#
#              cond_true:     cond_false:
# => dec_pos:  hi = mx[1,1],  fa = mx[1,2],
#    dec_neg:  mi = mx[2,1],  cr = mx[2,2].


# -- Test riskyr(mx = ...): From a table ----------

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


# -- Test riskyr(mx = ...): From a plain matrix ----------------------------------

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


# -- Label precedence and input precedence ----------------------------------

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


# -- Test flip_matrix() helper function ----------

test_that("flip_matrix() transposes and swaps rows/columns of a 2x2 matrix", {

  mx <- base::margin.table(datasets::Titanic, c(4, 2))  # hi-cell [1,1] = 1364

  # transpose: diagonal is preserved, dimensions swapped:
  tp <- flip_matrix(mx, transpose = TRUE)

  expect_equal(tp[1, 1], mx[1, 1])
  expect_equal(tp[1, 2], mx[2, 1])

  # swap_rows / swap_cols reverse the respective order:
  expect_equal(flip_matrix(mx, swap_rows = TRUE)[1, 1], mx[2, 1])  # 367
  expect_equal(flip_matrix(mx, swap_cols = TRUE)[1, 1], mx[1, 2])  # 126

  # combined swap_rows + swap_cols -> the anti-corner:
  expect_equal(flip_matrix(mx, swap_rows = TRUE, swap_cols = TRUE)[1, 1], mx[2, 2])  # 344

  # no-op returns the matrix unchanged:
  expect_equal(flip_matrix(mx), mx)

})


test_that("flip_matrix() rejects non-2x2 inputs", {

  expect_error(flip_matrix(matrix(1:6, nrow = 2)))  # not 2x2
  expect_error(flip_matrix(1:4))                    # not a matrix

})


# -- 3 alternative ways of defining the same scenario ----------

test_that("the 3 input ways (prob, freq, matrix) yield the same scenario", {

  # Same scenario defined by (1) probabilities, (2) frequencies, (3) a 2x2 matrix:
  s1 <- riskyr(prev = .50, sens = .80, spec = .60, N = 100)  # 3 prob & N
  s2 <- riskyr(hi = 40, mi = 10, fa = 20, cr = 30)           # 4 freq
  s3 <- suppressMessages(                                    # 2x2 matrix (column-major)
    riskyr(mx = matrix(c(40, 10, 20, 30), nrow = 2, byrow = FALSE)))  # column-wise

  # The matrix maps to the expected cells (hi = mx[1,1], fa = mx[1,2], ...):
  expect_equal(c(s3$hi, s3$fa, s3$mi, s3$cr), c(40, 20, 10, 30))

  # All three define the identical riskyr scenario:
  expect_equal(s1, s2)
  expect_equal(s1, s3)

})


# ----------
# eof.
