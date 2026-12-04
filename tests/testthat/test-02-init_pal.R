# Tests (02): Color palettes (init_pal())
# 2026 12 04
# ---------------------------------------

# Goal: Verify that init_pal() builds a valid color palette and that each
# color argument maps to the correct palette slot.


pal_names <- c("N", "cond_true", "cond_false", "dec_pos", "dec_neg",
               "dec_cor", "dec_err", "hi", "mi", "fa", "cr",
               "ppv", "npv", "txt", "brd", "bg")


test_that("init_pal() returns a named color palette of the expected structure", {

  p <- init_pal()

  expect_type(p, "character")
  expect_length(p, 16)
  expect_setequal(names(p), pal_names)
  expect_false(any(is.na(p)))
  expect_identical(init_pal(), init_pal())  # deterministic

})


test_that("init_pal() maps each color argument to the correct palette slot", {

  p <- init_pal(N_col = "c0", cond_true_col = "c1", dec_pos_col = "c2",
                dec_cor_col = "c3", hi_col = "c4", PPV_col = "c5",
                NPV_col = "c6", txt_col = "c7", bg_col = "c8", brd_col = "c9")

  expect_equal(unname(p[c("N", "cond_true", "dec_pos", "dec_cor", "hi",
                          "ppv", "npv", "txt", "bg", "brd")]),
               c("c0", "c1", "c2", "c3", "c4", "c5", "c6", "c7", "c8", "c9"))

})


test_that("overriding one color leaves the other slots unchanged", {

  base <- init_pal()
  mod  <- init_pal(hi_col = "deepskyblue")

  expect_equal(unname(mod[["hi"]]), "deepskyblue")

  # Every other slot equals the default palette:
  others <- setdiff(names(base), "hi")
  expect_equal(mod[others], base[others])

})


# ----------
# eof.
