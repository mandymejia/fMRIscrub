# Regression tests for specific fixes.

test_that("leverage(are_norm=TRUE) gives one value per observation", {
  set.seed(1)
  U <- svd(matrix(rnorm(50*200), 50))$u[, 1:5]
  lev <- leverage(U, are_norm=TRUE)$meas
  expect_length(lev, 50)
  expect_equal(lev, leverage(U, are_norm=FALSE)$meas, tolerance=1e-12)
})
