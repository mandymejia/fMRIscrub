# Regression tests for specific fixes.

test_that("leverage(are_norm=TRUE) gives one value per observation", {
  set.seed(1)
  U <- svd(matrix(rnorm(50*200), 50))$u[, 1:5]
  lev <- leverage(U, are_norm=TRUE)$meas
  expect_length(lev, 50)
  expect_equal(lev, leverage(U, are_norm=FALSE)$meas, tolerance=1e-12)
})

test_that("DVARS handles NULL cutoffs", {
  dv <- DVARS(Dat1)
  # Neither cutoff: no flags, no error.
  dv0 <- DVARS(Dat1, cutoff_DPD=NULL, cutoff_ZD=NULL)
  expect_null(dv0$outlier_cutoff)
  expect_null(dv0$outlier_flag)
  expect_equal(dv0$measure, dv$measure)
  # One cutoff: a one-column logical data.frame equal to that column of the default.
  dvZ <- DVARS(Dat1, cutoff_DPD=NULL)
  expect_identical(names(dvZ$outlier_cutoff), "ZD")
  expect_identical(dvZ$outlier_flag, dv$outlier_flag["ZD"])
  dvD <- DVARS(Dat1, cutoff_ZD=NULL)
  expect_identical(dvD$outlier_flag, dv$outlier_flag["DPD"])
})

test_that("DVARS stops on missing data with a clear message", {
  X <- Dat1
  X[3, 5] <- NA; X[10, 7] <- NaN
  expect_error(DVARS(X), "2 column\\(s\\) with `NA` or `NaN`")
  expect_error(DVARS(X, normalize=FALSE), "2 column\\(s\\) with `NA` or `NaN`")
})

test_that("DVARS(normalize=TRUE) stops on centered data", {
  X <- Dat1[, apply(Dat1 != 0, 2, any)]
  Xc <- scale(X, scale=FALSE)
  expect_error(DVARS(Xc), "seem to be centered")
  expect_error(DVARS(-X), "zero or negative")
  # The scale-invariant measures agree between the two valid routes.
  dv <- DVARS(X); dvc <- DVARS(Xc, normalize=FALSE)
  expect_equal(dv$measure$DPD, dvc$measure$DPD, tolerance=1e-8)
  expect_equal(dv$measure$ZD, dvc$measure$ZD, tolerance=1e-8)
})
