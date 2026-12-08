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

test_that("FD validates its arguments", {
  set.seed(1)
  rp <- matrix(cumsum(rnorm(600, sd=.05)), 100)
  fd <- FD(rp)
  # Value: sum of absolute differences, with rotations in degrees on a 50 mm sphere.
  rp_mm <- cbind(rp[,1:3], rp[,4:6] * 50 * 2 * pi / 360)
  expect_equal(as.numeric(fd$measure), c(0, rowSums(abs(diff(rp_mm)))))
  # Units: invalid values are rejected, and partial matches are accepted.
  expect_error(FD(rp, trans_units="foo"), "should be one of")
  expect_error(FD(rp, rot_units="foo"), "should be one of")
  expect_equal(FD(rp, rot_units="r")$measure, FD(rp, rot_units="rad")$measure)
  # Lag
  expect_equal(as.numeric(FD(rp, lag=99)$measure), c(rep(0, 99), sum(abs(rp_mm[100,] - rp_mm[1,]))))
  expect_error(FD(rp, lag=100), "`lag`")
  expect_error(FD(rp, lag=0), "`lag`")
  expect_error(FD(rp, lag=1.5), "`lag`")
  # Detrend
  expect_equal(FD(rp, detrend=0)$measure, fd$measure)
  expect_equal(FD(rp, detrend=TRUE)$measure, FD(rp, detrend=4)$measure)
  expect_error(FD(rp, detrend=-1), "`detrend`")
  # Other
  expect_error(FD(rp[,1:5]), "six columns")
  expect_error(FD(matrix("a", 10, 6)), "numeric")
  skip_if_not_installed("gsignal")
  expect_error(FD(rp, TR_for_resp_filt=2), "less than 1.16 s")
  expect_length(FD(rp, TR_for_resp_filt=.72)$measure, 100)
})

test_that("flags2spikes handles no flags, and checks logical flags", {
  # No flags: no warnings, and a matrix with no columns.
  expect_silent(s0 <- flags2spikes(rep(FALSE, 10), 10))
  expect_identical(dim(s0), c(10L, 0L))
  expect_silent(s0 <- flags2spikes(integer(0), 10))
  expect_identical(dim(s0), c(10L, 0L))
  # Flags: one column each, with a single one at the flag.
  s <- flags2spikes(c(3, 7), 10)
  expect_identical(dim(s), c(10L, 2L))
  expect_equal(which(s == 1, arr.ind=TRUE)[, "row"], c(3, 7), ignore_attr=TRUE)
  expect_equal(colSums(s), c(1, 1))
  expect_identical(flags2spikes(seq(10) %in% c(3, 7), 10), s)
  # Logical flags of the wrong length
  expect_error(flags2spikes(c(TRUE, FALSE, TRUE), 10), "length `n_time`")
  expect_error(flags2spikes(11, 10))
})
