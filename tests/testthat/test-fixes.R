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

test_that("the caller's RNG state is restored", {
  # `with_seed`: same value for the same seed, and the stream is untouched.
  set.seed(42); a <- runif(1); b <- runif(1)
  set.seed(42); a2 <- runif(1); v1 <- with_seed(0, rnorm(3)); b2 <- runif(1)
  expect_identical(c(a, b), c(a2, b2))
  expect_identical(v1, with_seed(0, rnorm(3)))
  set.seed(0); expect_identical(v1, rnorm(3))

  # `rob_stabilize`
  set.seed(42); x <- rnorm(100); b <- runif(1)
  set.seed(42); x <- rnorm(100); xs <- rob_stabilize(x); b2 <- runif(1)
  expect_identical(b, b2)

  # `pscrub`, PCA and ICA
  X <- Dat1[seq(70), seq(800, 950)]
  set.seed(42); b <- runif(1)
  set.seed(42); ps <- pscrub(X, "PCA", comps_mean_dt=TRUE); b2 <- runif(1)
  expect_identical(b, b2)
  skip_if_not_installed("fastICA")
  set.seed(42); ps1 <- pscrub(X, "ICA"); b2 <- runif(1)
  expect_identical(b, b2)
  # Results still do not depend on the caller's seed.
  set.seed(7); ps2 <- pscrub(X, "ICA")
  expect_identical(ps1, ps2)
})

test_that("the kurtosis cutoff for long components is the Normal quantile", {
  # For 1000 or more observations: a Normal quantile with mean zero.
  cut_fun <- function(m, q){ qnorm(q) * sqrt((24*m*(m-1)^2) / ((m-3)*(m-2)*(m+3)*(m+5))) }
  set.seed(0)
  for (m in c(1000, 1200)) {
    Comps <- matrix(rnorm(m * 300), m)
    for (q in c(.9, .99)) {
      hk <- high_kurtosis(Comps, kurt_quantile=q)
      expect_identical(hk$high, hk$kurt > cut_fun(m, q))
    }
  }
  # Below 1000: the precomputed value.
  Comps <- matrix(rnorm(999 * 300), 999)
  hk <- high_kurtosis(Comps)
  expect_identical(hk$high, hk$kurt > kurt_99_quant[999])
  # The known jump in the cutoff where the precomputed values end
  expect_equal(kurt_99_quant[999], 0.4030, tolerance=1e-3)
  expect_equal(cut_fun(1000, .99), 0.3595, tolerance=1e-3)
})

test_that("high_kurtosis needs at least 5 observations", {
  set.seed(0)
  expect_error(high_kurtosis(matrix(rnorm(8), 4)), "at least 5 observations")
  hk <- high_kurtosis(matrix(rnorm(10), 5))
  expect_false(anyNA(hk$high))
})

test_that("kurt_quantile is validated", {
  X <- Dat1[seq(70), seq(800, 950)]
  for (kq in list(1, 1.5, -.1, NA_real_, "a", c(.9, .99))) {
    expect_error(pscrub(X, "PCA", kurt_quantile=kq), "`kurt_quantile` must be")
    expect_error(high_kurtosis(X[, 1:3], kurt_quantile=kq), "`kurt_quantile` must be")
  }
})

test_that("the simulated kurtosis cutoff has the nominal rate", {
  # For a quantile other than 0.99 and fewer than 1000 observations, the
  #   cutoff is simulated. About 10% of Normal iid components should exceed
  #   the 0.9 quantile.
  set.seed(0)
  Comps <- matrix(rnorm(200 * 3000), 200)
  hk <- high_kurtosis(Comps, kurt_quantile=.9)
  expect_equal(mean(hk$high), .1, tolerance=.2)
})

test_that("the seed covers the simulated kurtosis cutoff", {
  set.seed(0)
  Comps <- matrix(rnorm(100 * 400), 100)
  # Same seed: same selection, whatever the caller's RNG state. No seed: the
  #   cutoff varies between calls, so the selection can too.
  set.seed(1); h1 <- high_kurtosis(Comps, kurt_quantile=.9, seed=0)$high
  set.seed(2); h2 <- high_kurtosis(Comps, kurt_quantile=.9, seed=0)$high
  expect_identical(h1, h2)
  hh <- replicate(8, sum(high_kurtosis(Comps, kurt_quantile=.9)$high))
  expect_gt(length(unique(hh)), 1)
  # The caller's stream is not affected.
  set.seed(42); b <- runif(1)
  set.seed(42); h <- high_kurtosis(Comps, kurt_quantile=.9, seed=0); b2 <- runif(1)
  expect_identical(b, b2)
  # `pscrub` passes its seed.
  X <- Dat1[seq(70), seq(800, 950)]
  set.seed(1); ps1 <- pscrub(X, "PCA", kurt_quantile=.9)
  set.seed(2); ps2 <- pscrub(X, "PCA", kurt_quantile=.9)
  expect_identical(ps1, ps2)
})

test_that("rob_stabilize returns a plain vector", {
  set.seed(0)
  x <- rnorm(150) + seq(150) / 50
  for (a in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE), c(FALSE, FALSE))) {
    xs <- rob_stabilize(x, center=a[1], scale=a[2])
    expect_true(is.numeric(xs) && is.null(dim(xs)) && is.null(attributes(xs)))
    expect_length(xs, 150)
    # `rescale=TRUE`: the original mean and variance are kept.
    expect_equal(c(mean(xs), var(xs)), c(mean(x), var(x)))
  }
  # The trend is removed: no remaining correlation with time.
  expect_gt(abs(cor(x, seq(150))), .5)
  expect_lt(abs(cor(rob_stabilize(x), seq(150))), .05)
  # A one-column matrix is accepted.
  expect_identical(rob_stabilize(matrix(x)), rob_stabilize(x))
})

test_that("rob_trend has no aliased coefficient", {
  set.seed(0)
  x <- rnorm(150) + seq(150) / 50
  fit <- rob_trend(x, nDCT=4)
  expect_named(coef(fit), c("(Intercept)", paste0("x_dct", 1:4)))
  expect_false(anyNA(coef(fit)))
  expect_length(fit$fitted.values, 150)
  fit0 <- rob_trend(x, nDCT=0)
  expect_named(coef(fit0), "(Intercept)")
  # With no outliers, the robust fit is close to least squares.
  ols <- lm(x ~ fMRItools::dct_bases(150, 4))
  expect_equal(as.numeric(fit$fitted.values), as.numeric(fitted(ols)), tolerance=.05)
})

test_that("the leverage cutoff need not be a whole number", {
  X <- Dat1[seq(70), seq(800, 950)]
  ps3 <- pscrub(X, "PCA", cutoff=3)
  ps35 <- pscrub(X, "PCA", cutoff=3.5)
  ps4 <- pscrub(X, "PCA", cutoff=4)
  expect_identical(ps35$measure, ps4$measure)
  expect_equal(ps35$outlier_cutoff, 3.5 * median(ps35$measure))
  expect_identical(ps35$outlier_flag, ps35$measure > 3.5 * median(ps35$measure))
  # Flags are nested as the cutoff rises.
  expect_true(all(ps4$outlier_flag <= ps35$outlier_flag))
  expect_true(all(ps35$outlier_flag <= ps3$outlier_flag))
  expect_error(pscrub(X, "PCA", cutoff=0), "`cutoff`")
  expect_error(pscrub(X, "PCA", cutoff=-1), "`cutoff`")
})

test_that("a missing intercept in `nuisance` is detected", {
  X <- Dat1[seq(70), seq(800, 950)]
  nuis <- fMRItools::dct_bases(nrow(X), 2)
  # Not centered at all
  expect_warning(pscrub(X, "PCA", nuisance=nuis), "151 data column\\(s\\) \\(out of 151\\) are not centered")
  # Only one column centered: still warns. (Before, this was silent.)
  X1c <- X; X1c[,1] <- X1c[,1] - mean(X1c[,1])
  expect_warning(pscrub(X1c, "PCA", nuisance=nuis), "150 data column\\(s\\) \\(out of 151\\) are not centered")
  # All centered, or an intercept: no warning.
  expect_silent(pscrub(scale(X, scale=FALSE), "PCA", nuisance=nuis))
  expect_silent(pscrub(X, "PCA", nuisance=cbind(1, nuis)))
})

test_that("PESEL estimates of zero or one component are raised to two", {
  set.seed(0)
  # Pure noise: PESEL estimates no components.
  X0 <- matrix(rnorm(40*300), 40)
  expect_warning(ps0 <- pscrub(X0, "PCA", kurt_quantile=0), "no components. Using two")
  expect_identical(dim(ps0$PCA$U), c(40L, 2L))
  expect_equal(sum(ps0$measure), 2) # Leverage sums to the number of components.
  # One strong component
  X1 <- X0 + .5 * tcrossprod(rnorm(40), rnorm(300))
  expect_warning(ps1 <- pscrub(X1, "PCA", kurt_quantile=0), "only one component. Using two")
  expect_identical(dim(ps1$PCA$U), c(40L, 2L))
})

test_that("measure and measure_info are in the order of `projection`", {
  X <- Dat1[seq(70), seq(800, 950)]
  proj <- c("PCA2_kurt", "PCA", "PCA_kurt", "PCA2")
  psm <- pscrub_multi(X, proj)
  expect_identical(colnames(psm$measure), proj)
  expect_identical(psm$measure_info$name, proj)
  expect_identical(colnames(psm$outlier_flag), proj)
  expect_identical(colnames(psm$outlier_cutoff), proj)
  expect_identical(psm$measure_info$PESEL, c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(psm$measure_info$kurt, c(TRUE, FALSE, TRUE, FALSE))
  # Same values whatever the order
  psm2 <- pscrub_multi(X, rev(proj))
  expect_identical(psm$measure[, rev(proj)], psm2$measure)
  # "all" keeps the standard order.
  skip_if_not_installed("fastICA")
  psa <- pscrub_multi(X, "all")
  expect_identical(psa$measure_info$name, colnames(psa$measure))
  expect_identical(
    psa$measure_info$name, 
    c("PCA", "PCA_kurt", "ICA", "ICA_kurt", "PCA2", "PCA2_kurt", "ICA2", "ICA2_kurt")
  )
})

test_that("columns with a MAD of zero are masked out", {
  X <- Dat1[seq(70), seq(800, 950)]
  ps <- pscrub(X, "PCA", nuisance=NULL)
  # Columns 7 and 20 take one value at more than half of their timepoints.
  Xm <- X
  Xm[1:40, 7] <- Xm[1, 7]; Xm[20:70, 20] <- Xm[20, 20]
  expect_warning(
    psm <- pscrub(Xm, "PCA", nuisance=NULL), 
    "Removing 2 data columns \\(out of 151\\) with a median absolute deviation \\(MAD\\) of zero"
  )
  expect_identical(which(psm$mask == -2), c(7L, 20L))
  expect_true(all(psm$mask[-c(7, 20)] == 1))
  # The result is that for the data without those columns.
  expect_equal(psm$measure, pscrub(X[, -c(7, 20)], "PCA", nuisance=NULL)$measure)
  # Along with constant and NA columns
  Xm[, 3] <- 5; Xm[2, 4] <- NA
  psm2 <- suppressWarnings(pscrub(Xm, "PCA", nuisance=NULL))
  expect_identical(psm2$mask[c(3, 4, 7, 20)], c(-2, -1, -2, -2))
  expect_equal(sum(psm2$mask == 1), 147)
  expect_equal(psm2$measure, pscrub(X[, -c(3, 4, 7, 20)], "PCA", nuisance=NULL)$measure)
  # All columns
  Xa <- X; Xa[1:40, ] <- 0
  expect_error(suppressWarnings(pscrub(Xa, "PCA", nuisance=NULL)), "All data columns have a median absolute deviation")
  # No scaling: no masking.
  expect_silent(psn <- pscrub(Xm[, -c(3, 4)], "PCA", nuisance=NULL, scale=FALSE))
  expect_true(all(psn$mask == 1))
})

test_that("no high-kurtosis components: nothing is flagged", {
  # Normal data with low-rank structure and no outliers: no component has high
  #   kurtosis at the 0.999999 quantile.
  set.seed(0)
  X <- matrix(rnorm(60*400), 60) + matrix(rnorm(60*4), 60) %*% matrix(rnorm(4*400, sd=2), 4)
  for (proj in c("PCA", if (requireNamespace("fastICA", quietly=TRUE)) "ICA")) {
    for (dt in c(FALSE, TRUE)) {
      ps <- pscrub(X, proj, kurt_quantile=.999999, comps_mean_dt=dt)
      highkurt <- ps[[proj]][[ifelse(dt, "highkurt_dt", "highkurt")]]
      expect_false(any(highkurt))
      expect_identical(ps$measure, rep(0, 60))
      expect_true(is.na(ps$outlier_cutoff))
      expect_false(any(ps$outlier_flag))
      # The summary handles a result with nothing flagged.
      expect_true(any(grepl("0 of 60 timepoints", capture.output(print(ps)))))
    }
  }
  # In `pscrub_multi`, only the projections without a high-kurtosis component
  #   are affected: here, the kurtosis-based ones.
  psm <- pscrub_multi(X, c("PCA", "PCA_kurt", "PCA2", "PCA2_kurt"), kurt_quantile=.999999)
  expect_identical(psm$measure$PCA_kurt, rep(0, 60))
  expect_identical(psm$measure$PCA2_kurt, rep(0, 60))
  expect_equal(sum(psm$measure$PCA), psm$PCA$nPCs_PESEL)
  expect_true(is.na(psm$outlier_cutoff$PCA_kurt) && !is.na(psm$outlier_cutoff$PCA))
  # With high-kurtosis components, they are used as before.
  ps <- pscrub(Dat1[seq(70), seq(800, 950)], "PCA")
  expect_true(any(ps$PCA$highkurt))
  expect_equal(ps$measure, leverage(ps$PCA$U[, ps$PCA$highkurt, drop=FALSE])$meas)
})

test_that("each projection in pscrub_multi matches pscrub alone", {
  skip_if_not_installed("fastICA")
  # A piece of `Dat1` for which the two numbers of components differ.
  X <- Dat1[, seq(800, 1400)]
  X <- X[, apply(X, 2, function(x) max(x) > min(x))]
  psm <- pscrub_multi(X, "all")
  expect_false(psm$PCA$nPCs_PESEL == psm$PCA$nPCs_avgvar)
  expect_identical(ncol(psm$ICA$M), as.integer(psm$PCA$nPCs_PESEL))
  expect_identical(ncol(psm$ICA2$M), as.integer(psm$PCA$nPCs_avgvar))
  for (proj in c("PCA", "ICA")) { for (PESEL in c(TRUE, FALSE)) { for (kq in c(0, .99)) {
    ps <- pscrub(X, proj, PESEL=PESEL, kurt_quantile=kq)
    name <- projection_name(proj, PESEL, kq)
    expect_identical(ps$measure_info[["name"]], name)
    expect_equal(ps$measure, psm$measure[[name]], tolerance=1e-12)
    expect_identical(ps$outlier_flag, psm$outlier_flag[[name]])
    if (proj == "ICA") { expect_identical(ps$ICA$M, psm[[ifelse(PESEL, "ICA", "ICA2")]]$M) }
  } } }
  # With `get_dirs`, each has its own source signals.
  psm <- pscrub_multi(X, c("ICA", "ICA2"), get_dirs=TRUE)
  expect_identical(dim(psm$ICA$S), c(ncol(X), ncol(psm$ICA$M)))
  expect_identical(dim(psm$ICA2$S), c(ncol(X), ncol(psm$ICA2$M)))
  ps2 <- pscrub(X, "ICA", PESEL=FALSE, kurt_quantile=0, get_dirs=TRUE)
  expect_null(ps2$ICA2)
  expect_identical(ps2$ICA$S, psm$ICA2$S)
})

test_that("columns with NA, NaN or infinite values are masked out", {
  X <- Dat1[seq(70), seq(800, 950)]
  Xb <- X
  Xb[5, 2] <- NA; Xb[9, 30] <- NaN; Xb[1, 77] <- Inf; Xb[70, 100] <- -Inf
  Xb[3, 120] <- Inf; Xb[4, 120] <- -Inf; Xb[10, 151] <- NA; Xb[11, 151] <- Inf
  bad <- c(2, 30, 77, 100, 120, 151)
  expect_warning(
    ps <- pscrub(Xb, "PCA"), 
    "Removing 6 columns with at least one NA, NaN, or infinite value \\(out of 151\\)"
  )
  expect_identical(which(ps$mask == -1), as.integer(bad))
  expect_true(all(ps$mask[-bad] == 1))
  expect_equal(ps$measure, pscrub(X[, -bad], "PCA")$measure)
  # Integer and logical data
  Xi <- matrix(as.integer(round(X)), nrow(X)); Xi[2, 3] <- NA
  expect_identical(which(suppressWarnings(pscrub(Xi, "PCA"))$mask == -1), 3L)
})

test_that("the PCA from the cross-product is the SVD of the data", {
  X <- Dat1[seq(70), seq(800, 950)]
  ps <- pscrub(X, "PCA", kurt_quantile=0, full_PCA=TRUE)
  # Reference: SVD of the nuisance-regressed, centered and scaled data.
  Xp <- fMRItools::nuisance_regression(X, cbind(1, fMRItools::dct_bases(70, 4)))
  Xp <- fMRItools::scale_med(Xp)
  sv <- svd(Xp)
  # The data have rank 66: 70, less 5 for the nuisance regression, plus 1
  #   because centering on the medians adds a constant back to each column.
  q <- seq(66)
  expect_equal(ps$PCA$D[q], sv$d[q], tolerance=1e-8)
  expect_true(all(ps$PCA$D[-q] < 1e-6 * ps$PCA$D[1]))
  # Scores are equal up to the sign of each column.
  expect_equal(abs(colSums(ps$PCA$U[, q] * sv$u[, q])), rep(1, 66), tolerance=1e-8)
  expect_equal(crossprod(ps$PCA$U), diag(70), tolerance=1e-8, ignore_attr=TRUE)
  # Leverage from the first PCs
  psk <- pscrub(X, "PCA", kurt_quantile=0)
  k <- ncol(psk$PCA$U)
  expect_equal(psk$measure, rowSums(sv$u[, seq(k)]^2), tolerance=1e-8)
})

test_that("the number of above-average variance PCs is the same for PCA and ICA", {
  skip_if_not_installed("fastICA")
  X <- Dat1[seq(70), seq(800, 950)]
  # Reference: from the singular values of the processed data.
  Xp <- fMRItools::scale_med(fMRItools::nuisance_regression(X, cbind(1, fMRItools::dct_bases(70, 4))))
  d2 <- svd(Xp)$d^2
  k <- sum(d2 > mean(d2))
  expect_identical(ncol(pscrub(X, "PCA", PESEL=FALSE, kurt_quantile=0)$PCA$U), k)
  # ICA alone: only the eigenvalues are computed.
  expect_identical(ncol(pscrub(X, "ICA", PESEL=FALSE, kurt_quantile=0)$ICA$M), k)
  expect_equal(pscrub_multi(X, "ICA2")$PCA$nPCs_avgvar, k)
})

test_that("PCA directions are those of the SVD of the data", {
  X <- Dat1[seq(70), seq(800, 950)]
  Xp <- fMRItools::scale_med(fMRItools::nuisance_regression(X, cbind(1, fMRItools::dct_bases(70, 4))))
  sv <- svd(Xp)
  ps <- pscrub(X, "PCA", get_dirs=TRUE)
  k <- ncol(ps$PCA$U)
  expect_identical(names(ps$PCA)[1:3], c("U", "D", "V"))
  expect_identical(dim(ps$PCA$V), c(151L, k))
  # Orthonormal, and equal to the right singular vectors up to sign...
  expect_equal(crossprod(ps$PCA$V), diag(k), tolerance=1e-8, ignore_attr=TRUE)
  expect_equal(abs(colSums(ps$PCA$V * sv$v[, seq(k)])), rep(1, k), tolerance=1e-8)
  # ...with the same sign as the scores, so that the rank-k reconstruction matches.
  expect_equal(
    ps$PCA$U %*% diag(ps$PCA$D) %*% t(ps$PCA$V),
    sv$u[, seq(k)] %*% diag(sv$d[seq(k)]) %*% t(sv$v[, seq(k)]),
    tolerance=1e-8
  )
  # Same scores, leverage and flags with or without the directions.
  ps0 <- pscrub(X, "PCA")
  expect_equal(ps0$PCA$U, ps$PCA$U); expect_equal(ps0$measure, ps$measure)
  expect_identical(ps0$outlier_flag, ps$outlier_flag)
  # `full_PCA=TRUE` still returns all directions.
  psf <- pscrub(X, "PCA", get_dirs=TRUE, full_PCA=TRUE)
  expect_identical(dim(psf$PCA$V), c(151L, 70L))
  expect_equal(psf$measure, ps$measure, tolerance=1e-8)
  # Artifact images are unaffected by the signs.
  ai <- artifact_images(ps)
  expect_equal(ai$mean, sv$u[ai$idx, seq(k), drop=FALSE] %*% t(sv$v[, seq(k)]), tolerance=1e-8)
})

test_that("PESEL_nPCs matches pesel::pesel", {
  skip_if_not_installed("pesel")
  set.seed(1)
  dats <- list(
    Dat1 = Dat1[seq(70), seq(800, 950)],
    # Low-rank signal, with more columns than one block of 2000
    wide = matrix(rnorm(60*4500), 60) + matrix(rnorm(60*7), 60) %*% matrix(rnorm(7*4500), 7),
    noise = matrix(rnorm(40*300), 40),
    # More rows than columns
    tall = matrix(rnorm(300*40), 300) + matrix(rnorm(300*3), 300) %*% matrix(rnorm(3*40, sd=2), 3),
    square = matrix(rnorm(50*50), 50) + tcrossprod(rnorm(50), rnorm(50))
  )
  for (X in dats) {
    ref <- pesel::pesel(t(X), npc.max=ceiling(nrow(X)/2), method="homogenous")
    expect_equal(PESEL_nPCs(X), ref$nPCs)
    expect_equal(PESEL_nPCs(X, get_vals=TRUE), ref$vals, tolerance=1e-10)
  }
  expect_equal(PESEL_nPCs(dats$wide), 7)
  expect_equal(PESEL_nPCs(dats$tall), 3)
  expect_equal(PESEL_nPCs(dats$noise), 0)
  # `npc.max`
  ref <- pesel::pesel(t(dats$wide), npc.max=4, method="homogenous")
  expect_equal(PESEL_nPCs(dats$wide, npc.max=4), ref$nPCs)
  expect_length(PESEL_nPCs(dats$wide, npc.max=4, get_vals=TRUE), 5)
})

test_that("only the PCs which can be used are detrended", {
  X <- Dat1[seq(70), seq(800, 950)]
  ps <- pscrub(X, "PCA", comps_mean_dt=TRUE, comps_var_dt=TRUE)
  psf <- pscrub(X, "PCA", comps_mean_dt=TRUE, comps_var_dt=TRUE, full_PCA=TRUE)
  k <- ncol(ps$PCA$U)
  # All PCs are returned, but only the first k are detrended.
  expect_identical(dim(psf$PCA$U), c(70L, 70L))
  expect_identical(dim(psf$PCA$U_dt), c(70L, k))
  expect_length(psf$PCA$kurt_dt, k)
  expect_length(psf$PCA$highkurt_dt, k)
  # Same detrended PCs and results as without `full_PCA`.
  expect_equal(psf$PCA$U_dt, ps$PCA$U_dt, tolerance=1e-8)
  expect_equal(psf$measure, ps$measure, tolerance=1e-8)
  expect_identical(psf$outlier_flag, ps$outlier_flag)
})

test_that("leverage is the diagonal of the hat matrix", {
  set.seed(0)
  C <- matrix(rnorm(80*6), 80) %*% matrix(rnorm(36), 6) # correlated columns
  lev <- leverage(C)$meas
  H <- C %*% solve(crossprod(C)) %*% t(C)
  expect_equal(lev, diag(H), tolerance=1e-10)
  expect_equal(lev, diag(fMRItools::hat_matrix(C)), tolerance=1e-10)
  expect_equal(sum(lev), 6)
  expect_true(all(lev >= 0 & lev <= 1))
  # Rank-deficient: a repeated column adds nothing.
  expect_equal(leverage(cbind(C, C[, 1]))$meas, lev, tolerance=1e-10)
  # One component
  expect_equal(leverage(C[, 1, drop=FALSE])$meas, C[, 1]^2 / sum(C[, 1]^2), tolerance=1e-10)
  # Cutoff and flags
  out <- leverage(C, median_cutoff=2)
  expect_equal(out$cut, 2 * median(lev))
  expect_identical(out$flag, lev > 2 * median(lev))
  expect_named(leverage(C), "meas")
})

test_that("artifact_images works, without `use_dt`", {
  X <- Dat1[seq(70), seq(800, 950)]
  X[, 5] <- 1 # a constant column, which is masked out
  ps <- suppressWarnings(pscrub(X, "PCA", get_dirs=TRUE, comps_mean_dt=TRUE))
  ai <- artifact_images(ps)
  expect_named(ai, c("idx", "mean", "top"))
  expect_identical(ai$idx, which(ps$outlier_flag))
  expect_identical(dim(ai$mean), c(length(ai$idx), 151L))
  expect_identical(dim(ai$top), dim(ai$mean))
  # Masked location is NA; the others are the scores times the directions.
  expect_true(all(is.na(ai$mean[, 5])) && all(is.na(ai$top[, 5])))
  expect_equal(ai$mean[, -5], ps$PCA$U[ai$idx, , drop=FALSE] %*% t(ps$PCA$V))
  top1 <- which.max(abs(ps$PCA$U[ai$idx[1], ]))
  expect_equal(ai$top[1, -5], ps$PCA$V[, top1])
  # Chosen timepoints
  expect_identical(artifact_images(ps, idx=c(2, 9))$idx, c(2, 9))
  # The argument which had no effect is gone.
  expect_error(artifact_images(ps, use_dt=TRUE), "unused argument")
  # Needs directions
  expect_error(artifact_images(suppressWarnings(pscrub(X, "PCA"))), "get_dirs=TRUE")
})

test_that("plot labels can be set", {
  skip_if_not_installed("ggplot2"); skip_if_not_installed("cowplot")
  X <- Dat1[seq(70), seq(800, 950)]
  ps <- pscrub(X, "PCA")
  # Defaults
  p0 <- plot(ps)
  expect_s3_class(p0, "ggplot")
  expect_identical(p0$labels$y, "Leverage")
  expect_identical(p0$labels$x, "Index (Time Point)")
  expect_null(p0$labels$title)
  # `main`, `sub`, `xlab`, `ylab`. (`main` and `sub` errored; `ylab` was ignored.)
  p <- plot(ps, main="My title", sub="My subtitle", xlab="Volume", ylab="Lev.")
  expect_identical(p$labels$title, "My title")
  expect_identical(p$labels$subtitle, "My subtitle")
  expect_identical(p$labels$x, "Volume")
  expect_identical(p$labels$y, "Lev.")
  expect_silent(ggplot2::ggplot_build(p))
  # Other classes
  expect_identical(plot(DVARS(Dat1), ylab="DPD and ZD", main="A")$labels$y, "DPD and ZD")
  set.seed(0)
  fd <- FD(matrix(cumsum(rnorm(600, sd=.05)), 100))
  expect_identical(plot(fd)$labels$y, "FD")
  expect_identical(plot(fd, ylab="FD (mm)")$labels$y, "FD (mm)")
  # Very few timepoints
  expect_silent(ggplot2::ggplot_build(plot(FD(matrix(c(0, .1), 2, 6)))))
  expect_error(IDvols_plot(data.frame(a=1:5), geom="bar"), "`geom` must be")
})

test_that("the legend is shown when there are two measures", {
  skip_if_not_installed("ggplot2"); skip_if_not_installed("cowplot")
  legend_pos <- function(p){ p$theme$legend.position }
  dv <- DVARS(Dat1)
  # DPD and ZD
  expect_identical(legend_pos(plot(dv)), "right")
  expect_identical(legend_pos(plot(dv, legend.position="bottom")), "bottom")
  # One measure: no legend, as before.
  expect_identical(legend_pos(plot(DVARS(Dat1, cutoff_DPD=NULL))), "none")
  expect_identical(legend_pos(plot(pscrub(Dat1[seq(70), seq(800, 950)], "PCA"))), "none")
})

test_that("plot dispatches for pscrub_multi results", {
  skip_if_not_installed("ggplot2"); skip_if_not_installed("cowplot")
  X <- Dat1[seq(70), seq(800, 950)]
  psm <- pscrub_multi(X, c("PCA", "PCA_kurt"))
  expect_s3_class(psm, "IDvols_projection_multi")
  p <- plot(psm)
  expect_s3_class(p, "ggplot")
  expect_silent(b <- ggplot2::ggplot_build(p))
  # One point per timepoint and measure, and one cutoff line per measure.
  n_pts <- sum(vapply(b$data, function(d) if ("shape" %in% names(d)) nrow(d) else 0L, 0L))
  n_cut <- sum(vapply(b$data, function(d) if ("yintercept" %in% names(d)) nrow(d) else 0L, 0L))
  expect_equal(n_pts, 140)
  expect_equal(n_cut, 2)
  expect_identical(p$theme$legend.position, "right")
  expect_identical(plot(pscrub_multi(X, "PCA"))$theme$legend.position, "none")
})

test_that("summary and print give text, and do not plot", {
  X <- Dat1[seq(70), seq(800, 950)]
  X[, 5] <- 1; X[2, 9] <- NA
  ps <- suppressWarnings(pscrub(X, "PCA"))
  dv <- DVARS(Dat1)
  set.seed(0)
  fd <- FD(matrix(cumsum(rnorm(600, sd=.05)), 100))

  # No graphics device is opened by `summary` or `print`.
  graphics.off()
  s <- summary(ps)
  out <- capture.output(print(ps))
  out_dv <- capture.output(print(dv))
  out_fd <- capture.output(print(fd))
  expect_null(dev.list())

  # Projection scrubbing
  expect_s3_class(s, "summary.IDvols_projection")
  expect_identical(s$n_time, 70L)
  expect_equal(s$n_flagged[["Leverage"]], sum(ps$outlier_flag))
  expect_identical(s$flagged$Leverage, which(ps$outlier_flag))
  expect_equal(s$outlier_cutoff, ps$outlier_cutoff)
  expect_equal(unname(s$measure_summary[1, ]), unname(quantile(ps$measure, c(0, .25, .5, .75, 1))))
  expect_identical(s$mask, c(used=149L, missing=1L, constant=1L))
  expect_identical(capture.output(print(s)), out)
  expect_true(any(grepl("PROJECTION SCRUBBING", out)))
  expect_true(any(grepl(paste0(sum(ps$outlier_flag), " of 70 timepoints"), out)))
  expect_true(any(grepl("149 used; 1 masked for missing or infinite values; 1 masked for being constant", out)))
  # `print` returns its argument.
  capture.output(r <- print(ps))
  expect_identical(r, ps)

  # DVARS
  s_dv <- summary(dv)
  expect_s3_class(s_dv, "summary.IDvols_DVARS")
  expect_identical(rownames(s_dv$measure_summary), c("D", "DVARS", "DPD", "ZD"))
  expect_equal(s_dv$n_flagged, colSums(dv$outlier_flag))
  expect_identical(s_dv$flagged$Dual, which(dv$outlier_flag$Dual))
  expect_true(any(grepl("Flagged by Dual: 15 of 193 timepoints", out_dv)))
  expect_true(any(grepl("Outliers were not flagged", capture.output(print(DVARS(Dat1, cutoff_DPD=NULL, cutoff_ZD=NULL))))))

  # FD
  s_fd <- summary(fd)
  expect_s3_class(s_fd, "summary.IDvols_FD")
  expect_equal(s_fd$n_flagged[["FD"]], sum(fd$outlier_flag))
  expect_true(any(grepl("Units: +mm", out_fd)))
})

test_that("renamed functions are deprecated, and still work", {
  expect_warning(s <- flags_to_nuis_spikes(c(3, 7), 10), "flags2spikes", class="deprecatedWarning")
  expect_identical(s, flags2spikes(c(3, 7), 10))
  expect_warning(dv <- scrub(Dat1, "DVARS"), "IDvols", class="deprecatedWarning")
  expect_identical(dv, DVARS(Dat1))
  expect_identical(suppressWarnings(scrub(Dat1, "DVARS", cutoff_DPD=3)), IDvols(Dat1, "DVARS", cutoff_DPD=3))
})

# 4D data for the DVARS tests: `Dat1` placed at random voxels of a 10 x 10 x 50
#   volume, in order of voxel index. The other voxels are zero.
Dat1_4D <- function(){
  set.seed(4)
  mask <- array(FALSE, c(10, 10, 50))
  mask[sort(sample(length(mask), ncol(Dat1)))] <- TRUE
  arr <- array(0, c(dim(mask), nrow(Dat1)))
  arr[rep(mask, nrow(Dat1))] <- t(Dat1)
  list(arr=arr, mask=mask)
}

test_that("DVARS accepts 4D data, with or without a mask", {
  d4 <- Dat1_4D(); arr <- d4$arr; mask <- d4$mask
  dv <- DVARS(Dat1)
  dv0 <- DVARS(Dat1, normalize=FALSE)
  # Without a mask: the voxels which are not always zero. Normalization drops
  #   the always-zero voxels of `Dat1` too, so the result is the same.
  expect_equal(DVARS(arr), dv, tolerance=1e-12)
  # With a mask: exactly the voxels of `Dat1`, including its always-zero ones.
  #   These matter if `normalize=FALSE`, since they count in the mean over voxels.
  expect_identical(DVARS(arr, mask=mask), dv)
  expect_identical(DVARS(arr, mask=mask, normalize=FALSE), dv0)
  expect_false(isTRUE(all.equal(DVARS(arr, normalize=FALSE)$measure, dv0$measure)))
  # Numeric masks, and masks with a fourth dimension of length one.
  expect_identical(DVARS(arr, mask=mask*1), dv)
  expect_identical(DVARS(arr, mask=array(mask*2, c(dim(mask), 1))), dv)
  # A smaller mask: the same as subsetting the matrix.
  mask2 <- mask; mask2[,, 26:50] <- FALSE
  expect_identical(
    DVARS(arr, mask=mask2, normalize=FALSE),
    DVARS(Dat1[, mask2[mask]], normalize=FALSE)
  )
})

test_that("DVARS accepts NIFTI objects and files, with or without a mask", {
  skip_if_not_installed("RNifti")
  d4 <- Dat1_4D(); arr <- d4$arr; mask <- d4$mask
  dv <- DVARS(Dat1)
  nii <- RNifti::asNifti(arr); nii_mask <- RNifti::asNifti(mask*1)
  expect_equal(DVARS(nii), dv, tolerance=1e-12)
  expect_identical(DVARS(nii, mask=nii_mask), dv)
  expect_identical(DVARS(nii, mask=mask), dv)
  f <- tempfile(fileext=".nii.gz"); f_mask <- tempfile(fileext=".nii.gz")
  on.exit(unlink(c(f, f_mask)))
  RNifti::writeNifti(arr, f, datatype="double")
  RNifti::writeNifti(mask*1, f_mask, datatype="uint8")
  expect_equal(DVARS(f), dv, tolerance=1e-12)
  expect_identical(DVARS(f, mask=f_mask), dv)
  skip_if_not_installed("oro.nifti")
  expect_identical(DVARS(oro.nifti::nifti(arr), mask=oro.nifti::nifti(mask*1)), dv)
})

test_that("DVARS accepts a xifti object", {
  skip_if_not_installed("ciftiTools")
  xii <- ciftiTools::as.xifti(cortexL=t(Dat1))
  expect_identical(DVARS(xii), DVARS(Dat1))
})

test_that("DVARS checks `mask`", {
  d4 <- Dat1_4D(); arr <- d4$arr; mask <- d4$mask
  expect_error(DVARS(Dat1, mask=mask), "only be used with 4D data")
  expect_error(DVARS(arr, mask=mask[,, 1:49]), "10 x 10 x 50. `mask` has dimensions 10 x 10 x 49")
  expect_error(DVARS(arr, mask=as.vector(mask)), "same spatial dimensions")
  expect_error(DVARS(arr, mask=mask & FALSE), "`mask` is empty")
  mask_na <- mask*1; mask_na[1] <- NA
  expect_error(DVARS(arr, mask=mask_na), "`mask` has missing values")
  expect_error(DVARS(arr, mask="mask.txt"), "should be a NIFTI file")
  expect_error(DVARS("bold.dtseries.nii", mask=mask), "not a NIFTI file")
  # Missing data in a masked voxel.
  arr_na <- arr; arr_na[which(mask)[1]] <- NA
  expect_error(DVARS(arr_na, mask=mask), "1 column\\(s\\) with `NA` or `NaN`")
})

test_that("DVARS warns if `X` may be voxels by timepoints", {
  expect_no_warning(DVARS(Dat1))
  expect_warning(DVARS(t(Dat1), normalize=FALSE), "4675 rows \\(timepoints\\) and 193 columns.*use `t\\(X\\)`")
  expect_warning(DVARS(Dat1[, 1:193], normalize=FALSE), "193 rows \\(timepoints\\) and 193 columns")
})
