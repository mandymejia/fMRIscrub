test_that("pscrub works", {
  psx <- testthat::expect_warning(fMRIscrub:::pscrub_multi(
    Dat1,
    projection = c("ICA", "ICA_kurt"),
    ICA_method="R" # "all"
  ))
  fMRIscrub:::plot.IDvols_projection_multi(psx) # expect_warning w/ fusedPCA?

  # fusedPCA
  psx <- testthat::expect_warning(fMRIscrub:::pscrub_multi(
    Dat2,
    projection = c(
      #"fusedPCA",
      "ICA_kurt"
    ),
    kurt_quantile = .90,
    cutoff = 5,
    ICA_method="R",
    verbose = TRUE
  ))
  fMRIscrub:::plot.IDvols_projection_multi(psx, title = "My Plot")

  psx <- testthat::expect_warning(IDvols(Dat1, ICA_method="R"))
  print(psx)

  psx <- pscrub(
    Dat2[,Dat2[1,]!=0], "PCA", 1, center=FALSE, PESEL=FALSE, kurt_quantile=.8,
    full_PCA = TRUE, cutoff=5, ICA_method="R", verbose=TRUE
  )
  plot(psx)

  psx <- testthat::expect_warning(pscrub(Dat1, ICA_method="R"))

  psx <- testthat::expect_warning(pscrub(
    Dat1, nuisance=fMRItools::dct_bases(nrow(Dat1), 3),
    ICA_method="R"
  ))

  # psx <- testthat::expect_warning(pscrub(
  #   Dat2, projection="fusedPCA", nuisance=cbind(1, fMRItools::dct_bases(nrow(Dat2), 12)),
  #   comps_mean_dt=2, comps_var_dt=2, get_dirs=TRUE, get_outliers=FALSE
  # ))
  # plot(psx)
})

test_that("DVARS works", {
  dv <- DVARS(Dat1)
  plot(dv)

  dv <- DVARS(scale(Dat2[,Dat2[1,]!=0]), normalize=FALSE, cutoff_DPD=3, verbose=TRUE)
  plot(dv)
  testthat::expect_true(TRUE)
})

test_that("DVARS ZD and dual cutoff match Afyouni and Nichols", {
  # Reference: DVARSCalc.m in github.com/asoroosh/DVARS (commit f9f4c41), with
  #   TestMethod 'X2', MeanType 'median', VarType 'hIQR', TransPower 1/3, and
  #   the rule `Stat.pvals < 0.05/(T-1) & Stat.DeltapDvar > 5`.
  #   `Y` is T x N and centred. Quantiles: type=5, MATLAB's quantile().
  ref_DVARSCalc <- function(Y) {
    T_ <- nrow(Y)
    DVARS2 <- rowMeans(diff(Y)^2)
    Z <- DVARS2^(1/3)
    S <- 3 * median(Z)^2 * (quantile(Z, .5, type=5) - quantile(Z, .25, type=5)) / 1.349 * 2
    M <- median(DVARS2)
    c_ <- 2*M/S^2 * DVARS2; nu <- 2*M^2/S^2
    Pval <- pchisq(c_, nu, lower.tail=FALSE)
    Zs <- -qnorm(Pval)
    Zs0 <- (c_ - nu) / sqrt(2*nu)
    Zs[is.infinite(Zs)] <- Zs0[is.infinite(Zs)]
    DPD <- (DVARS2 - median(DVARS2)) / (4*mean(Y^2)) * 100
    list(ZD=unname(Zs), DPD=unname(DPD), flag=unname((Pval < .05/(T_-1)) & (DPD > 5)))
  }

  for (dat in list(Dat1, Dat2)) {
    T_ <- nrow(dat)
    dv <- DVARS(dat)
    # Normalization scales the data and removes zero voxels; neither changes ZD or DPD.
    ref <- ref_DVARSCalc(scale(dat[, apply(dat != 0, 2, any)], scale=FALSE))
    expect_equal(dv$outlier_cutoff[["ZD"]], qnorm(1 - .05/(T_-1)))
    expect_equal(dv$measure$ZD[-1], ref$ZD, tolerance=1e-8)
    expect_equal(dv$measure$DPD[-1], ref$DPD, tolerance=1e-8)
    expect_identical(dv$outlier_flag$Dual[-1], ref$flag)
    # ZD rises with DVARS.
    expect_identical(order(dv$measure$ZD[-1]), order(dv$measure$DVARS[-1]))
  }

  # Flags of DVARSCalc.m's rule on the same data. (Upstream's Python, whose
  #   quantiles are type 7, also flags volume 90 of Dat1 and 109 of Dat2.)
  expect_equal(
    which(DVARS(Dat1)$outlier_flag$Dual),
    c(59:62, 132:134, 139:142, 149:152)
  )
  expect_equal(which(DVARS(Dat2)$outlier_flag$Dual), c(40))

  # Spikes are flagged at both of their DVARS values, and nothing else is.
  set.seed(0)
  Y <- matrix(rnorm(300*2000), 300)
  Y[c(100, 200), ] <- Y[c(100, 200), ] + 1
  dv <- DVARS(Y, normalize=FALSE)
  expect_equal(which(dv$outlier_flag$Dual), c(100, 101, 200, 201))

  # Very large spikes: the p-value underflows, and ZD falls back to the
  #   normal approximation, which is finite and positive.
  Y[150, ] <- Y[150, ] + 50
  dv <- DVARS(Y, normalize=FALSE)
  expect_true(all(is.finite(dv$measure$ZD)))
  expect_true(all(dv$measure$ZD[c(150, 151)] > 30))
  expect_true(all(dv$outlier_flag$Dual[c(150, 151)]))
})

# test_that("ciftiTools-related functions work", {
#   if (is.null(ciftiTools.getOption("wb_path"))) {
#     skip("Connectome Workbench is not available.")
#   }
#
#   cii_fname <- "../../Data/MSC/MSC.6k.dtseries.nii"
#   if (!file.exists(cii_fname)) {
#     skip("Could not find the CIFTI file.")
#   }
#
#   psx <- pscrub(ciftiTools::read_xifti(cii_fname, brainstructures="left"), ICA_method="R")
#   plot(psx)
#   psx2 <- pscrub(t(as.matrix(
#     ciftiTools::read_xifti(cii_fname, brainstructures="left")
#   )), ICA_method="R")
#   testthat::expect_equal(psx$measure, psx2$measure)
#
#   dv <- DVARS(ciftiTools::read_xifti(cii_fname, brainstructures="right"))
#   plot(dv)
#   dv <- scrub_xifti(cii_fname, "DVARS", c("left", "right"))
#   print(dv)
# })

test_that("Miscellaneous functions work", {
  testthat::expect_warning(summary(pscrub(fMRItools::fsl_bptf(Dat2), ICA_method="R")))
})
