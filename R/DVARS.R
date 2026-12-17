#' Estimate SD robustly using the half IQR
#' 
#' Estimates standard deviation robustly using the half IQR (and power trans.).
#'  Used to measure DVARS in Afyouni and Nichols, 2018. 
#'
#' @param x Numeric vector of data to estimate standard deviation for. 
#' @param d The scalar power transformation parameter. \eqn{w = x^{1/d}} is
#'  computed to obtain \eqn{w \sim N(\mu_w, \sigma_w^2)}.
#'
#' Quantiles use \code{type=5}, the definition of MATLAB's \code{quantile()},
#'  to match \code{DVARSCalc.m} of Afyouni and Nichols. (Their Python code uses
#'  \code{numpy.percentile}, which is R's default \code{type=7}.)
#' 
#' @importFrom stats quantile median
#' 
#' @return Scalar for the robust estimate of standard deviation.
#' 
#' @keywords internal
#' 
sd_hIQR <- function(x, d=1){
  w <- x^(1/d) # Power trans.: w~N(mu_w, sigma_w^2)
  # hIQR. type=5 is MATLAB's quantile(), as in DVARSCalc.m.
  sd <- (quantile(w, .5, type=5) - quantile(w, .25, type=5)) / (1.349/2)
  out <- (d * median(w)^(d - 1)) * sd # Delta method
  # In the paper, the above formula incorrectly has d^2 instead of d.
  # The code on github correctly uses d.
  return(as.numeric(out))
}

#' DVARS
#' 
#' Computes the DSE decomposition and DVARS-related statistics. Based on code
#'  from github.com/asoroosh/DVARS .
#'
#' @param X a \eqn{T} by \eqn{N} numeric matrix representing an fMRI run. There should
#'  not be any missing data (\code{NA} or \code{NaN}). There should be fewer
#'  timepoints than voxels or vertices: a warning is given if \eqn{T \ge N},
#'  since \code{X} may then be \eqn{N} by \eqn{T} by mistake.
#'
#'  Can also be a \code{"xifti"} object, a 4D array, a \code{"niftiImage"}
#'  (\code{RNifti}) or \code{"nifti"} (\code{oro.nifti}) object, or a file
#'  path to a CIFTI, NIFTI or GIFTI: any input for
#'  \code{\link[fMRItools]{as.matrix_ifti}}. 4D (NIFTI) data are converted to
#'  a \eqn{T} by \eqn{N} matrix of the voxels in \code{mask}, or, without a
#'  \code{mask}, of the voxels which are not always zero or missing.
#' @param normalize Normalize the data? Default: \code{TRUE}. Normalization removes 
#'  constant-zero voxels, scales by 100 / the median of the mean image, and 
#'  then centers each voxel on its mean. So the data must not have been 
#'  centered already: an error will occur if the median of the mean image is
#'  zero or negative. For centered data use \code{normalize=FALSE}.
#'
#'  To replicate Afyouni and Nichols' procedure for the HCP MPP data, since the
#'  HCP scans are already normalized to 10,000, just divide the data by 100 and
#'  center the voxels on their means:
#'
#'  \code{Y <- Y/100; DVARS(t(Y - apply(Y, 1, mean)))} where \code{Y} is the 
#'  \eqn{V} by \eqn{T} data matrix.
#' 
#'  Note that while voxel centering doesn't affect DVARS, it does affect
#'  DPD and ZD.
# @param cutoff_DVARS
#' @param cutoff_DPD,cutoff_ZD Numeric outlier cutoffs. Timepoints
#'  exceeding these cutoffs will be flagged as outliers. Either can be 
#'  \code{NULL} to not flag outliers with that measure. The defaults are
#'  those of Afyouni and Nichols: \code{DPD > 5} (practical significance), and
#'  \code{ZD > qnorm(1 - .05/(T-1))} (statistical significance), where
#'  \eqn{T} is the number of timepoints. The latter is a one-sided test at
#'  \eqn{\alpha = 0.05} with a Bonferroni correction over the \eqn{T-1} DVARS
#'  values. It is the same as their rule
#'  \code{Stat.pvals < 0.05/(T-1)}, because \code{ZD} is
#'  \code{-qnorm(p)} for the upper-tail p-value \code{p}.
#' @param verbose Should occasional updates be printed? Default is \code{FALSE}.
#' @param mask For 4D (NIFTI) data only: the voxels to use. A 3D logical or
#'  numeric array with the same spatial dimensions as \code{X} (the first three
#'  of \code{dim(X)}), a NIFTI object, or a NIFTI file path. Numeric masks are
#'  \code{TRUE} where nonzero. Default: \code{NULL}, to use the voxels which are
#'  not always zero or missing. Any voxel in \code{mask} with missing data
#'  causes an error, as for \code{X}.
#'
#' @return A \code{"IDvols_DVARS"} object, i.e. a list with components
#' \describe{
#'  \item{measure}{
#'    A data.frame with \eqn{T} rows and these columns:
#'    \describe{
#'      \item{D}{The mean over voxels of the squared half difference between each volume and the one before.}
#'      \item{DVARS}{The root mean square of the difference between each volume and the one before: \eqn{2 \sqrt{D}}.}
#'      \item{DPD}{"Delta percent D-var": the excess of \eqn{D} over its median, as a percent of the mean over the run of the mean square of the volumes.}
#'      \item{ZD}{A z-score for DVARS, which is positive for high DVARS. It is the standard Normal quantile with the same upper-tail p-value as \eqn{DVARS^2} has under its null scaled chi-square distribution.}
#'    }
#'    Each measure compares a volume to the one before, so the first row is
#'    for the difference between the first and second volumes and so on. The
#'    first row is filled with zeroes.
#'  }
#'  \item{measure_info}{\code{c(type="DVARS")}}
#'  \item{outlier_cutoff}{A named numeric vector of the cutoffs which were used: \code{DPD} and/or \code{ZD}. Omitted if both cutoffs are \code{NULL}.}
#'  \item{outlier_flag}{A logical data.frame with \eqn{T} rows, where \code{TRUE} indicates suspected outlier presence. There is a column for each cutoff, and if both cutoffs were used, a column \code{Dual} which is \code{TRUE} where both \code{DPD} and \code{ZD} exceed their cutoffs: the "dual" cutoff recommended by Afyouni and Nichols. Omitted if both cutoffs are \code{NULL}.}
#' }
#' @export
#' @importFrom stats median pchisq qnorm
#' @importFrom fMRItools as.matrix_ifti
#' 
#' @section References:
#'  \itemize{
#'    \item{Afyouni, S. & Nichols, T. E. Insight and inference for DVARS. NeuroImage 172, 291-312 (2018).}
#' }
#' 
DVARS <- function(
  X, normalize=TRUE,
  cutoff_DPD=5,
  cutoff_ZD=-qnorm(.05 / (nrow(as.matrix_ifti(X)) - 1)),
  verbose=FALSE, mask=NULL){

  cutoff_DVARS <- NULL

  # (`X` becomes a matrix here, before the default `cutoff_ZD` is evaluated.)
  if (is.null(mask)) {
    X <- as.matrix_ifti(X, verbose=verbose)
  } else {
    X <- mask_4D(X, mask)
  }
  T_ <- nrow(X); N_ <- ncol(X)
  if (T_ >= N_) {
    warning(
      "`X` has ", T_, " rows (timepoints) and ", N_, " columns (voxels or ",
      "vertices). There should be fewer timepoints than voxels: if `X` is ",
      "voxels by timepoints, use `t(X)`."
    )
  }
  if (anyNA(X)) {
    stop(
      "`X` has ", sum(colSums(is.na(X)) > 0), " column(s) with `NA` or `NaN` ",
      "values. DVARS does not allow missing data: remove these columns first."
    )
  }

  cutoff <- list(DVARS=cutoff_DVARS, DPD=cutoff_DPD, ZD=cutoff_ZD)

  # Work on blocks of columns, so that no copy of the whole of `X` is made.
  col_blocks <- function(cols){ split(cols, ceiling(seq_along(cols) / 2000)) }
  cols <- seq(N_)
  X_mean <- NULL; X_scale <- 1

  if (normalize) {
    # Normalization procedure from original DVARS paper and code.
    # Remove voxels of zeros (assume no NaNs or NAs)
    bad <- unlist(lapply(col_blocks(cols), function(cc){
      colSums(X[, cc, drop=FALSE] != 0) == 0
    }), use.names=FALSE)
    if(any(bad)){
      if(verbose){ print(paste0('Zero voxels removed: ', sum(bad))) }
      cols <- cols[!bad]
      N_ <- length(cols)
    }

    # Scale the entire image so that the median average of the voxels is 100.
    X_mean <- colMeans(X)
    X_med <- median(X_mean[cols])
    if (X_med <= sqrt(.Machine$double.eps) * max(abs(range(X)))) {
      stop(
        "`normalize=TRUE` scales the data by the median of the mean image, ",
        "but that is ", signif(X_med, 3), ", which is zero or negative ",
        "relative to the scale of the data. The data seem to be centered ",
        "already. Use `normalize=FALSE`, or provide data which have not been ",
        "centered."
      )
    }
    X_scale <- 100 / X_med
    # Then center each voxel on its mean. Both are done block by block, below.
  }

  # compute D/DVARS
  # `A` is the mean square of each volume; only its mean is needed.
  # `D` is the mean square of each half difference between volumes.
  #
  # For reference, the original computation, on the whole (normalized) `X`.
  #   The code below gives the same `D`, and `A_mean == mean(A)`, but works on
  #   blocks of columns so that these full-size matrices are not made.
  #
  # A_3D <- X^2
  # Diff <- X[2:T_,] - X[1:(T_-1),]
  # D_3D <- (Diff^2)/4
  # A <- apply(A_3D, 1, mean)
  # D <- apply(D_3D, 1, mean)
  #
  A_sum <- 0; D_sum <- numeric(T_ - 1)
  for (cc in col_blocks(cols)) {
    Xcc <- X[, cc, drop=FALSE]
    if (normalize) { Xcc <- (Xcc - rep(X_mean[cc], each=T_)) * X_scale }
    A_sum <- A_sum + sum(Xcc^2)
    D_sum <- D_sum + rowSums((Xcc[-1,,drop=FALSE] - Xcc[-T_,,drop=FALSE])^2)
  }
  rm(X, Xcc)
  A_mean <- A_sum / (T_ * N_)
  D <- D_sum / N_ / 4
  DVARS_ <- 2*sqrt(D) # == sqrt(apply(Diff^2, 1, mean))

  # compute DPD
  DPD <- (D - median(D))/A_mean * 100

  # compute z-scores based on X^2 dist.
  DV2 <- 4*D # == DVARS^2
  mu_0 <- median(DV2) # pg 305
  sigma_0 <- sd_hIQR(DV2, d=3) # pg 305: cube root power trans
  v <- 2*mu_0^2/sigma_0^2
  X2 <- v/mu_0 * DV2 # pg 298: ~X^2(v=2*mu_0^2/sigma_0^2)
  # Upper-tail p-value: small when DVARS is high.
  #   (`Pval = chi2cdf(X, nu, 'upper')` in DVARSCalc.m.)
  P <- pchisq(X2, v, lower.tail=FALSE)
  # Z-score that rises with DVARS: the normal quantile with the same
  #   upper-tail p-value. (`NDVARS_X2 = -norminv(Pval)` in DVARSCalc.m.)
  ZD <- -qnorm(P)
  # Where P is 0 or 1 to machine precision, the z-score is infinite. There,
  #   use the normal approximation to the chi-square, (X - v)/sqrt(2v), which
  #   equals (DV2 - mu_0)/sigma_0. (`NDVARS_X20`, used only for the infs.)
  ZD_inf <- is.infinite(ZD)
  ZD[ZD_inf] <- ((X2 - v) / sqrt(2*v))[ZD_inf]

  out <- list(
    measure = data.frame(D=c(0,D), DVARS=c(0,DVARS_), DPD=c(0,DPD), ZD=c(0,ZD)),
    measure_info = setNames("DVARS", "type")
  )

  cutoff <- cutoff[!vapply(cutoff, is.null, FALSE)]
  if (length(cutoff) > 0) {
    cutoff <- setNames(as.numeric(cutoff), names(cutoff))
    out$outlier_cutoff <- cutoff
    out$outlier_flag <- out$measure[, names(cutoff), drop=FALSE]
    for (dd in seq(ncol(out$outlier_flag))) {
      out$outlier_flag[,dd] <- out$outlier_flag[,dd] > cutoff[colnames(out$outlier_flag)[dd]]
    }
    if (all(c("DPD", "ZD") %in% colnames(out$outlier_flag))) {
      out$outlier_flag$Dual <- out$outlier_flag$DPD & out$outlier_flag$ZD
    }
  }

  structure(out, class="IDvols_DVARS")
}

#' Mask 4D data
#'
#' Converts 4D (NIFTI) data to a \eqn{T} by \eqn{N} matrix of the voxels in
#'  a mask.
#'
#' @param X A 4D array, a NIFTI object, or a NIFTI file path.
#' @param mask A 3D logical or numeric array with the same spatial dimensions
#'  as \code{X}, a NIFTI object, or a NIFTI file path. Numeric masks are
#'  \code{TRUE} where nonzero.
#'
#' @importFrom fMRItools read_nifti
#' @return The \eqn{T} by \eqn{N} data matrix, with the in-mask voxels in
#'  the order of their (column-major) array index.
#'
#' @keywords internal
#'
mask_4D <- function(X, mask){
  is_fname <- function(x){ is.character(x) && length(x)==1 }
  is_nii_fname <- function(x){
    grepl("\\.nii(\\.gz)?$", x) && !grepl("\\.d[a-z]+\\.nii$", x)
  }

  if (is_fname(X)) {
    if (!is_nii_fname(X)) {
      stop("`mask` can only be used with 4D data, but `X` is not a NIFTI file.")
    }
    X <- read_nifti(X)
  }
  if (is_fname(mask)) {
    if (!is_nii_fname(mask)) { stop("`mask` should be a NIFTI file, if a file path.") }
    mask <- read_nifti(mask)
  }
  # `oro.nifti` objects are S4 objects which hold the array in `.Data`.
  if (isS4(X)) { X <- X@.Data }
  if (isS4(mask)) { mask <- mask@.Data }

  if (!is.numeric(X) || length(dim(X)) != 4) {
    stop(
      "`mask` can only be used with 4D data: a 4D array, a NIFTI object, or a ",
      "NIFTI file path. `X` has ", length(dim(X)), " dimensions."
    )
  }
  dm <- dim(mask)
  # A 3D mask may be stored with a fourth dimension of length one.
  if (length(dm)==4 && dm[4]==1) { dm <- dm[seq(3)] }
  if (!(is.logical(mask) || is.numeric(mask)) || length(dm) != 3 ||
    any(dm != dim(X)[seq(3)])) {
    stop(
      "`mask` should be a 3D array with the same spatial dimensions as `X`, ",
      paste(dim(X)[seq(3)], collapse=" x "), ". ",
      if (length(dm) > 0) {
        paste0("`mask` has dimensions ", paste(dm, collapse=" x "), ".")
      } else {
        "`mask` has no dimensions."
      }
    )
  }
  if (anyNA(mask)) { stop("`mask` has missing values.") }
  mask <- as.vector(mask != 0)
  if (!any(mask)) { stop("`mask` is empty.") }

  T_ <- dim(X)[4]
  t(matrix(X[rep(mask, T_)], ncol=T_))
}
