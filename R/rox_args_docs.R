#' pscrub
#' 
#' @param X Wide numeric data matrix (\eqn{T} observations by \eqn{V} variables, 
#'  \eqn{T << V}). If \code{X} represents an fMRI run, \eqn{T} should be the 
#'  number of timepoints and \eqn{V} should be the number of vertices/voxels. 
#'  Projection scrubbing will measure the outlyingness of each row in \code{X}.
#' 
#'  Can also be a \code{"xifti"} object, a 4D array, or a file path to a 
#'  CIFTI, NIFTI or GIFTI: any input for 
#'  \code{\link[fMRItools]{as.matrix_ifti}}.
#' 
#'  Columns with a missing (\code{NA} or \code{NaN}) or infinite value, 
#'  constant columns, and (if \code{scale}) columns with a median absolute 
#'  deviation of zero are removed, with a warning. See \code{mask} in the 
#'  returned object.
#' @param nuisance Nuisance signals to regress from each column of \code{X}. 
#'  Should be specified as a design matrix: a \eqn{T} by \eqn{N} numeric matrix
#'  where \eqn{N} represents the number of nuisance signals. Or can be "DCT4"
#'  (default), which will create a matrix with a constant column (the intercept 
#'  term) and four DCT bases. This default nuisance regression will have the 
#'  effect of demeaning and detrending the data by removing low-frequency 
#'  components. To not perform any nuisance regression set this argument to 
#'  \code{NULL}, \code{0}, or \code{FALSE}. The regression is done with 
#'  \code{\link[fMRItools]{nuisance_regression}}, and the DCT bases are from 
#'  \code{\link[fMRItools]{dct_bases}}. If the design matrix has no intercept
#'  column, a warning is given if any column of \code{X} is not centered.
#' 
#'  Detrending is highly recommended for time-series data, especially if there 
#'  are many time points or evolving circumstances affecting the data. Additionally,
#'  if kurtosis is being used to select the projection directions, trends can 
#'  induce positive or negative kurtosis, contaminating the connection between 
#'  high kurtosis and outlier presence. Detrending should not be used with 
#'  non-time-series data because the observations are not temporally related.
#' 
#'  Additional nuisance regressors can be specified like so:
#'  \code{cbind(1, fMRItools::dct_bases(nrow(x), 4), more_nuisance)}.
#' @param center,scale Center the columns of the data by their medians, and scale the
#'  columns of the data by their median absolute deviations (MADs)? Default: \code{TRUE}. 
#'  Centering is necessary for computing the projections, so if \code{center} is
#'  \code{FALSE}, the data must already be centered. Columns with a MAD of zero
#'  (those with one value at more than half of their observations) cannot be 
#'  scaled, so they are removed.
#' 
#'  Note that centering and scaling occur after nuisance regression, so even if
#'  \code{center} is \code{FALSE}, the data will be centered on the means if
#'  the nuisance regression included an intercept term, as it does by default.
#' @param comps_mean_dt,comps_var_dt Stabilize the mean and variance of each
#'  projection component's timecourse prior to computing kurtosis and leverage?
#'  These arguments should be \code{TRUE}, \code{FALSE} (default), or the number
#'  of DCT bases to use for detrending (\code{TRUE} will use 4). 
#'  Note that these arguments affect the projection components and not the data
#'  itself. Also, if variance-stabilizing but not mean-stabilizing, 
#'  the components must already be expected to be mean-stabilized, for example 
#'  if the data was rigorously detrended; otherwise, the results will be invalid.
#' 
#'  Slow-moving mean and variance patterns in the components will interfere with
#'  the roles of kurtosis and leverage in identifying outliers. While 
#'  \code{nuisance} can be used to detrend the data, this nuisance regression is
#'  estimated \emph{non-robustly}, since a robust model takes too long to estimate  
#'  at each data location. On the other hand, \code{comps_mean_dt} and
#'  \code{comps_var_dt} can be used to apply a \emph{robust} nuisance regression at each
#'  component, since there are much fewer components than original data locations.
#'  Thus, even if the data has been detrended with \code{nuisance} it may be
#'  helpful to detrend the components with \code{comps_mean_dt}; furthermore,
#'  the data nuisance regression does not address the potential existence of variance
#'  patterns in the components. 
#' 
#'  Overall, for fMRI we recommend enabling \code{comps_mean_dt} and \code{comps_var_dt}
#'  unless the data has been cleaned not only with a high-pass filter like 
#'  DCT nuisance regression, but also with anatomical CompCor 
#'  (\code{\link[fMRItools]{CompCor}}), ICA-FIX, or
#'  a similar data-driven strategy that takes into account common sources of
#'  artifactual mean and variance trends such as motion and physiological cycles.
#' @param kurt_quantile What quantile cutoff should be used to select the
#'  components? Default: \code{0.99}. Use \code{0} to select all high-variance
#'  components regardless of kurtosis value. Must be at least 0 and less than 1.
#' 
#'  We model each component as a length \eqn{T} vector of Normal iid random variables, 
#'  for which the distribution of kurtosis values can be approximated. The
#'  quantile is estimated based on this distribution: see 
#'  \code{\link{high_kurtosis}}. 
#' 
#'  If no component has kurtosis above the quantile, no observations are 
#'  flagged: leverage is zero for every observation and the cutoff is 
#'  \code{NA}. The exception is the PCA projection without component 
#'  detrending, which then uses the PC with the highest kurtosis.
# @param fusedPCA_kwargs Arguments to \code{\link{fusedPCA}} in list form. Valid
#  entries are:
#  
#  \describe{
#    \item{lambda}{Trend-filtering parameter. Default: \code{5}.}
#    \item{niter_max}{Maximum number of iterations. Default: \code{1000}.}
#    \item{TOL}{Convergence tolerance parameter. Default: \code{1e-8}.}
#    \item{verbose}{Print updates? Default: \code{FALSE}.}
#  }
#' @param get_dirs Should the projection directions be returned? This is the 
#'  \eqn{V} matrix in PCA and \eqn{S} matrix in ICA. The default is \code{FALSE}
#'  to save memory. However, \code{get_dirs==TRUE} is required for \code{\link{artifact_images}}.
#' @param full_PCA Only applies to the PCA projection. Return the full SVD? 
#'  Default: \code{FALSE} (return only the high-variance components). If
#'  \code{TRUE} and \code{get_dirs}, the SVD of the whole data matrix is 
#'  computed, which takes much more time and memory for large data.
#' @param get_outliers Should outliers be flagged based on \code{cutoff}? Default: \code{TRUE}.
#' @param cutoff Median leverage cutoff value: observations with leverage 
#'  greater than \code{cutoff} times the median leverage are flagged. Any 
#'  positive number. Default: \code{4}.
#' @param verbose Should occasional updates be printed? Default: \code{FALSE}.
#' @param seed Set a seed right before each step which uses random numbers?
#'  These are the ICA (\code{fastICA::fastICA}), and the simulation of the 
#'  kurtosis cutoff if \code{kurt_quantile} is not \code{0.99} and 
#'  \eqn{T < 1000}. If \code{NULL}, do not set a seed. If numeric 
#'  (default: \code{0}), will use as the seed. (The robust regressions for
#'  \code{comps_mean_dt} and \code{comps_var_dt} always use a seed of 0.) The
#'  state of the random number generator is restored afterward, so the 
#'  caller's stream of random numbers is not affected.
#' @param ICA_method The \code{method} argument to \code{fastICA::fastICA}: 
#'  \code{"C"} to use C code with BLAS (default), or \code{"R"} to use R code.
#'  ICA requires the \code{fastICA} package.
#'
#' @name pscrub_Params
#' @keywords internal
NULL
