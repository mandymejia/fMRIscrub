#' Projection scrubbing
#' 
#' Projection scrubbing is a data-driven method for identifying artifact-contaminated
#'  volumes in fMRI. It works by identifying component 
#'  directions in the data likely to represent patterns of burst noise, and then computing a 
#'  composite measure of outlyingness based on leverage within these directions, 
#'  at each volume. The projection can be PCA or ICA.
#'  Projection scrubbing can also be used for other outlier detection tasks involving 
#'  high-dimensional data.
#' 
#'  Refer to the projection scrubbing vignette for a demonstration and an
#'  outline of the algorithm:
#'  \url{https://github.com/mandymejia/fMRIscrub/blob/master/vignettes/projection_scrubbing.rmd}
#' 
#'  The steps are: columns of \code{X} with missing or infinite values, or 
#'  which are constant, are masked out; \code{nuisance} is regressed from each
#'  column; the columns are centered and scaled; the number of components is
#'  selected and the PCA or ICA is computed; optionally, the components are 
#'  detrended; the components of high kurtosis are selected; and leverage is
#'  computed and thresholded.
#' 
#' @section References:
#'  \itemize{
#'    \item{Mejia, A. F., Nebel, M. B., Eloyan, A., Caffo, B. & Lindquist, M. A. PCA leverage: outlier detection for high-dimensional functional magnetic resonance imaging data. Biostatistics 18, 521-536 (2017).}
#'    \item{Pham, D. D., McDonald, D. J., Ding, L., Nebel, M. B. & Mejia, A. F. Less is more: balancing noise reduction and data retention in fMRI with data-driven scrubbing. NeuroImage 270, 119972 (2023).}
#'    \item{Sobczyk, P., Bogdan, M. & Josse, J. Bayesian dimensionality reduction with PCA using penalized semi-integrated likelihood. Journal of Computational and Graphical Statistics 26, 826-839 (2017).}
#'  }
#' 
#' @inheritParams pscrub_Params
#' @param projection One of the following: \code{"ICA"} (default) or \code{"PCA"}.
#  or \code{"fusedPCA"}.
# @param R_true The \eqn{T} by \eqn{T} correlation matrix, if known. Used for the bootstrap
#  robust distance measure.
#' @param PESEL Use PESEL (Sobczyk and others, 2017) to select the number of 
#'  components? Default: \code{TRUE}. Otherwise, use the number of principal
#'  components with above-average variance. PESEL is computed as in 
#'  \code{pesel::pesel(t(X), npc.max=ceiling(T/2), method="homogenous")}, where
#'  \code{X} is the data after nuisance regression, centering and scaling. If 
#'  it estimates fewer than two components, two are used, with a warning.
#' @return A \code{"IDvols_projection"} object, i.e. a list with components
#' \describe{
#'  \item{measure}{A length \eqn{T} numeric vector of leverage values. All zero if components were to be selected by kurtosis and none had high kurtosis (see \code{kurt_quantile}).}
#'  \item{measure_info}{A named character vector describing the measure: \code{name} (e.g. \code{"ICA_kurt"}; a \code{2} is added to the projection if \code{PESEL} is \code{FALSE}, and \code{_kurt} if \code{kurt_quantile} is not 0), \code{type} (\code{"Leverage"}), \code{projection}, \code{PESEL}, \code{kurt} (were the components selected by kurtosis?), \code{comps_mean_dt}, and \code{comps_var_dt}.}
#'  \item{outlier_cutoff}{The numeric outlier cutoff value (\code{cutoff} times the median leverage), or \code{NA} if no component had high kurtosis. Omitted if \code{get_outliers} is \code{FALSE}.}
#'  \item{outlier_flag}{A length \eqn{T} logical vector where \code{TRUE} indicates where leverage exceeds the cutoff, signaling suspected outlier presence. Omitted if \code{get_outliers} is \code{FALSE}.}
#'  \item{mask}{
#'    A length \eqn{V} numeric vector corresponding to the data locations (columns) in \code{X}. Each value indicates whether the location was masked:
#'    \describe{
#'      \item{1}{The data location was not masked out.}
#'      \item{-1}{The data location was masked out, because it had at least one \code{NA}, \code{NaN} or infinite value.}
#'      \item{-2}{The data location was masked out, because it was constant, or (if \code{scale}) because its median absolute deviation was zero.}
#'    }
#'  }
#'  \item{PCA}{
#'    If PCA was used, this will be a list with components:
#'    \describe{
#'      \item{U}{The \eqn{T} by \eqn{Q} PC score matrix.}
#'      \item{D}{The singular value of each PC.}
#'      \item{V}{The \eqn{V_{in-mask}} by \eqn{Q} PC directions matrix, where \eqn{V_{in-mask}} is the number of data locations not masked out. Included only if \code{get_dirs}.}
#'      \item{kurt}{The length \eqn{Q} numeric vector giving the kurtosis of each PC. Included only if \code{kurt_quantile} is not 0.}
#'      \item{highkurt}{The length \eqn{Q} logical vector indicating the PCs of high kurtosis. Included only if \code{kurt_quantile} is not 0.}
#'      \item{U_dt}{The detrended PC scores. Included only if the components were mean- or variance-detrended.}
#'      \item{kurt_dt}{The kurtosis of each detrended PC. Included only if the components were mean- or variance-detrended.}
#'      \item{highkurt_dt}{Logical vector indicating the detrended PCs of high kurtosis. Included only if the components were mean- or variance-detrended.}
#'    }
#'    where \eqn{Q} is the number of PCs selected by PESEL, or of above-average
#'    variance if \code{PESEL} is \code{FALSE}. If \code{full_PCA}, \code{U}, 
#'    \code{D} and \code{V} have all \eqn{T} PCs instead, and the other entries
#'    are for the first \eqn{Q} of them.
#' 
#'    If the components were detrended, the detrended ones are used to select
#'    components by kurtosis and to compute leverage. 
#' 
#'    The sign of each PC is arbitrary.
#'  }
#'  \item{ICA}{
#'    If ICA was used, this will be a list with components:
#'    \describe{
#'      \item{S}{The \eqn{V_{in-mask}} by \eqn{Q} source signals matrix. Included only if \code{get_dirs}.} 
#'      \item{M}{The \eqn{T} by \eqn{Q} mixing matrix.}
#'      \item{kurt}{The length \eqn{Q} numeric vector giving the kurtosis of each column of \code{M}. Included only if \code{kurt_quantile} is not 0.}
#'      \item{highkurt}{The length \eqn{Q} logical vector indicating the columns of \code{M} of high kurtosis. Included only if \code{kurt_quantile} is not 0.}
#'      \item{M_dt}{The detrended columns of \code{M}. Included only if the components were mean- or variance-detrended.}
#'      \item{kurt_dt}{The kurtosis of each column of \code{M_dt}. Included only if the components were mean- or variance-detrended.}
#'      \item{highkurt_dt}{Logical vector indicating the columns of \code{M_dt} of high kurtosis. Included only if the components were mean- or variance-detrended.}
#'    }
#'  }
#' }
#' 
#'  The object has \code{plot}, \code{summary} and \code{print} methods.
#'
#' @importFrom fMRItools is_1
#' @export
#'
#' @examples
#' if (requireNamespace("fastICA", quietly=TRUE)) {
#'   psx = pscrub(Dat1[seq(70),seq(800,950)], ICA_method="R")
#'   psx
#' }
#' 
#' # PCA does not need the `fastICA` package.
#' psx = pscrub(Dat1[seq(70),seq(800,950)], projection="PCA")
#' which(psx$outlier_flag)
pscrub = function(
  X, projection=c(
    "ICA", 
    #"fusedPCA", 
    "PCA"
  ), 
  nuisance="DCT4",
  center=TRUE, scale=TRUE, comps_mean_dt=FALSE, comps_var_dt=FALSE,
  PESEL=TRUE, kurt_quantile=.99, 
  #fusedPCA_kwargs=NULL, 
  get_dirs=FALSE, full_PCA=FALSE,
  get_outliers=TRUE, cutoff=4, seed=0, ICA_method=c("C", "R"),
  verbose=FALSE){
  
  projection <- match.arg(projection, c(
    "ICA", 
    #"fusedPCA", 
    "PCA"
  ))
  stopifnot(is_1(PESEL, "logical"))
  if (!(is_1(kurt_quantile, "numeric") && kurt_quantile >= 0 && kurt_quantile < 1)) {
    stop("`kurt_quantile` must be a number at least 0 and less than 1.")
  }
  projection <- projection_name(projection, PESEL, kurt_quantile)
  
  # Run `pscrub_multi`.
  psx <- pscrub_multi(
    X=X, projection=projection, 
    nuisance=nuisance,
    center=center, scale=scale, comps_mean_dt=comps_mean_dt, comps_var_dt=comps_var_dt,
    kurt_quantile=kurt_quantile, 
    #fusedPCA_kwargs=fusedPCA_kwargs,
    get_dirs=get_dirs, full_PCA=full_PCA,
    get_outliers=get_outliers, cutoff=cutoff, seed=seed, ICA_method=ICA_method,
    verbose=verbose
  )

  # Re-format results.
  pscrub_from_multi(psx)
}