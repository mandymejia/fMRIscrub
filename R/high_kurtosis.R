#' Approximate quantile of the sampling distribution of kurtosis
#' 
#' Approximates a quantile of the sampling distribution of excess kurtosis
#'  for \eqn{n} iid Normal observations, where kurtosis is the "type 1"
#'  estimate, \eqn{m_4 / m_2^2 - 3}, as computed by
#'  \code{e1071::kurtosis(x, type=1)}.
#' 
#' The Anscombe-Glynn transformation maps this kurtosis estimate to a variable
#'  which is close to standard Normal for \eqn{n \geq 20}. Here, the
#'  transformation is inverted at the Normal quantile. This accounts for the
#'  exact mean and variance of the estimate, and for the right skew of its
#'  sampling distribution.
#' 
#' @param n The number of observations.
#' @param p The quantile, between 0 and 1.
#' 
#' @return The approximate quantile of the kurtosis.
#' 
#' @section References:
#'  \itemize{
#'    \item{Anscombe, F. J. & Glynn, W. J. Distribution of the kurtosis statistic b2 for normal samples. Biometrika 70, 227-234 (1983).}
#' }
#' 
#' @importFrom stats qnorm
#' @keywords internal
kurt_quantile_approx <- function(n, p){
  # Mean and variance of b2 = m4 / m2^2.
  b2_mean <- 3 * (n-1) / (n+1)
  b2_var <- 24 * n * (n-2) * (n-3) / ((n+1)^2 * (n+3) * (n+5))
  # Skewness of b2.
  b2_skew <- 6 * (n^2 - 5*n + 2) / ((n+7) * (n+9)) * 
    sqrt(6 * (n+3) * (n+5) / (n * (n-2) * (n-3)))
  A <- 6 + 8 / b2_skew * (2 / b2_skew + sqrt(1 + 4 / b2_skew^2))
  # The transformation is
  #   z = (1 - 2/(9A) - ((1 - 2/A) / (1 + x*sqrt(2/(A-4))))^(1/3)) / sqrt(2/(9A))
  #   where x is the standardized b2. Solve for x at z = qnorm(p).
  cube_root <- 1 - 2/(9*A) - qnorm(p) * sqrt(2/(9*A))
  x <- ((1 - 2/A) / cube_root^3 - 1) / sqrt(2/(A-4))
  # Excess kurtosis.
  b2_mean + x * sqrt(b2_var) - 3
}

#' Which components have high kurtosis?
#'
#' The kurtosis cutoff is a high quantile (default 0.99) of the sampling distribution
#'  of kurtosis for Normal iid data of the same length as the components. How
#'  it is obtained depends on the length \eqn{n} of the components and on the
#'  quantile:
#' 
#'  \itemize{
#'    \item{\eqn{n \leq 1000} and the 0.99 quantile: a value precomputed from 100,000 simulations for each length is used.}
#'    \item{\eqn{n \leq 1000} and any other quantile: it is estimated by a new simulation with \code{n_sim} draws.}
#'    \item{\eqn{n > 1000}: it is approximated by inverting the Anscombe-Glynn transformation of kurtosis to a standard Normal variable. This approximation agrees with the precomputed values to within 0.01 for \eqn{n} between 500 and 1000.}
#'  }
#' 
#'  Kurtosis is the excess kurtosis \eqn{m_4 / m_2^2 - 3}, where \eqn{m_k} is
#'  the \eqn{k}th sample central moment: \code{e1071::kurtosis(x, type=1)}.
#' 
#' The components should not have any strong low-frequency trends, because trends
#'  can affect kurtosis in unpredictable ways unrelated to outlier presence. 
#'
#' @param Comps A matrix; each column is a component. For PCA, this is the U
#'  matrix. For ICA, this is the M matrix. There must be at least five rows.
#' @param kurt_quantile Components with kurtosis greater than this quantile 
#'  of the sampling distribution are selected. Must be at least 0 and less 
#'  than 1. Default: \code{0.99}.
#' @param n_sim The number of simulated components to use for estimating the 
#'  sampling distribution of kurtosis. Only used if a new simulation is 
#'  performed: see the Details. Default: \code{5000}.
#' @param seed Set a seed right before the simulation, if one is performed? If
#'  \code{NULL} (default), do not set a seed. If numeric, will use as the seed.
#'  The state of the random number generator is restored afterward.
#' @param min_1 Require at least one component to be selected? In other words, if
#'  no components meet the quantile cutoff, should the component with the highest
#'  kurtosis be returned? Default: \code{FALSE}.
#'
#' @return A two-element list: \code{kurt}, a numeric vector with the computed 
#'  kurtosis values for each component (\code{-Inf} for constant components),
#'  and \code{high}, a logical vector indicating whether each component has 
#'  high kurtosis.
#' 
#' @section References:
#'  \itemize{
#'    \item{Anscombe, F. J. & Glynn, W. J. Distribution of the kurtosis statistic b2 for normal samples. Biometrika 70, 227-234 (1983).}
#' }
#'
#' @importFrom stats quantile rnorm
#' @importFrom e1071 kurtosis
#' @importFrom fMRItools is_1
#' 
#' @export
high_kurtosis <- function(Comps, kurt_quantile = 0.99, n_sim = 5000, min_1=FALSE, seed=NULL){

  Comps <- as.matrix(Comps)
  m <- nrow(Comps); n <- ncol(Comps)
  if (!(is_1(kurt_quantile, "numeric") && kurt_quantile >= 0 && kurt_quantile < 1)) {
    stop("`kurt_quantile` must be a number at least 0 and less than 1.")
  }
  if (m < 5) {
    stop(
      "The components have length ", m, ", but at least 5 observations are ",
      "needed to identify high kurtosis."
    )
  }

  kurt <- apply(Comps, 2, kurtosis, type=1)

  # Determine the quantile cutoff.
  if(m <= length(kurt_99_quant)){
    if(kurt_quantile == .99){
      # Use precomputed empirical 0.99 quantile.
      cut <- kurt_99_quant[m]
    } else {
      # Simulate and compute the empirical quantile if not 0.99.
      sim <- with_seed(seed, matrix(rnorm(n_sim * m), nrow=m, ncol=n_sim))
      sim <- apply(sim, 2, kurtosis, type=1)
      cut <- quantile(sim, kurt_quantile)
    }
  } else {
    # Use the approximate theoretical quantile.
    cut <- kurt_quantile_approx(m, kurt_quantile)
  }

  # Constant components will have NaN kurtosis.
  kurt[kurt %in% c(NA, NaN)] <- -Inf

  high <- kurt > cut

  # Keep at least one component if `min_1`.
  if (all(!high) && min_1) { high[which(kurt==max(kurt))[1]] <- TRUE }

  list(kurt=kurt, high=high)
}
