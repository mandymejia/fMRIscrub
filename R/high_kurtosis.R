#' Which components have high kurtosis?
#'
#' The kurtosis cutoff is a high quantile (default 0.99) of the sampling distribution
#'  of kurtosis for Normal iid data of the same length as the components. How
#'  it is obtained depends on the length \eqn{n} of the components and on the
#'  quantile:
#' 
#'  \itemize{
#'    \item{\eqn{n < 1000} and the 0.99 quantile: a value precomputed from 100,000 simulations for each length is used.}
#'    \item{\eqn{n < 1000} and any other quantile: it is estimated by a new simulation with \code{n_sim} draws.}
#'    \item{\eqn{n \geq 1000}: the quantile of a Normal distribution with mean zero and the theoretical variance of kurtosis for Normal data is used. Because the sampling distribution of kurtosis is right-skewed, this is lower than the true quantile: at the 0.99 quantile the cutoff drops from 0.403 at \eqn{n=999} to 0.360 at \eqn{n=1000}, and about 1.4 to 1.8 percent of Normal components exceed it, rather than 1 percent.}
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
#' @importFrom stats quantile rnorm qnorm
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
  if(m < 1000){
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
    # Use the quantile of a Normal distribution with mean zero, and the
    #   variance of the "type 2" kurtosis estimate for Normal data.
    cut <- qnorm(kurt_quantile) * sqrt( (24*m*(m-1)^2) / ((m-3)*(m-2)*(m+3)*(m+5)) )

    # NOTE: this Normal quantile is lower than the true quantile, because the
    #   sampling distribution of kurtosis is right-skewed. So the cutoff jumps
    #   down where the precomputed values end. Cutoffs at the 0.99 quantile:
    #
    #     length                    998     999     1000    1001    1002
    #     precomputed (used <1000)  0.4034  0.4030  0.4029  -       -
    #     Normal, below (used)      0.3599  0.3597  0.3595  0.3593  0.3591
    #     Normal, exact moments     0.3521  0.3519  0.3517  0.3515  0.3514
    #     Anscombe-Glynn            0.4048  0.4045  0.4043  0.4041  0.4039
    #
    #   So the cutoff used drops from 0.4030 at length 999 to 0.3595 at 1000. 
    #   In 40,000 simulated Normal series per length, the proportion with
    #   kurtosis above the 0.99 cutoff, which should be 1%, was:
    #
    #     length   simulated 0.99 quantile   Normal, below    Anscombe-Glynn
    #     1200     0.3671                    0.3283 (1.75%)   0.3660 (1.02%)
    #     2000     0.2735                    0.2545 (1.39%)   0.2775 (0.93%)
    #     5000     0.1706                    0.1611 (1.35%)   0.1704 (1.01%)
    #
    #   "Normal, exact moments" is the Normal distribution with the exact mean,
    #   -6/(m+1), and variance, 24m(m-2)(m-3) / ((m+1)^2 (m+3)(m+5)), of the 
    #   "type 1" kurtosis estimate, which is the one computed above. It is a 
    #   little further from the true quantile than the Normal used here (1.89%
    #   above it at length 1200), so among Normal approximations the one used
    #   here is the better choice.
    #
    #   A possible replacement, not in use: invert the Anscombe-Glynn 
    #   transformation, which maps the kurtosis estimate b2 = m4/m2^2 to a 
    #   variable that is close to standard Normal for lengths of 20 or more,
    #   accounting for the skew. (Anscombe, F. J. & Glynn, W. J. Distribution
    #   of the kurtosis statistic b2 for normal samples. Biometrika 70, 
    #   227-234 (1983).) With x the standardized b2, the transformation is
    #     z = (1 - 2/(9A) - ((1 - 2/A) / (1 + x*sqrt(2/(A-4))))^(1/3)) / sqrt(2/(9A))
    #   and solving for x at z = qnorm(kurt_quantile) gives the cutoff:
    #
    # b2_mean <- 3 * (m-1) / (m+1)
    # b2_var <- 24 * m * (m-2) * (m-3) / ((m+1)^2 * (m+3) * (m+5))
    # b2_skew <- 6 * (m^2 - 5*m + 2) / ((m+7) * (m+9)) * 
    #   sqrt(6 * (m+3) * (m+5) / (m * (m-2) * (m-3)))
    # A <- 6 + 8 / b2_skew * (2 / b2_skew + sqrt(1 + 4 / b2_skew^2))
    # cube_root <- 1 - 2/(9*A) - qnorm(kurt_quantile) * sqrt(2/(9*A))
    # x <- ((1 - 2/A) / cube_root^3 - 1) / sqrt(2/(A-4))
    # cut <- b2_mean + x * sqrt(b2_var) - 3
  }

  # Constant components will have NaN kurtosis.
  kurt[kurt %in% c(NA, NaN)] <- -Inf

  high <- kurt > cut

  # Keep at least one component if `min_1`.
  if (all(!high) && min_1) { high[which(kurt==max(kurt))[1]] <- TRUE }

  list(kurt=kurt, high=high)
}
