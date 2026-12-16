#' Number of principal components by PESEL
#' 
#' Estimates the number of principal components with the PEnalized 
#'  SEmi-integrated Likelihood (PESEL) criterion of Sobczyk and others (2017),
#'  for the homogeneous noise model. 
#' 
#' Gives the same result as 
#'  \code{pesel::pesel(t(X), npc.max=npc.max, method="homogenous")$nPCs}, but
#'  is faster and uses less memory for large data, because the covariance 
#'  matrix of which the eigenvalues are needed is accumulated over blocks of 
#'  columns, without making copies of the data. As in \code{pesel::pesel} with
#'  its default arguments, the variables are first centered and scaled to unit
#'  variance, and zero to \code{npc.max} components are considered with equal
#'  prior probability.
#' 
#' @param X The \eqn{T} by \eqn{V} numeric data matrix. There should be no 
#'  constant columns, or missing values.
#' @param npc.max The largest number of components to consider. Default:
#'  \code{ceiling(nrow(X)/2)}. Will be lowered to \code{min(dim(X)) - 1} if it
#'  is greater.
#' @param get_vals Return the value of the criterion for each number of 
#'  components, instead of the number of components which maximizes it? 
#'  Default: \code{FALSE}.
#' 
#' @return The estimated number of components, which is between zero and 
#'  \code{npc.max}. Or if \code{get_vals}, the value of the criterion for zero
#'  to \code{npc.max} components.
#' 
#' @section References:
#'  \itemize{
#'    \item{Sobczyk, P., Bogdan, M. & Josse, J. Bayesian dimensionality reduction with PCA using penalized semi-integrated likelihood. Journal of Computational and Graphical Statistics 26, 826-839 (2017).}
#' }
#' 
#' @importFrom stats cov
#' @keywords internal
PESEL_nPCs <- function(X, npc.max=ceiling(nrow(X)/2), get_vals=FALSE){
  T_ <- nrow(X); V_ <- ncol(X)
  npc.max <- min(npc.max, min(T_, V_) - 1)

  # Get the eigenvalues of the covariance matrix between the variables, where
  #   the variables are whichever of the rows or columns of `X` are fewer.
  if (T_ <= V_) {
    # The usual case: fewer timepoints than locations. `pesel::pesel` scales 
    #   each column of `X`, and then takes the T x T covariance matrix of its
    #   rows. The latter is 
    #     (Xs Xs' - V r r') / (V - 1), 
    #   where Xs is the scaled `X` and r holds its row means. Accumulate 
    #   Xs Xs' and the row sums over blocks of columns.
    XXt <- matrix(0, T_, T_)
    X_rowsum <- vector("numeric", T_)
    for (cc in split(seq(V_), ceiling(seq(V_) / 2000))) {
      Xcc <- scale(X[, cc, drop=FALSE])
      XXt <- XXt + tcrossprod(Xcc)
      X_rowsum <- X_rowsum + rowSums(Xcc)
    }
    X_cov <- (XXt - tcrossprod(X_rowsum) / V_) / (V_ - 1)
    N <- V_; d <- T_
  } else {
    # More timepoints than locations. `pesel::pesel` scales each row of `X`,
    #   and then takes the V x V covariance matrix of its columns.
    X_cov <- cov(t(scale(t(X))))
    N <- T_; d <- V_
  }
  if (anyNA(X_cov)) { 
    stop("PESEL could not be computed. Are there constant rows or columns?") 
  }
  lambda <- eigen(X_cov, symmetric=TRUE, only.values=TRUE)$values
  lambda[lambda < 0] <- 1e-16

  # The criterion for k = 0, ..., npc.max components: the log likelihood at the
  #   estimates (signal variance: mean of the first k eigenvalues; noise 
  #   variance: mean of the others), with a BIC-like penalty for the number of
  #   free parameters.
  vals <- vapply(seq(0, npc.max), function(k){
    m <- d*k - k*(k+1)/2
    v <- sum(lambda[seq(k+1, d)]) / (d-k)
    t0 <- -N*d/2 * log(2*pi)
    t1 <- if (k == 0) { 0 } else { -N*k/2 * log(mean(lambda[seq(k)])) }
    t2 <- -N*(d-k)/2 * log(v)
    t3 <- -N*d/2
    pen <- -(m + d + 1 + 1)/2 * log(N)
    t0 + t1 + t2 + t3 + pen
  }, 0)

  if (get_vals) { return(vals) }
  which.max(vals) - 1
}
