#' Leverage
#' 
#' Computes the leverage of each observation in the PC score (U) or 
#'  IC mixing (M) matrix for projection scrubbing. Can threshold to 
#'  flag potential outliers.
#'
#' @param Comps The \eqn{n} by \eqn{Q} PC score matrix/IC mixing matrix.
#' @param are_norm Assume the columns of \code{Comps} are orthogonal
#'  and have 2-norms equal to 1? If so, the leverage of each observation is 
#'  the sum of squares of its row, which speeds up the computation. 
#'  Default: \code{FALSE}.
#' @param median_cutoff The outlier cutoff, in multiples of the median leverage.
#'  Default: \code{NULL} (do not compute outliers).
#' 
#' @return A list with entries \code{"meas"} (the leverage values), 
#'  \code{"cut"} (the leverage cutoff value) and 
#'  \code{"flag"} (logical vector indicating the outliers: the observations
#'  with leverage greater than the cutoff). If \code{is.null(median_cutoff)},
#'  \code{"cut"} and \code{"flag"} are omitted.
#'  
#' @importFrom stats median
#' 
#' @export
leverage <- function(Comps, are_norm=FALSE, median_cutoff=NULL){
  lev <- if (are_norm) {
    rowSums(Comps^2)
  } else {
    # The leverages are the diagonal of the hat matrix, Q Q', where Q is an 
    #   orthonormal basis for the columns of `Comps`. They are the row sums of
    #   squares of Q, so the n by n hat matrix itself is not needed.
    Comps <- as.matrix(Comps)
    if (anyNA(Comps)) { stop("`Comps` contains NA values.") }
    Comps_qr <- qr(Comps)
    rowSums(qr.Q(Comps_qr)[, seq_len(Comps_qr$rank), drop=FALSE]^2)
  }

  out <- list(meas=lev)
  if (!is.null(median_cutoff)){
    out$cut <- median_cutoff * median(lev)
    out$flag <- out$meas > out$cut
  }
  out
}