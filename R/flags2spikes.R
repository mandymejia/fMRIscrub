#' Flags to nuisance spikes
#' 
#' Convert flagged volumes to corresponding one-hot encoded vectors
#'  which can be used for nuisance regression.
#' 
#' @param flags Numeric vector of integers indicating the indices of 
#'  the flagged volumes. Or, a logical vector of length \code{n_time} where 
#'  \code{TRUE} values indicate the flagged volumes.
#' @param n_time The length of the vectors to obtain. For nuisance regression,
#'  this is the length of the BOLD data. The highest index in \code{flags}
#'  should not exceed \code{n_time}.
#' 
#' @return A numeric matrix of ones and zeroes. The number of rows will be
#'  \code{n_time} and the number of columns will be the number of flags. Each 
#'  column will have a \code{1} at the flag index, and \code{0} elsewhere.
#' @importFrom fMRItools is_posNum
#' @export
flags2spikes <- function(flags, n_time){
  stopifnot(is_posNum(n_time) && n_time==round(n_time))
  if (is.logical(flags)) {
    if (length(flags) != n_time) {
      stop("If `flags` is logical, it must have length `n_time`.")
    }
    if (anyNA(flags)) { stop("`flags` must not have `NA` values.") }
    flags <- which(flags)
  }
  stopifnot(is.numeric(flags))
  if (anyNA(flags)) { stop("`flags` must not have `NA` values.") }
  # No flags: return a matrix with no columns.
  if (length(flags) < 1) { return(matrix(0, nrow=n_time, ncol=0)) }
  stopifnot(all(flags == round(flags)))
  stopifnot(min(flags) >= 1 && max(flags) <= n_time)

  nF <- length(flags)
  spikes <- matrix(0, nrow=n_time, ncol=nF)
  spikes[seq(0, nF-1)*n_time + flags] <- 1
  spikes
}