#' Get internal name of this projection
#' 
#' Get name of projection given PESEL & kurtosis.
#' 
#' @param projection,PESEL,kurt_quantile See \code{\link{pscrub}}.
#' 
#' @return The name of the projection 
#'
#' @keywords internal
projection_name <- function(projection, PESEL, kurt_quantile){
  if (!PESEL) { projection <- paste0(projection, "2") }
  if (kurt_quantile > 0) { 
    projection <- paste0(projection, "_kurt")
  }
  projection
}

#' Evaluate an expression with a seed, then restore the RNG state
#' 
#' Sets a seed, evaluates \code{expr}, and then restores the state that the
#'  random number generator had beforehand, so that the caller's stream of
#'  random numbers is not affected.
#' 
#' @param seed The seed to set. If \code{NULL}, \code{expr} is evaluated
#'  without setting a seed or restoring the state.
#' @param expr The expression to evaluate.
#' 
#' @return The value of \code{expr}.
#'
#' @keywords internal
with_seed <- function(seed, expr){
  if (is.null(seed)) { return(expr) }
  genv <- globalenv()
  old_seed <- if (exists(".Random.seed", envir=genv, inherits=FALSE)) {
    get(".Random.seed", envir=genv, inherits=FALSE)
  } else {
    NULL
  }
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir=genv, inherits=FALSE)) {
        rm(".Random.seed", envir=genv, inherits=FALSE)
      }
    } else {
      assign(".Random.seed", old_seed, envir=genv, inherits=FALSE)
    }
  })
  set.seed(seed)
  expr
}

#' Which of the first components have high kurtosis?
#' 
#' Get the indices of the high-kurtosis components among the first \code{n}. 
#'  If none of them has high kurtosis, use the one with the highest kurtosis, 
#'  so that at least one component is selected.
#' 
#' @param kurt,highkurt The kurtosis of each component, and whether it is high:
#'  the two entries returned by \code{\link{high_kurtosis}}.
#' @param n Only consider the first \code{n} components.
#' 
#' @return The indices of the selected components. Empty only if none of
#'  the first \code{n} components has a finite kurtosis value.
#'
#' @keywords internal
highkurt_comps <- function(kurt, highkurt, n){
  kurt <- kurt[seq(n)]
  highkurt <- highkurt[seq(n)]
  if (!any(highkurt) && any(is.finite(kurt))) {
    highkurt[which.max(kurt)] <- TRUE
  }
  which(highkurt)
}
