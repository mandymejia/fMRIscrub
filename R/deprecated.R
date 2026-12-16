#' @rdname flags2spikes
#' @export
flags_to_nuis_spikes <- function(flags, n_time){
  .Deprecated("flags2spikes")
  flags2spikes(flags, n_time)
}

#' @rdname IDvols
#' @export
scrub <- function(X, method=c("projection", "DVARS"), ...) {
  .Deprecated("IDvols")
  IDvols(X, method, ...)
}

#' @rdname IDvols_xifti
#' @export
scrub_xifti <- function(X, method=c("projection", "DVARS"), brainstructures=c("left", "right"), ...) {
  .Deprecated("IDvols_xifti")
  IDvols_xifti(X, method=method, brainstructures=brainstructures, ...)
}