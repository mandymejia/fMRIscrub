#' Summarize scrubbing results
#' 
#' Collect the main facts about a \code{"IDvols_projection"}, 
#'  \code{"IDvols_DVARS"}, or \code{"IDvols_FD"} object.
#' 
#' @param x The \code{"IDvols_*"} object.
#' 
#' @return A list with entries
#' \describe{
#'  \item{measure_info}{\code{x$measure_info}.}
#'  \item{n_time}{The number of timepoints.}
#'  \item{measure_summary}{A matrix with a row for each measure, and columns for its minimum, quartiles, and maximum.}
#'  \item{outlier_cutoff}{\code{x$outlier_cutoff}, or \code{NULL} if outliers were not flagged.}
#'  \item{n_flagged}{The number of flagged timepoints for each set of flags, or \code{NULL} if outliers were not flagged.}
#'  \item{flagged}{A list with the indices of the flagged timepoints for each set of flags, or \code{NULL} if outliers were not flagged.}
#'  \item{mask}{For projection scrubbing, the number of data locations which were used, masked due to missing values, and masked due to being constant or having a MAD of zero. Otherwise, \code{NULL}.}
#' }
#' 
#' @importFrom stats quantile
#' @keywords internal
summary_IDvols <- function(x){
  meas <- x$measure
  if (!is.data.frame(meas)) {
    meas_name <- as.character(x$measure_info["type"])
    meas <- setNames(data.frame(as.numeric(meas)), meas_name)
  }
  out <- list(
    measure_info = x$measure_info,
    n_time = nrow(meas),
    measure_summary = t(vapply(
      meas, quantile, c(Min=0, Q1=0, Median=0, Q3=0, Max=0), 
      probs=c(0, .25, .5, .75, 1), names=FALSE
    ))
  )

  if (!is.null(x$outlier_flag)) {
    flag <- x$outlier_flag
    if (!is.data.frame(flag)) { flag <- setNames(data.frame(flag), rownames(out$measure_summary)[1]) }
    out$outlier_cutoff <- x$outlier_cutoff
    out$n_flagged <- vapply(flag, sum, 0)
    out$flagged <- lapply(flag, which)
  }

  if (!is.null(x$mask)) {
    out$mask <- c(
      used = sum(x$mask > 0), 
      missing = sum(x$mask == -1), 
      constant = sum(x$mask == -2)
    )
  }

  out
}

#' Print a summary of scrubbing results
#' 
#' @param x The result of \code{\link{summary_IDvols}}.
#' @param title The title to print.
#' @param details A named character vector of additional lines to print after
#'  the title: the names are the labels.
#' @param max_idx The most flagged timepoints to list, for each set of flags.
#' 
#' @return \code{NULL}, invisibly.
#' @keywords internal
print_summary_IDvols <- function(x, title, details=NULL, max_idx=20){
  line <- function(label, ...){ cat(format(paste0(label, ":"), width=18), ..., "\n", sep="") }
  fmt <- function(q){ format(signif(q, 4), trim=TRUE) }

  cat("====", toupper(title), "====\n", sep=" ")
  for (dd in names(details)) { line(dd, details[[dd]]) }
  line("Timepoints", x$n_time)
  if (!is.null(x$mask)) {
    line(
      "Data locations", x$mask[["used"]], " used; ", 
      x$mask[["missing"]], " masked for missing or infinite values; ", 
      x$mask[["constant"]], " masked for being constant or having a MAD of zero"
    )
  }

  cat("\nMeasure (minimum, quartiles, and maximum):\n")
  print(signif(x$measure_summary, 4))

  cat("\n")
  if (is.null(x$n_flagged)) {
    cat("Outliers were not flagged.\n")
  } else {
    for (ff in names(x$n_flagged)) {
      # A cutoff is shown for a set of flags with the same name.
      cut_ff <- if (ff %in% names(x$outlier_cutoff)) {
        x$outlier_cutoff[[ff]]
      } else if (length(x$outlier_cutoff) == 1 && length(x$n_flagged) == 1) {
        x$outlier_cutoff[[1]]
      } else {
        NULL
      }
      idx <- x$flagged[[ff]]
      idx_str <- if (length(idx) < 1) {
        ""
      } else {
        paste0(
          ": ", paste(utils::head(idx, max_idx), collapse=", "), 
          ifelse(length(idx) > max_idx, ", ...", "")
        )
      }
      cat(
        "Flagged by ", ff, 
        if (!is.null(cut_ff)) { paste0(" (cutoff ", fmt(cut_ff), ")") },
        ": ", length(idx), " of ", x$n_time, " timepoints",
        " (", round(length(idx) / x$n_time * 100, 1), "%)", idx_str, "\n", sep=""
      )
    }
  }

  invisible(NULL)
}

#' Summarize a \code{"IDvols_projection"} object
#'
#' Summary method for class \code{"IDvols_projection"}. To plot the results
#'  instead, use \code{plot}.
#'
#' @param object Object of class \code{"IDvols_projection"}. 
#' @param ... further arguments passed to or from other methods.
#' @return A \code{"summary.IDvols_projection"} object: a list with the 
#'  measure information, the number of timepoints, the minimum, quartiles and
#'  maximum of leverage, the outlier cutoff, the number and indices of the 
#'  flagged timepoints, and the number of data locations used and masked.
#' @export
#' @method summary IDvols_projection
summary.IDvols_projection <- function(object, ...) {
  structure(summary_IDvols(object), class="summary.IDvols_projection")
}

#' @rdname summary.IDvols_projection
#' @export
#' 
#' @param x The summary, or the object of class \code{"IDvols_projection"}. 
#' @method print summary.IDvols_projection
print.summary.IDvols_projection <- function(x, ...) {
  info <- x$measure_info
  details <- NULL
  if (!is.null(names(info)) && all(c("projection", "PESEL", "kurt") %in% names(info))) {
    details <- c(
      Projection = as.character(info[["projection"]]),
      Components = paste0(
        ifelse(
          as.logical(info[["PESEL"]]), 
          "number from PESEL", "number of above-average variance PCs"
        ),
        ifelse(as.logical(info[["kurt"]]), "; those of high kurtosis", "; all")
      )
    )
  }
  print_summary_IDvols(x, "Projection scrubbing (leverage)", details)
  invisible(x)
}

#' @rdname summary.IDvols_projection
#' @export
#' 
#' @method print IDvols_projection
print.IDvols_projection <- function(x, ...) {
  print(summary(x, ...))
  invisible(x)
}

#' Summarize a \code{"IDvols_DVARS"} object
#'
#' Summary method for class \code{"IDvols_DVARS"}. To plot the results
#'  instead, use \code{plot}.
#'
#' @param object Object of class \code{"IDvols_DVARS"}. 
#' @param ... further arguments passed to or from other methods.
#' @export
#' @return A \code{"summary.IDvols_DVARS"} object: a list with the 
#'  measure information, the number of timepoints, the minimum, quartiles and
#'  maximum of each DVARS measure, the outlier cutoffs, and the number and 
#'  indices of the flagged timepoints for each set of flags.
#' @method summary IDvols_DVARS
summary.IDvols_DVARS <- function(object, ...) {
  structure(summary_IDvols(object), class="summary.IDvols_DVARS")
}

#' @rdname summary.IDvols_DVARS
#' @export
#' 
#' @param x The summary, or the object of class \code{"IDvols_DVARS"}. 
#' @method print summary.IDvols_DVARS
print.summary.IDvols_DVARS <- function(x, ...) {
  print_summary_IDvols(x, "DVARS")
  invisible(x)
}

#' @rdname summary.IDvols_DVARS
#' @export
#' 
#' @method print IDvols_DVARS
print.IDvols_DVARS <- function(x, ...) {
  print(summary(x, ...))
  invisible(x)
}

#' Summarize a \code{"IDvols_FD"} object
#'
#' Summary method for class \code{"IDvols_FD"}. To plot the results
#'  instead, use \code{plot}.
#'
#' @param object Object of class \code{"IDvols_FD"}. 
#' @param ... further arguments passed to or from other methods.
#' @export
#' @return A \code{"summary.IDvols_FD"} object: a list with the 
#'  measure information, the number of timepoints, the minimum, quartiles and
#'  maximum of FD, the outlier cutoff, and the number and indices of the 
#'  flagged timepoints.
#' @method summary IDvols_FD
summary.IDvols_FD <- function(object, ...) {
  structure(summary_IDvols(object), class="summary.IDvols_FD")
}

#' @rdname summary.IDvols_FD
#' @export
#' 
#' @param x The summary, or the object of class \code{"IDvols_FD"}. 
#' @method print summary.IDvols_FD
print.summary.IDvols_FD <- function(x, ...) {
  print_summary_IDvols(
    x, "Framewise displacement", 
    c(Units = as.character(x$measure_info[["units"]]))
  )
  invisible(x)
}

#' @rdname summary.IDvols_FD
#' @export
#' 
#' @method print IDvols_FD
print.IDvols_FD <- function(x, ...) {
  print(summary(x, ...))
  invisible(x)
}
