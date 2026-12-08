#' Compare projection scrubbing measures with \code{pscrub_multi}
#' 
#' Calculates leverage to identify outliers in high-dimensional data. 
#'  Can get results using multiple kinds of projections.
#' 
#' @inheritParams pscrub_Params
#' @param projection Projection scrubbing projects the data onto directions 
#'  likely to contain outlier information. Choose at least one of the following:
#' 
#'  \describe{
#'    \item{\code{"PCA"}}{PCA using the top \eqn{k} PCs.}
#'    \item{\code{"PCA_kurt"}}{PCA using the high-kurtosis PCs among the top \eqn{k}.}
#'    \item{\code{"PCA2"}}{PCA using the top \eqn{k2} PCs.}
#'    \item{\code{"PCA2_kurt"}}{PCA using the high-kurtosis PCs among the top \eqn{k2}.}
#    \item{\code{"fusedPCA"}}{fusedPCA using the top \eqn{k} fused PCs.}
#    \item{\code{"fusedPCA_kurt"}}{fusedPCA using the high-kurtosis fused PCs among the top \eqn{k}.}
#    \item{\code{"fusedPCA2"}}{fusedPCA using the top \eqn{k2} fused PCs.}
#    \item{\code{"fusedPCA2_kurt"}}{fusedPCA using the high-kurtosis fused PCs among the top \eqn{k2}.}
#'    \item{\code{"ICA"}}{ICA using the top \eqn{k} ICs.}
#'    \item{\code{"ICA_kurt"}}{ICA using the high-kurtosis ICs among the top \eqn{k}.}
#'    \item{\code{"ICA2"}}{ICA using the top \eqn{k2} ICs.}
#'    \item{\code{"ICA2_kurt"}}{ICA using the high-kurtosis ICs among the top \eqn{k2}.}
#'  }
#' 
#'  where \eqn{k} is the number of components determined by PESEL, and \eqn{k2}
#'  is the number of principal components with above-average variance. If none
#'  of the components has high kurtosis, no observations are flagged: leverage
#'  is zero and the cutoff is \code{NA}. The exception is PCA without 
#'  component detrending, which then uses the PC with the highest kurtosis.
#'  
#'  Use \code{"all"} to use all projection methods. Default: \code{"ICA_kurt"}.
#' @return A \code{"IDvols_projection_multi"} object, i.e. a list with components
#' \describe{
#'  \item{measure}{A \eqn{T} by \eqn{P} data.frame of numeric leverage values, each column being the leverage values for a projection method in \code{projection}, in the same order.}
#'  \item{measure_info}{A data.frame with \eqn{P} rows listing information about each projection used, in the same order.}
#'  \item{outlier_cutoff}{A \eqn{1} by \eqn{P} data.frame of numeric outlier cutoff values for each projection (\code{cutoff} times the median leverage). Omitted if \code{get_outliers} is \code{FALSE}.}
#'  \item{outlier_flag}{A \eqn{T} by \eqn{P} data.frame of logical values where \code{TRUE} indicates where leverage exceeds the cutoff, signaling suspected outlier presence. Omitted if \code{get_outliers} is \code{FALSE}.}
#'  \item{mask}{
#'    A length \eqn{V} numeric vector corresponding to the data locations (columns) in \code{X}. Each value indicates whether the location was masked:
#'    \describe{
#'      \item{1}{The data location was not masked out.}
#'      \item{-1}{The data location was masked out, because it had at least one \code{NA}, \code{NaN} or infinite value.}
#'      \item{-2}{The data location was masked out, because it was constant, or (if \code{scale}) because its median absolute deviation was zero.}
#'    }
#'  }
#'  \item{PCA}{
#'    This will be a list with components:
#'    \describe{
#'      \item{U}{The \eqn{T} by \eqn{Q} PC score matrix.}
#'      \item{D}{The singular value of each PC.}
#'      \item{V}{The \eqn{V_{in-mask}} by \eqn{Q} PC directions matrix. Included only if \code{get_dirs}.}
#'      \item{nPCs_PESEL}{The number of PCs selected by PESEL.}
#'      \item{nPCs_avgvar}{The number of above-average variance PCs.}
#'      \item{kurt}{The length \eqn{Q} numeric vector giving the kurtosis values for each component. Included only if a PCA projection with kurtosis selection was used.}
#'      \item{highkurt}{The length \eqn{Q} logical vector indicating scores of high kurtosis. Included only if a PCA projection with kurtosis selection was used.}
#'      \item{U_dt}{Detrended components of \code{U}. Included only if components were mean- or variance-detrended.}
#'      \item{kurt_dt}{The kurtosis of each detrended component. Included only if components were mean- or variance-detrended.}
#'      \item{highkurt_dt}{The logical vector indicating detrended scores of high kurtosis. Included only if components were mean- or variance-detrended.}
#'    }
#'    where \eqn{Q} is the number of PCs selected by PESEL or of above-average variance (or the greater of the two if both were used). 
#'    If \code{full_PCA}, \code{U}, \code{D} and \code{V} have all \eqn{T} PCs instead.
#'    If PCA was not used, all entries except \code{nPCs_PESEL} and/or \code{nPCs_avgvar} will not be included, depending on which
#'    method(s) was used to select the number of PCs.
#'  }
#'  \item{ICA}{
#'    If ICA with the number of components from PESEL was used (\code{"ICA"} 
#'    or \code{"ICA_kurt"}), this will be a list with components:
#'    \describe{
#'      \item{S}{The \eqn{V_{in-mask}} by \eqn{Q} source signals matrix. Included only if \code{get_dirs}} 
#'      \item{M}{The \eqn{T} by \eqn{Q} mixing matrix.}
#'      \item{kurt}{The length \eqn{Q} numeric vector giving the kurtosis values for each component. Included only if an ICA projection with kurtosis selection was used.}
#'      \item{highkurt}{The length \eqn{Q} logical vector indicating mixing scores of high kurtosis. Included only if an ICA projection with kurtosis selection was used.}
#'      \item{M_dt}{Detrended components of \code{M}. Included only if components were mean- or variance-detrended.}
#'      \item{kurt_dt}{The kurtosis of each detrended component. Included only if components were mean- or variance-detrended.}
#'      \item{highkurt_dt}{The logical vector indicating detrended mixing scores of high kurtosis. Included only if components were mean- or variance-detrended.}
#'    }
#'  }
#'  \item{ICA2}{
#'    If ICA with the number of above-average variance PCs as the number of
#'    components was used (\code{"ICA2"} or \code{"ICA2_kurt"}), this will
#'    be a list like \code{ICA}. The two are computed separately, because the
#'    components of an ICA depend on how many are estimated.
#'  }
#' }
#'
#' @importFrom robustbase colMedians
#' @importFrom stats mad qnorm var setNames
#' @importFrom fMRItools is_integer is_constant nuisance_regression as.matrix_ifti dct_bases validate_design_mat is_1 is_posNum
#' 
#' @keywords internal
#' 
pscrub_multi = function(
  X, projection = "ICA_kurt", 
  nuisance="DCT4",
  center=TRUE, scale=TRUE, comps_mean_dt=FALSE, comps_var_dt=FALSE,
  kurt_quantile=.99, #fusedPCA_kwargs=NULL,
  get_dirs=FALSE, full_PCA=FALSE,
  get_outliers=TRUE, cutoff=4, seed=0, ICA_method=c("C", "R"),
  verbose=FALSE){

  # ----------------------------------------------------------------------------
  # Check arguments. -----------------------------------------------------------
  # ----------------------------------------------------------------------------

  # Simple arguments. ----------------------------------------------------------
  stopifnot(is_1(center, "logical"))
  stopifnot(is_1(scale, "logical"))
  if (!(is_1(kurt_quantile, "numeric") && kurt_quantile >= 0 && kurt_quantile < 1)) {
    stop("`kurt_quantile` must be a number at least 0 and less than 1.")
  }
  stopifnot(is_1(get_dirs, "logical"))
  stopifnot(is_1(full_PCA, "logical"))
  stopifnot(is_1(get_outliers, "logical"))
  if (!is_posNum(cutoff)) { stop("`cutoff` must be a positive number.") }
  stopifnot(is_1(verbose, "logical"))
  ICA_method <- match.arg(ICA_method, c("C", "R"))

  # `X` ------------------------------------------------------------------------
  if (verbose) { cat("Checking for missing, infinite, and constant data.\n") }
  X <- as.matrix_ifti(X, verbose=verbose); class(X) <- "numeric"
  V0_ <- ncol(X)
  # A column sum is `NA`, `NaN` or infinite if and only if a value in the
  #   column is. (A sum of finite values could only overflow to `Inf` at about
  #   1e308.)
  X_NA_mask <- !is.finite(colSums(X))
  if (any(X_NA_mask)) {
    if (all(X_NA_mask)) { stop("All data columns have at least one NA, NaN, or infinte value. None of these are allowed.\n") }
    warning(
      "Removing ", sum(X_NA_mask),
      " columns with at least one NA, NaN, or infinite value (out of ", ncol(X), ").\n"
    )
    X <- X[,!X_NA_mask,drop=FALSE]
  }
  X_const_mask <- apply(X, 2, fMRItools::is_constant)
  if (any(X_const_mask)) {
    if (all(X_const_mask)) { stop("All data columns are constant.\n") }
    warning(
      "Removing ", sum(X_const_mask), 
      " constant data columns (out of ", ncol(X), ").\n"
    )
    X <- X[,!X_const_mask,drop=FALSE]
  }
  T_ <- nrow(X)
  if (T_ > ncol(X)) {
    warning(
      "Data matrix has more rows than columns. Check that observations ",
      "are in rows and variables are in columns.\n"
    )
  }

  # Create output structure. ---------------------------------------------------
  out <- list(
    measure = list(),
    measure_info = list(),
    outlier_cutoff = list(),
    outlier_flag = list(),
    mask = rep(1, V0_),
    PCA = NULL,
    #fusedPCA = NULL,
    ICA = NULL,
    ICA2 = NULL
  )

  out$mask[X_NA_mask] <- -1
  out$mask[!X_NA_mask][X_const_mask] <- -2

  # `projection`----------------------------------------------------------------
  valid_projection_PESEL <- c(
    "PCA", "PCA_kurt", 
    #"fusedPCA", "fusedPCA_kurt", 
    "ICA", "ICA_kurt"
  )
  valid_projection_avgvar <- c(
    "PCA2", "PCA2_kurt", 
    #"fusedPCA2", "fusedPCA2_kurt", 
    "ICA2", "ICA2_kurt"
  )
  valid_projection <- c(valid_projection_PESEL, valid_projection_avgvar)
  if ("all" %in% projection) {
    projection <- valid_projection
  } else {
    projection <- unique(match.arg(projection, valid_projection, several.ok=TRUE))
  }
  base_projection <- unique(gsub("2", "", gsub("_kurt", "", projection)))

  # `out$measure_info` ---------------------------------------------------------
  # Rows are in the order of `projection`, like the columns of `out$measure`.
  m_info <- data.frame(name = projection)
  m_info$type <- "Leverage"
  m_info$projection <- gsub("2", "", gsub("_kurt", "", m_info$name))
  m_info$PESEL <- !grepl("2", m_info$name)
  m_info$kurt <- grepl("kurt", m_info$name)
  m_info$comps_mean_dt <- comps_mean_dt
  m_info$comps_var_dt <- comps_var_dt
  out$measure_info <- m_info

  # `nuisance`------------------------------------------------------------------
  if (identical(nuisance, "DCT4")) { 
    nuisance <- cbind(1, dct_bases(nrow(X), 4))
  } else {
    if (is.character(nuisance)) { stop("`nuisance` must be 'DCT4' or a numeric matrix.") }
  }
  do_nuisance <- !(is.null(nuisance) || isFALSE(nuisance) || identical(nuisance, 0))
  if (do_nuisance) { 
    nuisance <- validate_design_mat(nuisance, T_)
    design_const_mask <- apply(nuisance, 2, fMRItools::is_constant)
    if (!any(design_const_mask)) {
      # Without an intercept, every column should be centered already.
      X_scale <- max(abs(range(X)))
      n_uncentered <- sum(abs(colMeans(X)) > 1e-8 * X_scale)
      if (n_uncentered > 0) {
        warning(
          "No intercept detected in `nuisance`, yet ", n_uncentered, 
          " data column(s) (out of ", ncol(X), ") are not centered.\n"
        )
      }
    }
  }

  # Component detrending arguments. --------------------------------------------
  if (isTRUE(comps_mean_dt)) {
    comps_mean_dt <- 4
  } else if (isFALSE(comps_mean_dt)) { 
    comps_mean_dt <- 0
  } else {
    comps_mean_dt <- as.numeric(comps_mean_dt)
    stopifnot(is_integer(comps_mean_dt, nneg=TRUE))
  }
  if (isTRUE(comps_var_dt)) {
    comps_var_dt <- 4
  } else if (isFALSE(comps_var_dt)) { 
    comps_var_dt <- 0
  } else {
    comps_var_dt <- as.numeric(comps_var_dt)
    stopifnot(is_integer(comps_var_dt, nneg=TRUE))
  }
  comps_dt <- (comps_mean_dt > 0) || (comps_var_dt > 0)
  # if(!identical(fusedPCA_kwargs, NULL)){
  #   names(fusedPCA_kwargs) <- match.arg(
  #     names(fusedPCA_kwargs), c("lambda", "niter_max", "TOL", "verbose"),
  #     several.ok=TRUE)
  #   if(length(names(fusedPCA_kwargs)) != length(unique(names(fusedPCA_kwargs)))){
  #     stop("Duplicate fusedPCA_kwargs were given.")
  #   }
  # }

  # ----------------------------------------------------------------------------
  # Nuisance regression followed by centering & scaling. -----------------------
  # ----------------------------------------------------------------------------

  if (do_nuisance) { 
    if (verbose) { cat("Performing nuisance regression.\n") }
    X <- nuisance_regression(X, nuisance)
  }

  if (center || scale) {
    if (verbose) { 
      action <- c("Centering", "Scaling", "Centering and scaling")[1*center + 2*scale]
      cat(action, "the data columns.\n")
    }

    # Center & scale here, rather than calling `fMRItools::scale_med`, to save
    #   memory. Work on blocks of columns, and assign back into `X`, so that 
    #   no copy of the whole of `X` (or its transpose) is made.
    col_blocks <- function(n){ split(seq(n), ceiling(seq(n) / 2000)) }
    X_mad <- vector("numeric", ncol(X))
    for (cc in col_blocks(ncol(X))) {
      Xcc <- X[, cc, drop=FALSE]
      if (center) { Xcc <- Xcc - rep(colMedians(Xcc), each=T_) }
      if (scale) { X_mad[cc] <- 1.4826 * colMedians(abs(Xcc)) }
      if (center) { X[, cc] <- Xcc }
    }
    if (scale) {
      # Columns with a MAD of zero cannot be scaled. This happens if a column 
      #   has the same value at more than half of its observations. Mask these
      #   columns out, like the constant columns.
      X_mad0_mask <- X_mad <= 1e-8 * max(X_mad)
      if (any(X_mad0_mask)) {
        if (all(X_mad0_mask)) {
          stop("All data columns have a median absolute deviation (MAD) of zero.\n")
        }
        warning(
          "Removing ", sum(X_mad0_mask), " data columns (out of ", ncol(X), 
          ") with a median absolute deviation (MAD) of zero.\n"
        )
        X <- X[,!X_mad0_mask,drop=FALSE]
        X_mad <- X_mad[!X_mad0_mask]
        out$mask[out$mask == 1][X_mad0_mask] <- -2
      }
      for (cc in col_blocks(ncol(X))) {
        X[, cc] <- X[, cc, drop=FALSE] / rep(X_mad[cc], each=T_)
      }
    }
    rm(Xcc, X_mad)
  }

  # ----------------------------------------------------------------------------
  # Make projection. -----------------------------------------------------------
  # ----------------------------------------------------------------------------

  # Compute PESEL
  maxK_PCA <- 1
  if (any(valid_projection_PESEL %in% projection)) {
    if (verbose) { cat("Computing PESEL.\n") }
    nPCs_PESEL <- PESEL_nPCs(X, npc.max=ceiling(T_/2))
    if (nPCs_PESEL < 2) {
      warning(
        "PESEL estimates that there ", 
        ifelse(nPCs_PESEL == 1, "is only one component", "are no components"),
        ". Using two.\n"
      )
      nPCs_PESEL <- 2
    }
    maxK_PCA <- max(maxK_PCA, nPCs_PESEL)
  }

  # Compute PCA.
  if ("PCA" %in% base_projection){# || "fusedPCA" %in% base_projection) {
    if (verbose) { cat("Computing PCA.\n") }
    # Compute the SVD of X or XXt.
    # The full SVD of X is only needed if all the directions (V) are wanted. 
    #   Otherwise, get the scores (U) and singular values (D) from XXt, and 
    #   compute the directions of just the PCs which are kept, further below.
    if (get_dirs && full_PCA) {# || "fusedPCA" %in% base_projection) {
      out$PCA <- tryCatch(
        { svd(X)[c("u", "d", "v")] },
        error = function(cond) {
          message(cond)
          if (!requireNamespace("corpcor", quietly = TRUE)) {
            stop(
              "`svd` failed, and the backup routine `corpcor::fast.svd` ", 
              "is not available since the Package \"corpcor\" is needed. ",
              "Please install it.", call. = FALSE
            )
          }
          cat("Trying `corpcor::fast.svd`.\n")
          return(corpcor::fast.svd(X)[c("u", "d", "v")])
        }
      )
      names(out$PCA) <- toupper(names(out$PCA))
    } else {
      # Conserve memory by using `XXt`. It is symmetric, so use `eigen`, which
      #   is faster than `svd`: its eigenvectors are the PC scores (U), and
      #   its eigenvalues are the squared singular values of X.
      out$PCA <- tryCatch(
        { 
          XXt_eig <- eigen(tcrossprod(X), symmetric=TRUE)
          # Tiny negative eigenvalues can occur if X is not full rank.
          list(U = XXt_eig$vectors, D = sqrt(pmax(0, XXt_eig$values)))
        },
        error = function(cond) {
          message(cond)
          if (!requireNamespace("corpcor", quietly = TRUE)) {
            stop(
              "`eigen` failed, and the backup routine `corpcor::fast.svd` ", 
              "is not available since the Package \"corpcor\" is needed. ",
              "Please install it.", call. = FALSE
            )
          }
          cat("Trying `corpcor::fast.svd`.\n")
          XXt_svd <- corpcor::fast.svd(tcrossprod(X))
          return(list(U = XXt_svd$u, D = sqrt(XXt_svd$d)))
        }
      )
    }
    # Keep only the above-average variance/PESEL PCs (whichever is greater).
    if (any(valid_projection_PESEL %in% projection)) {
      out$PCA$nPCs_PESEL <- nPCs_PESEL
    }
    if (any(valid_projection_avgvar %in% projection)) {
      out$PCA$nPCs_avgvar <- max(1, sum(out$PCA$D^2 > mean(out$PCA$D^2)))
      maxK_PCA <- max(maxK_PCA, out$PCA$nPCs_avgvar)
    }
    # Identify which PCs have high kurtosis.
    if (any(c("PCA_kurt", "PCA2_kurt") %in% projection)) {
      out$PCA[c("kurt", "highkurt")] <- high_kurtosis(
        out$PCA$U[, seq(maxK_PCA), drop=FALSE], kurt_quantile=kurt_quantile, seed=seed, min_1=TRUE)
    }
  } else {
    # If computing ICA but not PCA or fusedPCA, just get the nPCs.
    if (any(valid_projection_PESEL %in% projection)) {
      out$PCA$nPCs_PESEL <- nPCs_PESEL
    }
    if (any(valid_projection_avgvar %in% projection)) {
      # Only the eigenvalues are needed.
      eig <- eigen(tcrossprod(X), symmetric=TRUE, only.values=TRUE)$values
      out$PCA$nPCs_avgvar <- max(1, sum(eig > mean(eig)))
    }
  }

  # # Compute fusedPCA.
  # if ("fusedPCA" %in% base_projection) {
  #   maxK_fusedPCA <- max(as.numeric(list(
  #     fusedPCA = out$PCA$nPCs_PESEL,
  #     fusedPCA_kurt = out$PCA$nPCs_PESEL,
  #     fusedPCA2 = out$PCA$nPCs_avgvar,
  #     fusedPCA2_kurt = out$PCA$nPCs_avgvar
  #   )[projection[grepl("fusedPCA", projection)]]))
  #   if (verbose) { cat("Computing fusedPCA.\n") }
  #   out$fusedPCA <- do.call(
  #     fusedPCA, 
  #     c(
  #       list(
  #         X=X, X.svd=out$PCA[c("U", "D", "V")], 
  #         K=maxK_fusedPCA, solve_directions=get_dirs
  #       ), 
  #       fusedPCA_kwargs
  #     )
  #   )
  #   out$fusedPCA$PC_exec_times <- NULL; out$fusedPCA$nItes <- NULL
  #   # V matrix from PCA no longer needed.
  #   if(!get_dirs){ out$PCA$V <- NULL }
    
  #   tf_const_mask <- apply(out$fusedPCA$u, 2, is_constant)
  #   if(any(tf_const_mask)){
  #     warning(
  #       "Warning: ", sum(tf_const_mask), " out of ", length(tf_const_mask),
  #       " fused PC scores are zero-variance.\n"
  #     )
  #   }
  #   names(out$fusedPCA)[names(out$fusedPCA) %in% c("u", "d", "v")] <- toupper(
  #     names(out$fusedPCA)[names(out$fusedPCA) %in% c("u", "d", "v")]
  #   )
  # }
  # # Identify which fused PCs have high kurtosis.
  # if (any(c("fusedPCA_kurt", "fusedPCA2_kurt") %in% projection)) {
  #   out$fusedPCA[c("kurt", "highkurt")]<- high_kurtosis(out$fusedPCA$U, kurt_quantile=kurt_quantile, seed=seed)
  # }

  # Remove extra PCA information.
  if (!is.null(out$PCA$U) && !full_PCA) {
    out$PCA$U <- out$PCA$U[, seq(maxK_PCA), drop=FALSE]
    out$PCA$D <- out$PCA$D[seq(maxK_PCA), drop=FALSE]
    if (get_dirs) {
      # Directions of the PCs which are kept: since X = U D V', V = X' U D^(-1).
      out$PCA$V <- crossprod(X, out$PCA$U)
      for (kk in seq(maxK_PCA)) {
        # (A PC with no variance has no direction.)
        out$PCA$V[, kk] <- if (out$PCA$D[kk] > 1e-8 * out$PCA$D[1]) {
          out$PCA$V[, kk] / out$PCA$D[kk]
        } else {
          0
        }
      }
      out$PCA <- out$PCA[c("U", "D", "V", setdiff(names(out$PCA), c("U", "D", "V")))]
    }
  }

  # Compute ICA
  if ("ICA" %in% base_projection) {
    if (!requireNamespace("fastICA", quietly = TRUE)) {
      stop("Package \"fastICA\" needed to compute the ICA. Please install it.", call. = FALSE)
    }

    # Independent components are not nested or ordered: the first few ICs of a
    #   higher-order ICA are not the ICs of a lower-order ICA. So compute a
    #   separate ICA for each number of components: `out$ICA` with the number
    #   from PESEL, and `out$ICA2` with the number of above-average variance PCs.
    do_ICA <- c(
      ICA = any(c("ICA", "ICA_kurt") %in% projection),
      ICA2 = any(c("ICA2", "ICA2_kurt") %in% projection)
    )
    nICs <- c(ICA = out$PCA$nPCs_PESEL, ICA2 = out$PCA$nPCs_avgvar)
    for (ICA_ii in names(do_ICA)[do_ICA]) {
      nICs_ii <- nICs[[ICA_ii]]
      # Do not repeat the ICA if both would have the same number of components.
      if (ICA_ii == "ICA2" && do_ICA[["ICA"]] && nICs_ii == nICs[["ICA"]]) {
        out$ICA2 <- out$ICA
        next
      }

      if (verbose) { cat("Computing ICA with", nICs_ii, "components.\n" ) }
      ICA_ii_out <- with_seed(
        seed, fastICA::fastICA(t(X), nICs_ii, method=ICA_method)
      )[c("S", "A")]
      names(ICA_ii_out)[names(ICA_ii_out)=="A"] <- "M"
      ICA_ii_out$M <- t(ICA_ii_out$M)

      # Issue due to rank. Does this still happen w/ fastICA?
      if (ncol(ICA_ii_out$M) < nICs_ii) {
        cat("Rank issue with ICA: adding constant zero columns.\n")
        K_missing <- nICs_ii - ncol(ICA_ii_out$M)
        ICA_ii_out$M <- cbind(ICA_ii_out$M, matrix(0, nrow=nrow(ICA_ii_out$M), ncol=K_missing))
        ICA_ii_out$S <- cbind(ICA_ii_out$S, matrix(0, nrow=nrow(ICA_ii_out$S), ncol=K_missing))
      }

      if (any(c("ICA_kurt", "ICA2_kurt") %in% projection)) {
        ICA_ii_out[c("kurt", "highkurt")] <- high_kurtosis(
          ICA_ii_out$M, kurt_quantile=kurt_quantile, seed=seed
        )
      }

      if(!get_dirs){ ICA_ii_out$S <- NULL }
      out[[ICA_ii]] <- ICA_ii_out
    }
    rm(ICA_ii_out)
  }

  if (comps_dt) {
    if (!is.null(out$PCA$U)) { 
      # Only the PCs which can be used. (With `full_PCA`, `U` has them all.)
      out$PCA$U_dt <- apply(
        out$PCA$U[, seq(maxK_PCA), drop=FALSE], 2, 
        rob_stabilize, center=comps_mean_dt, scale=comps_var_dt
      )
      out$PCA[c("kurt_dt", "highkurt_dt")] <- high_kurtosis(
        out$PCA$U_dt, kurt_quantile=kurt_quantile, seed=seed
      )
    }
    for (ICA_ii in c("ICA", "ICA2")) {
      if (!is.null(out[[ICA_ii]]$M)) { 
        out[[ICA_ii]]$M_dt <- apply(
          out[[ICA_ii]]$M, 2, rob_stabilize, center=comps_mean_dt, scale=comps_var_dt
        )
        out[[ICA_ii]][c("kurt_dt", "highkurt_dt")] <- high_kurtosis(
          out[[ICA_ii]]$M_dt, kurt_quantile=kurt_quantile, seed=seed
        )
      }
    }
  }

  rm(X); gc()

  # ----------------------------------------------------------------------------
  # Compute leverage. ----------------------------------------------------------
  # ----------------------------------------------------------------------------

  if (verbose) { cat("Computing leverage.\n") }

  for (ii in seq(length(projection))) {
    proj_ii <- projection[ii]
    # The entry of `out` with the components: "PCA", "ICA", or "ICA2".
    base_ii <- gsub("_kurt", "", proj_ii)
    if (grepl("PCA", base_ii)) { base_ii <- "PCA" }
    scores_ii <- paste0(
      ifelse(grepl("ICA", proj_ii), "M", "U"), 
      ifelse(!isFALSE(comps_dt), "_dt", "")
    )
    highkurt_ii <- paste0("highkurt", ifelse(comps_dt, "_dt", ""))

    # Make projection.
    nComps_ii <- ifelse(grepl("2", proj_ii), out$PCA$nPCs_avgvar, out$PCA$nPCs_PESEL)
    if (grepl("kurt", proj_ii)) {
      # If no component has high kurtosis: PCA without component detrending
      #   uses the PC with the highest kurtosis. Otherwise, none is used.
      Comps_ii <- highkurt_comps(
        out[[base_ii]][[paste0("kurt", ifelse(comps_dt, "_dt", ""))]],
        out[[base_ii]][[highkurt_ii]], nComps_ii,
        min_1 = (base_ii == "PCA") && !comps_dt
      )
    } else {
      Comps_ii <- seq(nComps_ii)
    }

    if (grepl("kurt", proj_ii) && length(Comps_ii) < 1) {
      # No high-kurtosis components: no outliers!
      result_ii <- list(
        meas = rep(0, T_), 
        cut = NA, 
        flag = rep(FALSE, T_)
      )
    } else {
      Comps_ii <- out[[base_ii]][[scores_ii]][, Comps_ii, drop=FALSE]
      # Compute leverage.
      result_ii <- leverage(Comps=Comps_ii, median_cutoff=cutoff)
    }
    out$measure[[proj_ii]] <- result_ii$meas
    if (get_outliers) {
      out$outlier_cutoff[[proj_ii]] <- result_ii$cut
      out$outlier_flag[[proj_ii]] <- result_ii$flag
    }
  }

  # ----------------------------------------------------------------------------
  # Format output. -------------------------------------------------------------
  # ----------------------------------------------------------------------------

  out$measure <- as.data.frame(out$measure)
  if (length(out$outlier_cutoff) > 0) {
    out$outlier_cutoff <- as.data.frame(out$outlier_cutoff)
  } else {
    out$outlier_cutoff <- NULL
  }
  if (length(out$outlier_flag) > 0) {
    out$outlier_flag <- as.data.frame(out$outlier_flag)
  } else {
    out$outlier_flag <- NULL
  }

  out <- out[!vapply(out, is.null, FALSE)]
 
  structure(out, class="IDvols_projection_multi")
}