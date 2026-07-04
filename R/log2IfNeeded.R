#' Log2-Transform Gene Expression Data (If on Linear Scale)
#'
#' @description
#' Checks whether gene expression data are on the linear (unlogged) scale
#' and, if so, applies a log2(x + 1) transformation. The detection heuristic
#' examines the distribution of expression values: a log2 transformation is
#' triggered when the 99th percentile exceeds 100, or when the data span a
#' wide dynamic range with positive values consistent with raw counts. If
#' the data already appear to be log2-transformed, they are returned
#' unchanged.
#'
#' @param df a numeric \code{data.frame} or \code{matrix} of gene expression
#'   values to be assessed and, if necessary, log2-transformed.
#'
#' @return A \code{data.frame} or \code{matrix} of the same dimensions as
#'   \code{df}, log2-transformed if the input was judged to be on the linear
#'   scale, or unchanged otherwise. Negative values in the input (if any)
#'   are replaced with \code{NA} before transformation.
#'
#' @note
#' This function is called internally by \code{\link{classifyGC}} and
#' \code{\link{probe_to_symbol}}. Most users will not need to call it
#' directly.
#'
#' @export
#'
log2IfNeeded <- function(df = NULL) {
  if (is.null(df)) {
    stop("Data frame/matrix 'df' has not been specified")
  }
  qx <-
    as.numeric(quantile(df, c(0., 0.25, 0.5, 0.75, 0.99, 1.0), na.rm = T))
  LogC <- (qx[5] > 100) ||
    (qx[6] - qx[1] > 50 && qx[2] > 0) ||
    (qx[2] > 0 && qx[2] < 1 && qx[4] > 1 && qx[4] < 2)
  if (LogC) {
    message('Performing log2 transformation ......')
    df[which(df < 0)] <- NA
    res <- log2(df + 1)
    return(res)
  } else{
    message('log2 transformation not needed')
    res <- df
    return(res)
  }
}
