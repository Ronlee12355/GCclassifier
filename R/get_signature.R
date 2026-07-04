#' Extract Signature Genes of a Gastric Cancer Subtyping System
#'
#' @description
#' Retrieves the full list of signature genes used by a given gastric cancer
#' molecular subtyping classifier. Gene symbols are returned alongside their
#' corresponding Entrez IDs to facilitate downstream analyses such as pathway
#' enrichment or cross-platform mapping.
#'
#' @param method character string specifying the subtyping system whose
#'   signature genes should be returned. One of \code{"EMP"}, \code{"TCGA"},
#'   or \code{"ACRG"}. Default is \code{"EMP"}.
#'
#' @return A \code{data.frame} with three columns:
#'   \describe{
#'     \item{Symbol}{gene symbol (HGNC symbol)}
#'     \item{Entrez}{Entrez gene ID (mapped via \code{org.Hs.eg.db})}
#'     \item{Method}{the subtyping system the gene belongs to}
#'   }
#'
#' @export
#' @importFrom AnnotationDbi mapIds
#' @import org.Hs.eg.db
#'
#' @examples
#' sig <- get_signature(method = "EMP")
#' head(sig)
get_signature <- function(method = 'EMP') {
  if (is.null(method)) {
    stop('Choose which molecular subtype signature genes should be reported')
  }
  if (!(method %in% c('EMP', 'TCGA', 'ACRG'))) {
    stop("The molecular subtype should be among 'EMP','TCGA' and 'ACRG'")
  }

  if (method == 'EMP') {
    ex <- gc.mp$required.gene
  } else if (method == 'TCGA') {
    ex <- gc.tcga$required.gene
  } else if (method == 'ACRG'){
    ex <- gc.acrg.emt$required.gene
  }
  ex.id <- suppressMessages(
    AnnotationDbi::mapIds(
      org.Hs.eg.db,
      keys = ex,
      keytype = 'SYMBOL',
      column = 'ENTREZID'
    )
  )
  res <- data.frame('Symbol' = ex, 'Entrez' = ex.id, 'Method' = as.character(method))
  rownames(res) <- NULL
  return(res)
}
