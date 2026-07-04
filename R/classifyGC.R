#' @title Predict Gastric Cancer Molecular Subtypes
#'
#' @description
#' Predict the molecular subtype of gastric cancer samples from
#' log2-transformed gene expression profiles. Three classification
#' systems are supported: EMP, ACRG, and TCGA. Each system is based on
#' a random forest model trained on published signature genes.
#'
#' @param Expr a numeric \code{data.frame} or \code{matrix} of log2-transformed
#'   gene expression values. Rows are genes, columns are samples. Row names
#'   (gene identifiers) and column names (sample identifiers) must be
#'   non-empty. The expression values must be non-negative and contain no
#'   missing values (\code{NA}).
#' @param method character string specifying the classification system.
#'   One of \code{"EMP"}, \code{"ACRG"}, or \code{"TCGA"}. Default is
#'   \code{"EMP"}.
#' @param idType character string specifying the gene identifier type used
#'   in \code{Expr} row names. One of \code{"SYMBOL"}, \code{"ENSEMBL"},
#'   \code{"ENTREZID"}, or \code{"REFSEQ"}. If not \code{"SYMBOL"}, gene
#'   identifiers are automatically converted to gene symbols via
#'   \code{org.Hs.eg.db}. Default is \code{"SYMBOL"}.
#' @param minPosterior numeric value between 0 and 1. The minimum posterior
#'   probability required to assign a subtype label. In the TCGA system,
#'   samples whose maximum subtype probability falls below this threshold
#'   are assigned \code{NA}. When \code{useMinPosterior = TRUE}, this
#'   threshold is also applied to the EMP system instead of the built-in
#'   Youden-index cutoff. Default is 0.5.
#' @param useMinPosterior logical. If \code{TRUE}, the \code{minPosterior}
#'   threshold replaces the default Youden-index cutoff for the EMP
#'   classifier. Has no effect for ACRG. Default is \code{FALSE}.
#' @param maxp optional integer passed to the \code{maxp} argument of
#'   \code{\link[impute]{impute.knn}}. Controls the maximum number of
#'   genes used for k-nearest-neighbour imputation when missing signature
#'   genes need to be filled. Defaults to the total number of rows in the
#'   expression matrix.
#' @param verbose logical. If \code{TRUE} (default), progress messages are
#'   printed at each step.
#'
#' @return A \code{data.frame} with the column \code{sample} and the
#'   predicted subtype in column \code{subtype}. For the EMP and TCGA
#'   methods, additional columns report the posterior probability of each
#'   subtype (rounded to two decimal places; values >0.99 and <0.01 are
#'   displayed as \code{"> 0.99"} and \code{"< 0.01"}, respectively).
#'
#' @section Classification systems:
#' \describe{
#'   \item{EMP}{Epithelial–Mesenchymal Phenotype (Oh et al., 2018).
#'     Two subtypes: \strong{EP} (epithelial) and \strong{MP} (mesenchymal).
#'     MP is associated with poor prognosis.}
#'   \item{ACRG}{Asian Cancer Research Group (Cristescu et al., 2015).
#'     Four subtypes: \strong{MSI}, \strong{MSS/EMT}, \strong{MSS/TP53+},
#'     and \strong{MSS/TP53-}.}
#'   \item{TCGA}{The Cancer Genome Atlas (TCGA Network, 2014).
#'     Four subtypes: \strong{CIN}, \strong{EBV}, \strong{GS}, and
#'     \strong{MSI}. Samples below \code{minPosterior} are unclassified.}
#' }
#'
#' @section Missing genes and imputation:
#' Signature genes absent from \code{Expr} are imputed via k-nearest-neighbour
#' imputation (\code{\link[impute]{impute.knn}}). At least 90\% of the
#' required signature genes must be present in the input data; otherwise the
#' function stops with an error. Rows with zero median absolute deviation
#' (MAD) are removed before imputation.
#'
#' @section Log2 transformation:
#' If the input data appear to be on the linear scale (detected by
#' examining data quantiles), a log2(x + 1) transformation is applied
#' automatically before classification.
#'
#' @importFrom impute impute.knn
#' @importFrom stats predict
#' @importFrom dplyr filter group_by summarize_all case_when mutate left_join pull
#' @importFrom magrittr %>%
#' @importFrom AnnotationDbi mapIds
#' @import randomForest
#' @import org.Hs.eg.db
#' @export
#'
#' @references Oh, S.C., Sohn, B.H., Cheong, JH. et al. Clinical and genomic landscape of gastric
#' cancer with a mesenchymal phenotype. Nat Commun 9, 1777 (2018).
#' https://doi.org/10.1038/s41467-018-04179-8.
#' @references Cristescu, R., Lee, J., Nebozhyn, M. et al. Molecular analysis of gastric cancer
#' identifies subtypes associated with distinct clinical outcomes. Nat Med 21, 449–456 (2015).
#' https://doi.org/10.1038/nm.3850.
#' @references The Cancer Genome Atlas Research Network. Comprehensive molecular characterization of
#' gastric adenocarcinoma. Nature 513, 202–209 (2014).
#' https://doi.org/10.1038/nature13480
#'
#' @examples
#' data("GSE62254")
#' result <- classifyGC(Expr = GSE62254, method = "ACRG", idType = "SYMBOL")


classifyGC <- function(Expr = NULL,
                       method = "EMP",
                       idType = "SYMBOL",
                       minPosterior = 0.5,
                       useMinPosterior = FALSE,
                       maxp = NULL,
                       verbose = TRUE) {

  ## 1. Check input
  if (isTRUE(verbose)) {
    message('Checking input dataset and parameters......')
  }
  if (!is.matrix(Expr) && !is.data.frame(Expr)) {
    stop('Only gene expression profile in dataframe or matrix format is accepted.')
  }
  if (is.null(rownames(Expr)) || is.null(colnames(Expr))) {
    stop('Rownames and colnames are madatory in gene expression profiles.')
  }
  if (sum(apply(Expr, 2, is.numeric)) != ncol(Expr)) {
    stop('Only numeric values in gene expression profile is accepted.')
  }
  if (any(Expr < 0, na.rm = T)) {
    stop('Gene expression profiles cannot contain any negative value(s).')
  }
  if (any(is.na(Expr))) {
    stop('Gene expression profiles cannot contain any NA value(s).')
  }
  if (sum(c("SYMBOL", "ENSEMBL", "ENTREZID", "REFSEQ") %in% colnames(Expr)) != 0) {
    stop(
      'Sample names in expression profiles should not contain "SYMBOL", "ENSEMBL", "ENTREZID" and "REFSEQ".'
    )
  }
  if(ncol(Expr) <= 1){
    stop('The sample size of expression profiles should be larger than one.')
  }
  if (is.matrix(Expr)) {
    message('Transforming the input gene expression profiles into dataframe format.')
    Expr <- as.data.frame(Expr)
  }

  Expr <- Expr[apply(Expr, 1, function(x) {
    mad(x) > 0
  }), ]

  ## 2. Process parameters
  if (is.null(method) ||
      !(method %in% c("ACRG", "EMP", "TCGA")) || length(method) != 1) {
    stop('method should be one of "ACRG", "EMP" and "TCGA".')
  }
  if (is.null(idType) ||
      length(idType) != 1 ||
      !(idType %in% c("SYMBOL", "ENSEMBL", "ENTREZID", "REFSEQ"))) {
    stop('idType should be one of "SYMBOL", "ENSEMBL", "ENTREZID", "REFSEQ".')
  }

  if(method == 'TCGA'){
    if(minPosterior < 0 || minPosterior > 1 || !is.numeric(minPosterior)){
      stop('minPosterior should between 0 to 1.')
    }
  }

  if(isTRUE(useMinPosterior)){
    if(minPosterior < 0 || minPosterior > 1 || !is.numeric(minPosterior)){
      stop('minPosterior should between 0 to 1.')
    }
  }

  ## 3. Convert gene id to gene symbol
  if (idType != 'SYMBOL') {
    if (isTRUE(verbose)) {
      message('Converting gene ids to gene symbols......')
    }
    Expr[[idType]] <- suppressMessages(
      AnnotationDbi::mapIds(
        org.Hs.eg.db,
        keys = rownames(Expr),
        keytype = idType,
        column = 'SYMBOL'
      )
    )
    Expr <-
      Expr %>% filter(!is.na(get(idType))) %>% group_by(get(idType)) %>%
      summarize_all(max) %>% as.data.frame()
    rownames(Expr) <- NULL
    rownames(Expr) <- Expr[[idType]]
    Expr <- Expr[, sapply(Expr, is.numeric)]
  }

  if (isTRUE(toLog2(df = Expr))) {
    if (isTRUE(verbose)) {
      message('Performing log2 transformation......')
    }
    Expr <- log2(Expr + 1)
  }
  ## 4. Impute gene expression
  if (method == 'EMP') {
    gene_in_model <- gc.mp$required.gene %in% rownames(Expr)
    if(sum(gene_in_model) < length(gc.mp$required.gene)*0.9){
      pct <- 1 - (sum(gene_in_model)/length(gc.mp$required.gene))
      stop(paste0(round(pct, digits = 3)*100, '% required genes were missing, please check your expression profiles. (10% missing max)'))
    }
    if (sum(gene_in_model) < length(gc.mp$required.gene)) {
      gene_not_in_expr <- gc.mp$required.gene[!gene_in_model]
      tmpExpr <- data.frame(matrix(
        NA,
        nrow = length(gene_not_in_expr),
        ncol = ncol(Expr)
      ))
      rownames(tmpExpr) <- gene_not_in_expr
      colnames(tmpExpr) <- colnames(Expr)
      Expr_impute <- rbind(Expr, tmpExpr)
      if (is.null(maxp)) {
        maxp <- nrow(Expr_impute)
      }
      if (isTRUE(verbose)) {
        message('Imputing missing data......')
      }
      Expr_impute <- suppressMessages(impute::impute.knn(
        as.matrix(Expr_impute),
        maxp = maxp,
        rowmax = 1
      )$data)
      Expr_impute <-
        as.data.frame(Expr_impute[gc.mp$required.gene, ])
    } else{
      Expr_impute <- Expr
    }

  } else if(method == 'ACRG'){
    gene_in_model <- gc.acrg.emt$required.gene %in% rownames(Expr)
    if(sum(gene_in_model) < length(gc.acrg.emt$required.gene)*0.9){
      pct <- 1 - (sum(gene_in_model)/length(gc.acrg.emt$required.gene))
      stop(paste0(round(pct, digits = 3)*100, '% required genes were missing, please check your expression profiles. (10% missing max)'))
    }
    if (sum(gene_in_model) < length(gc.acrg.emt$required.gene)) {
      gene_not_in_expr <- gc.acrg.emt$required.gene[!gene_in_model]
      tmpExpr <- data.frame(matrix(
        NA,
        nrow = length(gene_not_in_expr),
        ncol = ncol(Expr)
      ))
      rownames(tmpExpr) <- gene_not_in_expr
      colnames(tmpExpr) <- colnames(Expr)
      Expr_impute <- rbind(Expr, tmpExpr)
      if (is.null(maxp)) {
        maxp <- nrow(Expr_impute)
      }
      if (isTRUE(verbose)) {
        message('Imputing missing data......')
      }
      Expr_impute <- suppressMessages(impute::impute.knn(
        as.matrix(Expr_impute),
        maxp = maxp,
        rowmax = 1
      )$data)
      Expr_impute <-
        as.data.frame(Expr_impute[gc.acrg.emt$required.gene, ])
    } else{
      Expr_impute <- Expr
    }

  } else if(method == 'TCGA'){
    gene_in_model <- gc.tcga$required.gene %in% rownames(Expr)
    if(sum(gene_in_model) < length(gc.tcga$required.gene)*0.9){
      pct <- 1 - (sum(gene_in_model)/length(gc.tcga$required.gene))
      stop(paste0(round(pct, digits = 3)*100, '% required genes were missing, please check your expression profiles.  (10% missing max)'))
    }
    if (sum(gene_in_model) < length(gc.tcga$required.gene)) {
      gene_not_in_expr <- gc.tcga$required.gene[!gene_in_model]
      tmpExpr <- data.frame(matrix(
        NA,
        nrow = length(gene_not_in_expr),
        ncol = ncol(Expr)
      ))
      rownames(tmpExpr) <- gene_not_in_expr
      colnames(tmpExpr) <- colnames(Expr)
      Expr_impute <- rbind(Expr, tmpExpr)
      if (is.null(maxp)) {
        maxp <- nrow(Expr_impute)
      }
      if (isTRUE(verbose)) {
        message('Imputing missing data......')
      }
      Expr_impute <- suppressMessages(impute::impute.knn(
        as.matrix(Expr_impute),
        maxp = maxp,
        rowmax = 1
      )$data)
      Expr_impute <-
        as.data.frame(Expr_impute[gc.tcga$required.gene, ])
    } else{
      Expr_impute <- Expr
    }
  }

  ## 5. Making prediction
  if (isTRUE(verbose)) {
    message('Making molecular subtype prediction......')
  }
  res <- data.frame("sample" = colnames(Expr_impute))
  if (method == "EMP") {
    pred.prob <- predict(gc.mp$MP.EP,
                         Expr_impute[gc.mp$required.gene,] %>% t() %>% scale() %>% as.data.frame(),
                         type = 'prob')
    if(isTRUE(useMinPosterior)){
      res$subtype <- ifelse(pred.prob[, 2] >= minPosterior, 'MP', 'EP')
    }else{
      res$subtype <- ifelse(pred.prob[, 2] >= gc.mp$MP.EP.youden.index, 'MP', 'EP')
    }
    res$EP <- pred.prob[, 1] %>% round(digits = 2) %>% value2label()
    res$MP <- pred.prob[, 2] %>% round(digits = 2) %>% value2label()

  } else if(method == "ACRG"){
    res$MSI.EMT <- predict(gc.acrg.emt$MSI.EMT,
                           Expr_impute %>% t() %>% scale() %>% as.data.frame())

    if(sum(res$MSI.EMT %in% c('MSS/TP53+', 'MSS/TP53-')) > 1){
      tmp <-
        res[res$MSI.EMT %in% c('MSS/TP53+', 'MSS/TP53-'), 'sample', drop = F]
      Expr.tmp <- Expr_impute[rownames(gc.acrg.emt$TP53$importance),] %>% t() %>% scale() %>% t() %>% as.data.frame()
      tmp$TP53.score <- Expr.tmp[, tmp$sample] %>% t() %>% as.data.frame() %>%
        dplyr::mutate(score=(MDM2+CDKN1A)/2) %>% dplyr::pull(score)
      # tmp$TP53.score <- Expr_impute[rownames(gc.acrg.emt$TP53$importance), tmp$sample] %>% t() %>%
      #   scale() %>% as.data.frame() %>% dplyr::mutate(score=(MDM2+CDKN1A)/2) %>% dplyr::pull(score)

      tmp$TP53 <- ifelse(tmp$TP53.score >= gc.acrg.emt$ACRG.youden.index,
                         'MSS/TP53+',
                         'MSS/TP53-')

      res <- res %>% left_join(tmp[, c('sample', 'TP53')], by = 'sample')

      res <- res %>% dplyr::mutate(subtype = dplyr::case_when(
        is.na(TP53) ~ as.character(MSI.EMT),
        !is.na(TP53) ~ as.character(TP53)
      ))
    }else{
      res$subtype <- res$MSI.EMT
    }
    res <- res[, c('sample', 'subtype')]

  } else if(method == "TCGA"){
    res$subtype <- predict(
      gc.tcga$TCGA,
      Expr_impute[gc.tcga$required.gene,] %>% t() %>% scale() %>% as.data.frame()
    )
    res.tmp <- as.data.frame(predict(
      gc.tcga$TCGA,
      Expr_impute[gc.tcga$required.gene, ] %>% t() %>% scale() %>% as.data.frame(),
      type = "prob"
    ))
    res.tmp.label <- sapply(res.tmp, function(x) {
      round(x, digits = 2) %>% value2label()
    }) %>% as.data.frame()
    rownames(res) <- NULL
    res$subtype[which(apply(res.tmp, 1, max) < minPosterior)] <- NA
    res <- cbind(res, res.tmp.label)
  }
  return(res)
}
