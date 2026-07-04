#' Gene Expression Profile of Gastric Cancer Cohort GSE62254
#'
#' A gene expression dataset of 300 primary gastric cancer samples from the
#' GEO series GSE62254 (Cristescu et al., 2015). Expression values are
#' log2-transformed. This dataset is a subset of the full series containing
#' 1,055 gene symbols selected for molecular subtyping.
#'
#' @format A \code{data.frame} with 1,055 rows (gene symbols) and 300 columns
#'   (samples). Row names are HGNC gene symbols.
#' @source \url{https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE62254}
#' @references
#' Cristescu, R., Lee, J., Nebozhyn, M. et al. (2015). Molecular analysis
#' of gastric cancer identifies subtypes associated with distinct clinical
#' outcomes. \emph{Nature Medicine}, 21, 449–456.
"GSE62254"


#' Phenotype and Subtype Annotations for GSE62254
#'
#' Clinical annotation for the 300 gastric cancer samples in
#' \code{\link{GSE62254}}, including molecular subtype labels from the EMP
#' and ACRG systems as well as survival outcomes.
#'
#' @format A \code{data.frame} with 300 rows and 7 columns:
#' \describe{
#'   \item{GEO_ID}{GEO sample accession number}
#'   \item{Subgroup}{molecular subtype according to the EMP system
#'     (\code{"EP"} or \code{"MP"})}
#'   \item{Recur}{recurrence indicator (1 = recurrence)}
#'   \item{DFS.m}{disease-free survival in months}
#'   \item{Death}{death indicator (1 = death)}
#'   \item{OS.m}{overall survival in months}
#'   \item{ACRG.sub}{molecular subtype according to the ACRG system
#'     (\code{"MSI"}, \code{"MSS/EMT"}, \code{"MSS/TP53+"}, or
#'     \code{"MSS/TP53-"})}
#' }
#' @source \url{https://www.nature.com/articles/nm.3850}
#' @references
#' Cristescu, R., Lee, J., Nebozhyn, M. et al. (2015). Molecular analysis
#' of gastric cancer identifies subtypes associated with distinct clinical
#' outcomes. \emph{Nature Medicine}, 21, 449–456.
"GSE62254_subtype"


#' Gene Expression Profile of Gastric Cancer Cohort GSE26901
#'
#' A gene expression dataset of 109 primary gastric cancer samples from the
#' GEO series GSE26901 (Oh et al., 2018). Expression values are
#' log2-transformed and span 19,236 gene symbols. This dataset is well
#' suited for validating EMP-based mesenchymal phenotype predictions.
#'
#' @format A \code{data.frame} with 19,236 rows (gene symbols) and 109
#'   columns (samples). Row names are HGNC gene symbols.
#' @source \url{https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE26901}
#' @references
#' Oh, S.C., Sohn, B.H., Cheong, J.H. et al. (2018). Clinical and genomic
#' landscape of gastric cancer with a mesenchymal phenotype. \emph{Nature
#' Communications}, 9, 1777.
"GSE26901"

#' Phenotype and Subtype Annotations for GSE26901
#'
#' Clinical annotation for the 109 gastric cancer samples in
#' \code{\link{GSE26901}}, including molecular subtype labels from the EMP
#' system, clinicopathological variables, and survival outcomes.
#'
#' @format A \code{data.frame} with 109 rows and 12 columns:
#' \describe{
#'   \item{Patients_ID}{patient identifier}
#'   \item{Subgroup}{molecular subtype according to the EMP system
#'     (\code{"EP"} or \code{"MP"})}
#'   \item{Sex}{sex (\code{"M"} = male, \code{"F"} = female)}
#'   \item{Age}{age at diagnosis}
#'   \item{AJCC.stage}{AJCC TNM stage}
#'   \item{M.stage}{distant metastasis status (0 = absent, 1 = present)}
#'   \item{Death (1=yes, 0=no)}{death indicator}
#'   \item{OS.m}{overall survival in months}
#'   \item{Recurrence (1=yes, 0=no)}{recurrence indicator}
#'   \item{RFS.m}{recurrence-free survival in months}
#'   \item{Adjuvant.chemo}{adjuvant chemotherapy received}
#'   \item{geo_accession}{GEO sample accession number}
#' }
#' @source \url{https://www.nature.com/articles/s41467-018-04179-8}
#' @references
#' Oh, S.C., Sohn, B.H., Cheong, J.H. et al. (2018). Clinical and genomic
#' landscape of gastric cancer with a mesenchymal phenotype. \emph{Nature
#' Communications}, 9, 1777.
"GSE26901_subtype"
