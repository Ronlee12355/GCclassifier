#' @title GCclassifier: Molecular Subtyping of Gastric Cancer
#'
#' @description
#' GCclassifier predicts the molecular subtype of gastric cancer (GC)
#' samples from log2-transformed gene expression profiles (GEPs). Gastric
#' cancer is a heterogeneous disease that can be stratified into
#' biologically and clinically distinct molecular subtypes, each with
#' characteristic genomic alterations and prognostic implications.
#'
#' Three established subtyping systems are implemented:
#'
#' \strong{EMP} (Epithelial–Mesenchymal Phenotype) \cr
#' Classifies tumours into two subtypes — EP (epithelial phenotype) and MP
#' (mesenchymal phenotype). MP tumours are associated with significantly
#' worse overall and disease-free survival. The underlying random forest
#' classifier uses prognostic signatures from Oh et al. (2018). A sample
#' is assigned to MP when the predicted probability of MP meets or exceeds
#' the Youden-index threshold (trained on the TCGA-STAD cohort) or a
#' user-specified cutoff; otherwise it is assigned to EP.
#'
#' \strong{ACRG} (Asian Cancer Research Group) \cr
#' A multi-step classifier based on Cristescu et al. (2015). First, a
#' random forest model distinguishes MSI and MSS/EMT subtypes using the
#' published signature genes. The remaining samples are then stratified by
#' the Z-normalized expression of two TP53-activity reporter genes (MDM2
#' and CDKN1A): samples scoring above the Youden-index threshold
#' (TCGA-STAD) are labelled MSS/TP53+, those below are labelled
#' MSS/TP53-.
#'
#' \strong{TCGA} (The Cancer Genome Atlas) \cr
#' The top 200 signature genes per subtype from the TCGA-STAD cohort are
#' used to train a random forest classifier (TCGA Network, 2014). Each
#' sample is assigned the subtype with the highest posterior probability.
#' If all four probabilities fall below the user-specified
#' \code{minPosterior} threshold, the sample is labelled \code{NA} (not
#' assignable).
#'
#' A Shiny web interface is provided via \code{\link{classifyGC_interface}()}
#' for interactive use, parameter setting, data upload, and result download.
#'
#' @references
#' Oh, S.C., Sohn, B.H., Cheong, J.H. et al. (2018). Clinical and genomic
#' landscape of gastric cancer with a mesenchymal phenotype. \emph{Nature
#' Communications}, 9, 1777. \doi{10.1038/s41467-018-04179-8}
#'
#' Cristescu, R., Lee, J., Nebozhyn, M. et al. (2015). Molecular analysis
#' of gastric cancer identifies subtypes associated with distinct clinical
#' outcomes. \emph{Nature Medicine}, 21, 449–456.
#' \doi{10.1038/nm.3850}
#'
#' The Cancer Genome Atlas Research Network (2014). Comprehensive molecular
#' characterization of gastric adenocarcinoma. \emph{Nature}, 513,
#' 202–209. \doi{10.1038/nature13480}
#'
#' @name GCclassifier
"_PACKAGE"
