#' @title Launch the Shiny Web Interface for Gastric Cancer Subtyping
#'
#' @description
#' Starts an interactive Shiny application that provides a graphical user
#' interface for gastric cancer molecular subtype prediction. Users can
#' upload their own gene expression data, configure classification
#' parameters, run predictions, and download the results — all through
#' the web browser without writing R code. The maximum upload file size
#' is 30 MB.
#'
#' @export
#' @import shiny
#'
#' @examples
#' if (interactive()) {
#'     classifyGC_interface()
#' }
classifyGC_interface <- function() {
  appDir <- system.file('shiny', package = 'GCclassifier')

  if (appDir == '') {
    stop('Could not load shiny directory. Try re-install `GCclassifier`')
  }

  shiny::runApp(appDir, display.mode = 'normal')
}
