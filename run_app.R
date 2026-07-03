#' Launch the Interactive Image Similarity Search App
#'
#' Starts a Shiny web application that allows users to upload a query image
#' and find visually similar images from a dataset using the Findrly package.
#'
#' The app provides an intuitive interface to:
#' \itemize{
#'   \item Upload a query image (JPG/PNG)
#'   \item Specify a dataset folder containing images
#'   \item Choose dimensionality reduction (PCA or UMAP)
#'   \item Optionally enable K-means clustering for faster search
#'   \item View the most similar images interactively
#' }
#'
#' This function launches the app in a browser window.
#'
#' @details
#' The Shiny app is bundled within the package under the \code{shiny/} directory.
#' It uses the \code{image_search()} function as the backend engine.
#'
#' @return Launches a Shiny application (no return value)
#'
#' @examples
#' \dontrun{
#' run_app()
#' }
#'
#' @export
run_app <- function()
{
  app_dir <- system.file("shiny", package = "Findrly")
  
  if (app_dir == "") {
    stop("Could not find Shiny app")
  }
  
  shiny::runApp(app_dir, display.mode = "normal")
}