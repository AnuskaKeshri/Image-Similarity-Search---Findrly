#' Load image and resize 
#'
#' @param path Path to image file
#' @return Image array
#' @export
load_image <- function(path)
{
  if (grepl("\\.jpg$|\\.jpeg$", path, ignore.case = TRUE)) {
    img <- jpeg::readJPEG(path)
  } else if (grepl("\\.png$", path, ignore.case = TRUE)) {
    img <- png::readPNG(path)
  } else {
    stop("Unsupported file")
  }
  
  img <- suppressWarnings(imager::as.cimg(img))
  img <- imager::resize(img, size_x = 64, size_y = 64)
  img <- as.array(img)
  
  return(as.numeric(img))
}

#' Normalize features
#' @export
normalize_features <- function(data)
{
  # Compute standard deviation per column
  sds <- apply(data, 2, sd)
  
  # Identify non-constant columns
  non_constant <- sds != 0
  
  # Keep only valid columns
  data <- data[, non_constant, drop = FALSE]
  
  # Scale safely
  scaled <- scale(data)
  
  return(list(
    data = scaled,
    non_constant = non_constant,
    center = attr(scaled, "scaled:center"),
    scale = attr(scaled, "scaled:scale")
  ))
}

#' Reduce dimension (PCA / UMAP)
#'
#' @param data Feature matrix
#' @param method "pca" or "umap"
#' @export
reduce_dim <- function(data, method = "pca")
{
  if(method == "pca")
  {
    model <- prcomp(data, center = FALSE, scale. = FALSE)
    reduced <- model$x[,1:2]
    return(list(data = reduced, model = model, method = "pca"))
  }
  
  if(method == "umap")
  {
    n <- nrow(data)
    
    reduced <- uwot::umap(
      data,
      n_components = 2,
      n_neighbors = min(10, n - 1)
    )
    
    return(list(data = reduced, model = NULL, method = "umap"))
  }
  
  stop("Method must be 'pca' or 'umap'")
}

#' Transform query
#' @export
transform_query <- function(query, model, method)
{
  if(method == "pca")
  {
    query <- matrix(query, nrow = 1)
    return(predict(model, query)[,1:2])
  }
  return(query)
}

#' kNN
#' @export
find_knn <- function(query, data, k)
{
  dists <- apply(data, 1, function(x) sum((x - query)^2))
  return(order(dists)[1:k])
}

#' K-means
#' @export
apply_kmeans <- function(data, k = 5)
{
  set.seed(42)
  return(kmeans(data, centers = k))
}

#' Image Similarity Search 
#'
#' Finds visually similar images to a query image from a dataset.
#' The function extracts RGB features from images, normalizes them,
#' and optionally reduces dimensionality using PCA or UMAP.
#'
#' Similarity is computed using k-nearest neighbors (kNN) based on
#' Euclidean distance. Optionally, K-means clustering can be applied
#' to restrict the search to the most relevant cluster, improving speed.
#'
#' @param query_path Path to the query image. If NULL, a default image is used.
#' @param dataset_path Path to a folder containing dataset images.
#' If NULL, a built-in dataset is used.
#' @param k Number of similar images to return.
#' @param method Dimensionality reduction method: "pca" or "umap".
#' @param use_kmeans Logical; whether to use K-means clustering to filter search.
#' @param n_clusters Number of clusters for K-means (if enabled).
#'
#' @return A character vector of file paths corresponding to the
#' most similar images.
#'
#' @details
#' The pipeline consists of:
#' \itemize{
#'   \item Loading and resizing images to 32x32 RGB format
#'   \item Feature normalization
#'   \item Optional clustering using K-means
#'   \item Dimensionality reduction via PCA or UMAP
#'   \item Similarity search using kNN
#' }
#'
#' For UMAP, distances are computed in the original feature space
#' due to the lack of a direct transform for new query points.
#'
#' @examples
#' image_search(
#'   query_path = "query.jpg",
#'   dataset_path = "images/",
#'   k = 5,
#'   method = "pca"
#' )
#'
#' @export
image_search <- function(query_path, dataset_path, k = 5, method = "pca",
                         use_kmeans = FALSE, n_clusters = 5)
{
  # Get image paths
  # Use package dataset if NULL or empty
  if (is.null(dataset_path) || dataset_path == "") {
    dataset_path <- system.file("extdata/images", package = "Findrly")
  }
  
  dataset_paths <- list.files(
    dataset_path,
    pattern = "\\.(jpg|jpeg|png)$",
    full.names = TRUE
  )
  
  imgs <- lapply(dataset_paths, load_image)
  data <- do.call(rbind, imgs)
  
  norm_obj <- normalize_features(data)
  data <- norm_obj$data
  
  # K-means
  if(use_kmeans)
  {
    km <- apply_kmeans(data, n_clusters)
    cluster_centers <- km$centers
  }
  
  # Query
  # Use default query image if NULL or empty
  if (is.null(query_path) || query_path == "") {
    query_path <- system.file("extdata/query.jpg", package = "Findrly")
  }
  query_feat <- load_image(query_path)
  query_feat <- matrix(query_feat, nrow = 1)
  
  # Keep only same columns as training data
  query_feat <- query_feat[, norm_obj$non_constant, drop = FALSE]
  
  # Scale using saved parameters
  query_feat <- scale(query_feat,
                      center = norm_obj$center,
                      scale  = norm_obj$scale)
  
  query_feat[is.na(query_feat)] <- 0
  query_feat[is.infinite(query_feat)] <- 0
  
  # Cluster filtering
  if(use_kmeans)
  {
    cluster_dists <- apply(cluster_centers, 1,
                           function(x) sum((x - query_feat)^2))
    
    closest_cluster <- which.min(cluster_dists)
    cluster_idx <- which(km$cluster == closest_cluster)
    
    if(length(cluster_idx) >= k)
    {
      data <- data[cluster_idx, , drop = FALSE]
      dataset_paths <- dataset_paths[cluster_idx]
    }
    else
    {
      message("Cluster too small, using full dataset")
    }
  }
  
  # Dim reduction
  reduced_obj <- reduce_dim(data, method)
  reduced_data <- reduced_obj$data
  
  query_reduced <- transform_query(query_feat,
                                   reduced_obj$model,
                                   method)
  
  # UMAP 
  if(method == "umap")
  {
    dists <- apply(data, 1, function(x) sum((x - query_feat)^2))
    idx <- order(dists)[1:min(k, nrow(data))]
    return(dataset_paths[idx])
  }
  
  # PCA
  dists <- apply(reduced_data, 1,
                 function(x) sum((x - query_reduced)^2))
  
  idx <- order(dists)[1:min(k, nrow(reduced_data))]
  
  return(dataset_paths[idx])
}