#' K-means clustering on SpatRaster objects
#'
#' @description
#' This function performs K-means clustering on a terra 'SpatRaster' object. It is 
#' intended for use on rasters where each layer represents an observation in time 
#' (e.g., annual temperature observations), grouping time steps with similar spatial patterns.
#'
#' @details
#' The analysis pipeline consists of several steps:
#' 1. The input `x` is converted to a matrix (cells as rows, layers as columns) and 
#'    any rows with `NA` values are removed.
#' 2. If `scale_vars = TRUE`, each cell's time series (row) is standardized to have 
#'    a mean of 0 and a standard deviation of 1. This focuses the analysis on the 
#'    relative temporal anomaly pattern rather than absolute magnitude.
#' 3. The matrix is transposed so that raster layers (time points) are rows and 
#'    spatial cells are columns.
#' 4. K-means clustering is performed using `stats::kmeans()`.
#' 5. A plot of cluster assignments across the raster layers is generated.
#'
#' @param x A `terra` `SpatRaster` object (or numeric matrix/data frame) where 
#'   layers (columns) represent observations over time and cells (rows) represent 
#'   spatial locations.
#' @param centers Either the number of clusters (`k`), say `k`, or a set of initial 
#'   (distinct) cluster centres.
#' @param scale_vars A logical value. If `TRUE` (the default), the time series for 
#'   each spatial cell is standardized (scaled) before clustering.
#' @param nstart Integer. If `centers` is a number, how many random sets should be 
#'   chosen? Defaults to `25` for stable convergence.
#' @param iter.max Integer. The maximum number of iterations allowed. Defaults to `100`.
#' @param algorithm Character string specifying the K-means algorithm to use. 
#'   Defaults to `"Hartigan-Wong"`. See `?kmeans` for additional options.
#' @param seed Optional integer passed to `set.seed()` for reproducible cluster assignments.
#'
#' @return A list containing three objects:
#'   \item{mat}{The processed (and possibly scaled and transposed) matrix used for the analysis.}
#'   \item{clust}{The K-means clustering object (`kmeans`) produced by the analysis.}
#'   \item{pct_variance_explained}{The ratio of between-cluster sum of squares to total sum of squares (`betweenss / totss`), measuring cluster separation.}
#'
#' @export
#'
#' @examples
#' # K-means clustering on EBS shelf bottom temperature SpatRaster
#' 
#' ebs_bt <- terra::unwrap(coldpool::ebs_bottom_temperature)
#' 
#' set.seed(42)
#' kmeans_spatraster(
#'   x = ebs_bt,
#'   centers = 3,
#'   scale_vars = TRUE,
#'   nstart = 25
#' )

kmeans_spatraster <- 
  function(x, 
           centers, 
           scale_vars = TRUE, 
           nstart = 25, 
           iter.max = 100, 
           algorithm = "Hartigan-Wong",
           seed = NULL) {
    
    if (!is.null(seed)) {
      set.seed(seed)
    }
    
    # 1. Convert to matrix and remove spatial cells containing NAs
    x_mat <- 
      x |>
      as.matrix() |> 
      na.omit()
    
    # 2. Standardize each spatial cell across time (MARGIN = 1 transposes automatically via apply)
    if (scale_vars) {
      x_mat <- 
        x_mat |>
        apply(
          MARGIN = 1,
          FUN = scale
        )
      
      # Restore layer names as row names
      rownames(x_mat) <- names(x)
      
    } else {
      x_mat <- t(x_mat)
    }
    
    # Note: If any grid cell had zero variance over time, scale() produces NaNs.
    # Remove constant columns if present so kmeans() does not throw an error.
    valid_cols <- colSums(is.nan(x_mat)) == 0
    if (any(!valid_cols)) {
      x_mat <- x_mat[, valid_cols, drop = FALSE]
    }
    
    # 3. Perform K-means clustering on the layers (rows of x_mat)
    x_clust <- kmeans(
      x = x_mat,
      centers = centers,
      iter.max = iter.max,
      nstart = nstart,
      algorithm = algorithm
    )
    
    # 4. Calculate proportion of variance explained (analogous to goodness-of-fit)
    pct_var <- x_clust$betweenss / x_clust$totss
    
    # 5. Plot cluster assignments across layers (time steps)
    plot(
      x = seq_along(x_clust$cluster),
      y = x_clust$cluster,
      type = "h",
      lwd = 3,
      col = x_clust$cluster,
      yaxt = "n",
      xlab = "Layer / Time Step",
      ylab = "Assigned Cluster",
      main = paste0("K-Means Layer Clustering (k = ", length(x_clust$size), ")")
    )
    axis(2, at = sort(unique(x_clust$cluster)), las = 1)
    points(
      x = seq_along(x_clust$cluster),
      y = x_clust$cluster,
      pch = 16,
      col = x_clust$cluster
    )
    
    return(list(
      mat = x_mat, 
      clust = x_clust, 
      pct_variance_explained = pct_var
    ))
  }
