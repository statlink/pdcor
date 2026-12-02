## internal helper shared by cdcov.test() and cdcor(): checks the data and
## scales z by the bandwidth, so that the Gaussian kernel weights are
## K_ij = kconst * exp( -0.5 * || zt_i - zt_j ||^2 )
## (same kernel and default bandwidths as the package cdcsis)
.cdc.prep <- function(x, y, z, width, index, distance, ncores) {

  z <- as.matrix(z)
  n <- dim(z)[1]
  d <- dim(z)[2]
  x <- as.matrix(x)  ## also converts "dist" objects to full matrices
  y <- as.matrix(y)

  if ( dim(x)[1] != n  ||  dim(y)[1] != n )  stop("x, y and z must have the same number of observations.")
  if ( distance  &&  ( dim(x)[2] != n  ||  dim(y)[2] != n ) )
    stop("With distance = TRUE, x and y must be n x n distance matrices or dist objects.")
  if ( anyNA(x) || anyNA(y) || anyNA(z) )  stop("The data contain missing values.")
  if ( any( !is.finite(x) ) || any( !is.finite(y) ) || any( !is.finite(z) ) )
    stop("The data contain infinite values.")
  if ( index <= 0  ||  index > 2 )  stop("index must lie in (0, 2].")
  if ( ncores < 1 )  stop("ncores must be at least 1.")

  if ( is.null(width) ) {
    if ( d == 1 ) {
      width <- stats::bw.nrd0( as.vector(z) )
    } else if ( d <= 3 ) {
      if ( requireNamespace("ks", quietly = TRUE) ) {
        width <- diag( ks::Hpi.diag(z) )
      } else {
        warning("Package 'ks' is not installed; using stats::bw.nrd() for the bandwidth instead.")
        width <- apply(z, 2, stats::bw.nrd)
      }
    } else  width <- apply(z, 2, stats::bw.nrd)
  }
  width <- as.numeric(width)

  if ( length(width) == 1 ) {
    if ( width <= 0 )  stop("width must be positive.")
    zt <- z / sqrt(width)
    kconst <- (2 * pi)^(-d / 2) * width^(-d / 2)
  } else if ( d > 1  &&  length(width) == d^2 ) {
    H <- matrix(width, d, d, byrow = TRUE)
    if ( !isSymmetric(H) )  stop("The bandwidth matrix must be symmetric.")
    zt <- z %*% t( solve(H) )
    kconst <- (2 * pi)^(-d / 2) / sqrt( det(H) )
  } else if ( length(width) == d ) {
    if ( any(width <= 0) )  stop("width must be positive.")
    zt <- t( t(z) / width )
    kconst <- (2 * pi)^(-d / 2) / prod(width)
  } else  stop("width must be of length 1, ncol(z) or ncol(z)^2.")

  list(x = x, y = y, zt = zt, kconst = kconst)
}
