cdcov.test <- function(x, y, z, R = 99, width = NULL, index = 1, distance = FALSE, ncores = 1) {

  dat <- .cdc.prep(x, y, z, width, index, distance, ncores)
  R <- max(0, round(R))
  if ( R == 1 )  R <- 0
  mod <- .cdcov_test_cpp(dat$x, dat$y, dat$zt, dat$kconst, R, ncores, distance, distance, index)

  if ( R > 1 ) {
    pvalue <- ( sum(mod$boot >= mod$stat) + 1 ) / (R + 1)
  } else  pvalue <- NA

  res <- c(mod$stat, pvalue)
  names(res) <- c("cdcov", "bootstrap p-value")
  res
}
