cdcor <- function(x, y, z, width = NULL, index = 1, distance = FALSE, ncores = 1) {
  dat <- .cdc.prep(x, y, z, width, index, distance, ncores)
  mod <- .cdcor_cpp(dat$x, dat$y, dat$zt, dat$kconst, ncores, distance, distance, index)
  list(cdcor = mod$stat, cdc = mod$cdc)
}
