\name{Conditional distance covariance test}
\alias{cdcov.test}
\title{
Conditional distance covariance test for conditional independence
}

\description{
Fast conditional distance covariance test for conditional independence of two (multivariate) random variables
given a third one, using the local bootstrap.
}

\usage{
cdcov.test(x, y, z, R = 99, width = NULL, index = 1, distance = FALSE, ncores = 1)
}

\arguments{
\item{x}{
A numerical vector or matrix. If \code{distance = TRUE}, an \eqn{n \times n} distance matrix or a "dist" object.
}
\item{y}{
A numerical vector or matrix. If \code{distance = TRUE}, an \eqn{n \times n} distance matrix or a "dist" object.
}
\item{z}{
A numerical vector or matrix with the conditioning variable(s).
}
\item{R}{
The number of local bootstrap replicates. If R = 0 or R = 1, only the test statistic is returned.
}
\item{width}{
The bandwidth of the Gaussian kernel. A positive number, a vector of length equal to the number of columns of z,
or a symmetric bandwidth matrix (given as a vector of length ncol(z)^2). If NULL (default), \code{\link{bw.nrd0}} is used when
z is univariate, the diagonal of \code{Hpi.diag} of the package \bold{ks} when z has 2 or 3 columns, and
\code{\link{bw.nrd}} applied to each column otherwise.
}
\item{index}{
The exponent of the Euclidean distance, a number in \eqn{(0, 2]}. It is ignored when \code{distance = TRUE}.
}
\item{distance}{
If TRUE, x and y are treated as distance matrices.
}
\item{ncores}{
The number of cores (threads) to use. Parallel computation requires the package to be compiled with OpenMP support.
}
}

\details{
The conditional distance covariance of Wang et al. (2015) measures the dependence between x and y given z.
For every observation \eqn{i}, the Gaussian kernel weights \eqn{w_{ik} = K(z_i, z_k)} are used to compute a weighted
(doubly centred) distance covariance between x and y, and these are aggregated into the test statistic.
Under conditional independence, the null distribution is approximated by the local bootstrap: for each \eqn{i},
\eqn{x_i^*} is drawn from \eqn{x_1, \ldots, x_n} with probabilities proportional to \eqn{w_{i1}, \ldots, w_{in}},
while y and z are kept fixed.

The implementation avoids the explicit computation of the \eqn{n} weighted doubly centred distance matrices.
Since weighted double centring is an orthogonal projection, each weighted distance covariance can be written in terms of
\eqn{D_x w}, \eqn{(D_x \circ D_y) w} and \eqn{D_y w}, where \eqn{D_x} and \eqn{D_y} are the distance matrices and
\eqn{w} is the vector of kernel weights. The last quantity does not change across bootstrap replicates and is computed once.
The bootstrap replicates are performed in parallel when ncores > 1. The test statistic and the kernel (including the default
bandwidths) are the same as in \code{cdcov.test} of the package \bold{cdcsis}, but the computations are considerably faster.

The bootstrap samples are generated with R's random number generator, so use \code{\link{set.seed}} for reproducible
p-values. The results do not depend on the number of cores.

\bold{We saw the C++ code of \bold{cdcsis}, but re-wrote it from scratch and provide a faster implementation.
We kept the output the same.}
}

\value{
A vector with the conditional distance covariance test statistic and the local bootstrap p-value.
}

\references{
Wang X., Pan W., Hu W., Tian Y. and Zhang H. (2015). Conditional distance correlation.
Journal of the American Statistical Association, 110(512): 1726--1734.

Szekely G. J. and Rizzo M. L. (2023). The Energy of Data and Distance Correlation.
Chapman and Hall/CRC.
}

\author{
Michail Tsagris and Nikolaos Kontemeniotis.

R implementation and documentation: Michail Tsagris \email{mtsagris@uoc.gr} and Nikolaos Kontemeniotis \email{kontemeniotisn@gmail.com}.
}

\seealso{
\code{ \link{cdcor}, \link{pdcor.test}, \link{pdcor}
}
}

\examples{
set.seed(1)
n <- 100
z <- rnorm(n)
x <- z + rnorm(n)
y <- z^2 + rnorm(n)
cdcov.test(x, y, z)

x <- iris[, 1:2]
y <- iris[, 3]
z <- iris[, 4]
cdcov.test(x, y, z, R = 199)
}
