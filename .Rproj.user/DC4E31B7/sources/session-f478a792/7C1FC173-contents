\name{Conditional distance correlation}
\alias{cdcor}
\title{
Conditional distance correlation
}

\description{
Fast computation of the conditional distance correlation of two (multivariate) random variables given a third one.
}

\usage{
cdcor(x, y, z, width = NULL, index = 1, distance = FALSE, ncores = 1)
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
The conditional distance correlation of Wang et al. (2015) is computed. For every observation \eqn{i}, the Gaussian
kernel weights \eqn{w_{ik} = K(z_i, z_k)} are used to compute the weighted (doubly centred) distance covariances
\eqn{S_{xy,i}}, \eqn{S_{xx,i}} and \eqn{S_{yy,i}}, and the local conditional distance correlation is
\eqn{S_{xy,i} / \sqrt{S_{xx,i} S_{yy,i}}} (set to 0 when the denominator is 0). The conditional distance correlation is
the average of these \eqn{n} values.

The implementation avoids storing the \eqn{n} weighted doubly centred distance matrices. For every observation,
the weighted row means \eqn{D_x w} and \eqn{D_y w} are computed first, and the three weighted distance covariances are then
accumulated directly from the centred entries, using only the lower triangle of the (symmetric) distance matrices.
No memory is allocated per observation and the observations are processed in parallel when ncores > 1.
The results agree with those of \code{cdcor} of the package \bold{cdcsis}, but the computations are considerably faster.
When the kernel weights of an observation are concentrated on very few observations (e.g. with a small bandwidth),
the implementation of \bold{cdcsis} may lose accuracy, whereas the present one remains accurate.

\bold{We saw the C++ code of \bold{cdcsis}, but re-wrote it from scratch and provide a faster implementation.
We kept the output the same.}
}

\value{
A list including:
\item{cdcor}{
The conditional distance correlation.
}
\item{cdc}{
A vector with the \eqn{n} local conditional distance correlations, one for each observation.
}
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
\code{ \link{cdcov.test}, \link{pdcor}
}
}

\examples{
set.seed(1)
n <- 100
z <- rnorm(n)
x <- z + rnorm(n)
y <- z^2 + rnorm(n)
cdcor(x, y, z)$cdcor

x <- iris[, 1:2]
y <- iris[, 3]
z <- iris[, 4]
cdcor(x, y, z)$cdcor
}
