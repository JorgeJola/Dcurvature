\name{curvature}
\alias{curvature}
\title{Discrete Curvature for an Ordered 2D Curve}
\usage{
curvature(data)
}
\arguments{
\item{data}{A numeric matrix/data frame with at least two columns representing
ordered \code{x} and \code{y} coordinates. Additional columns are ignored.}
}
\value{
A numeric vector of curvature values with one value per input row.
Boundary points are set to 0.
}
\description{
Compute pointwise discrete curvature from an ordered sequence of 2D points
using circumcenter-based geometry on consecutive triplets.
}
\examples{
pts <- cbind(
  x = seq(0, 1, length.out = 8),
  y = sin(seq(0, pi, length.out = 8))
)
curvature(pts)
}
