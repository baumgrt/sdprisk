\name{ruinprob}
\alias{ruinprob}
\alias{boundsRuinprob}
\alias{fftRuinprob}
\alias{hypoexpRuinprob}
\alias{saddlepointRuinprob}

\title{Calculation or Approximation of the Probability of Ruin}

\description{
}

\usage{
ruinprob(process, method = c("saddlepoint", "fft", "bounds", "hypoexp", "lundberg"), ...)
boundsRuinprob(process, interval, maxreserve, richardson = TRUE, use.splines = FALSE)
fftRuinprob(process, interval, maxreserve, n, use.splines = FALSE)
hypoexpRuinprob(process)
saddlepointRuinprob(process, jensen = FALSE, normalize = FALSE)
}

\arguments{
  \item{process}{a \link{riskproc} object.}
  \item{method}{character string indicating the method used for approximation or calculation.}
  \item{interval}{interval width for the discretization of the claim distribution.}
  \item{maxreserve}{maximal value of the initial reserve for which the approximation can be
      calculated.}
  \item{n}{Length of the probability vectors resulting from the discretization.}
  \item{richardson}{logical; if \code{TRUE}, Richardson extrapolation is used for the
      approximation of the probability of ruin due to oscillation.}
  \item{use.splines}{logical; if \code{TRUE}, a cubic spline interpolation is used instead of
      step functions.}
  \item{jensen}{logical; if \code{TRUE}, the formulae of Jensen (1992) are used instead of the
      ones by Lugannani and Rice (1980) and Daniels (1954) (see references).}
  \item{normalize}{logical; if \code{TRUE}, the saddlepoint approximation to the density is
      re-normalized such that it integrates to 1. Only used if \code{jensen} is \code{FALSE}.}
  \item{\dots}{further arguments that are passed on to \code{boundsRuinprob},
      \code{fftRuinprob}, \code{hypoexpRuinprob} or \code{saddlepointRuinprob}, depending on
      the value of \code{method}.}
}

\details{
}

\value{
    \item{psi}{}
    \item{psi.1}{}
    \item{psi.2}{}
    \item{\dots}{}
}

\note{
}

\seealso{
}

\examples{
}

\keyword{ ~kwd1 }
