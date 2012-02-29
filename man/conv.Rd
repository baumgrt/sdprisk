\name{conv}
\alias{conv}
\concept{convolution}
\title{Convolution of probability vectors}

\description{
    Use the Fast Fourier Transform to compute convolutions of two or more probability vectors.
}

\usage{
    conv(...)
}

\arguments{
    \item{\dots}{Either one or more numeric vectors or a single list of numeric vectors.}
}

\details{
    For efficiency the Fast Fourier Transform, \code{\link[stats]{fft}}, is used with
    \code{\link[stats]{nextn}} for vector-length optimization.

    If there are only two arguments, say \code{x} and \code{y}, the output corresponds roughly to
    the output of \code{stats::convolve(x, rev(y), type = "open")}, see
    \code{\link[stats]{convolve}} for details.
}

\value{
    A numeric vector of appropriate size containing the convolution of the input vectors.
}

\note{
    If you want to compute the convolution of a probability vector with itself (possibly multiple
    times), consider using \code{\link{convpow}} instead.

    Almost no error-checking is done; be vigilant.
}

\seealso{
    \code{\link[stats]{convolve}},
    \code{\link[stats]{fft}} and
    \code{\link[stats]{nextn}} (from the \pkg{stats} package),
    as well as \code{\link[base]{zapsmall}} for suppressing near-zero numbers that appear as
    artefacts from the Fast Fourier Transform.
}

\examples{
require(stats)

# The values of probability functions of binomial
# random variables with different parameters
x <- dbinom(0:12, 12, 0.7)
y <- dbinom(0:10, 10, 0.5)
z <- dbinom(0:5, 5, 0.1)

# The values of the probability function
# of the sum of such random variables
xyz <- conv(x, y, z)
zapsmall(xyz)
}

\keyword{math}
