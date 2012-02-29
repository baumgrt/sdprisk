\name{convpow}
\alias{convpow}
\concept{convolution power}
\title{Convolution powers of a probability vector}

\description{
    Uses the Fast Fourier Transform to compute the convolution powers of a probability vector.
}

\usage{
    convpow(x, power)
}

\arguments{
    \item{x}{A numeric vector}
    \item{power}{The order of the convolution power}
}

\details{
    For efficiency the Fast Fourier Transform, \code{\link[stats]{fft}}, is used with
    \code{\link[stats]{nextn}} for vector-length optimization.

    If \code{power} is 2, the output corresponds roughly to the output of \code{stats::convolve(x,
    rev(x), type = "open")}, see \code{\link[stats]{convolve}} for details.
}

\value{
    A numeric vector containing the \code{power}-th convolution power of \code{x}.
}

\note{
    If you want to compute the convolution of two or more (different) probability vectors, consider
    using \code{\link{conv}} instead.

    No error-checking is done; be vigilant.
}

\seealso{
    \code{\link{conv}} for the convolution of two or more probability vectors, 
    \code{\link[base]{zapsmall}} (from the package \pkg{base}) for eliminating artefacts that appear
    from the Fast Fourier Transform, as well as
    \code{\link[stats]{fft}},
    \code{\link[stats]{convolve}} and
    \code{\link[stats]{nextn}} (from the package \pkg{stats}).
}

\examples{
require(stats)

# The values of the probability function
# of a binomial random variable
x <- dbinom(0:12, 12, 0.7)

# The values of the probability function
# of a sum of four such random variables
x4 <- convpow(x, 4)
zapsmall(x4)
}

\keyword{math}
