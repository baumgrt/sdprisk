\name{riskproc}
\alias{riskproc}
\alias{is.riskproc}

\title{Compound Poisson Risk Process with Diffusion}

\description{
}

\usage{
riskproc(claims, premium, freq, variance)
}

\arguments{
  \item{claims}{a \link{claiminfo} object.}
  \item{premium}{premium rate.}
  \item{freq}{claim frequency.}
  \item{variance}{squared volatility of the Wiener component;
      currently only implemented for \code{variance > 0}.}
}

\details{
}

\value{
%%  ~Describe the value returned
%%  If it is a LIST, use
%%  \item{comp1 }{Description of 'comp1'}
%%  \item{comp2 }{Description of 'comp2'}
%% ...
}

\references{
}

\note{
}

\seealso{
    \code{\link{claiminfo}} for more information about the claim information part.
}

\examples{
## A risk process with hypo-exponentially distributed individual claim amounts
riskproc(
    claims   = claiminfo(hypoexp = list(rates = c(1, 10))),
    premium  = 2,
    freq     = 1,
    variance = 0.4
)
}

\keyword{ ~kwd1 }
