\name{tvaru}
\alias{tvaru}
\alias{hypoexpTvaru}
\alias{saddlepointTvaru}

\title{Tail Value at Ruin}

\description{
}

\usage{
tvaru(process, method = c("saddlepoint", "hypoexp"), ...)
hypoexpTvaru(process)
saddlepointTvaru(process, type = c("tail", "density"), ...)
}

\arguments{
  \item{process}{a \link{riskproc} object.}
  \item{method}{character string indicating the calculation or approximation method.}
  \item{type}{character string indicating which function is to be used for the approximation.}
  \item{\dots}{further arguments that are passed on to \code{\link{saddlepointRuinprob}},
      depending on the value of \code{method}.}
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
}

\examples{
}

\keyword{ ~kwd1 }
