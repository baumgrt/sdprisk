\name{adjcoef}
\alias{adjcoef}

\title{Adjustment Coefficient}
\description{Computes the adjustment coefficient of a risk process}

\usage{
adjcoef(process)
}

\arguments{
  \item{process}{An object of the class \code{"riskproc"} either containing the
      moment-generating function of the individual claim amounts (list element
      named \code{"mgf"}) in its \code{"claiminfo"} part or with a
      \code{"claiminfo"} part or with hypo-exponentially distrubuted claim
      amounts (see \code{\link{claiminfo}} on how to construct this).}
}

\details{}

\value{
    If the \code{\link{riskproc}} object \code{process} supplied as argument
    contains enough information (see the details section), the adjustment
    coefficient associated with the risk process that it describes is returned.
    In addition, the object that has been passed as \code{process} argument is
    modified in the global environment such that it contains the adjustment
    coefficient (as a list element named \code{"adjcoef"}).

    If the object passed as \code{process} argument already contains information
    about the adjustment coefficient -- regardless of whether it has originally
    been supplied at the time of construction or it has stems from a previous
    run --, then this value is returned without repeating the computation.  By
    manually removing the list element \code{"adjcoef"} of \code{process} or
    setting it to \code{NULL}, re-computation can be forced.
    
    If \code{process} does not contain enough information to compute the
    adjustment coefficient, the computation is \code{\link[base]{stop}}ped.
}

\references{}

\note{}

\seealso{
    \code{\link{riskproc}},
    \code{\link{claiminfo}} 
}

\examples{
## Setting up a risk process with hypo-exponentially distrubuted claims
myprocess <- riskproc(
    claims   = claiminfo(hypoexp = list(rates = c(1, 10))),
    premium  = 2,
    freq     = 1,
    variance = 0.4
)

## Compute the adjustment coefficient
adjcoef(myprocess)

## Note that the computed information is now stored inside the process object
myprocess$adjcoef
}

\keyword{ ~kwd1 }
\keyword{ ~kwd2 }

% vim: ft=rhelp tw=80
