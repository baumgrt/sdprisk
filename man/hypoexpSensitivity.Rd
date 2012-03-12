\name{hypoexpSensitivity}
\alias{hypoexpSensitivity}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
hypoexpSensitivity(process)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{process}{
%%     ~~Describe \code{process} here~~
}
}
\details{
%%  ~~ If necessary, more details than the description above ~~
}
\value{
%%  ~Describe the value returned
%%  If it is a LIST, use
%%  \item{comp1 }{Description of 'comp1'}
%%  \item{comp2 }{Description of 'comp2'}
%% ...
}
\references{
%% ~put references to the literature/web site here ~
}
\author{
%%  ~~who you are~~
}
\note{
%%  ~~further notes~~
}

%% ~Make other sections like Warning with \section{Warning }{....} ~

\seealso{
%% ~~objects to See Also as \code{\link{help}}, ~~~
}
\examples{
##---- Should be DIRECTLY executable !! ----
##-- ==>  Define data, use random,
##--	or do  help(data=index)  for the standard data sets.

## The function is currently defined as
function (process) 
{
    .p <- get("p", process)
    .zeta <- get("zeta", process)
    .psi.1 <- get("psi.1", hypoexpRuinprob(process))
    .varu <- hypoexpVaru(process)
    .tvaru <- hypoexpTvaru(process)
    .varu.sens <- function(prob) {
        return(-1/(.p * .zeta * .psi.1(.varu(prob))))
    }
    .tvaru.sens <- function(prob) {
        return((.varu(prob) - .tvaru(prob))/prob)
    }
    return(list(varu.sens = .varu.sens, tvaru.sens = .tvaru.sens))
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
