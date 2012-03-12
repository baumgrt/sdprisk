\name{saddlepointSensitivity}
\alias{saddlepointSensitivity}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
saddlepointSensitivity(process, ...)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{process}{
%%     ~~Describe \code{process} here~~
}
  \item{\dots}{
%%     ~~Describe \code{\dots} here~~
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
function (process, ...) 
{
    .p <- get("p", process)
    .zeta <- get("zeta", process)
    .KL.d2 <- get("KL.d2", process)
    .rv <- get("rv", process)
    .varu <- saddlepointVaru(process)
    .tvaru <- saddlepointTvaru(process, ...)
    .varu.sens <- function(prob) {
        .v <- attr(.varu(prob), "saddlepoint")
        return(-sqrt(.KL.d2(.v))/stats::dnorm(.rv(.v)))
    }
    .tvaru.sens <- function(prob) {
        return((.tvaru(prob) - .varu(prob))/prob)
    }
    return(list(varu.sens = .varu.sens, tvaru.sens = .tvaru.sens))
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
