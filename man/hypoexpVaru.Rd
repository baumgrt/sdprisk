\name{hypoexpVaru}
\alias{hypoexpVaru}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
hypoexpVaru(process)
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
    .ruinprob <- hypoexpRuinprob(process)
    .psi.r <- attr(.ruinprob, "diagnostics")$r
    .psi.C <- attr(.ruinprob, "diagnostics")$C
    .psi <- .ruinprob$psi
    if (length(.psi.r) == 1) {
        .log.C <- log(.psi.C)
        .varu <- function(prob) {
            return((.log.C - log(prob))/.psi.r)
        }
    }
    else {
        .adjcoef <- min(Re(.psi.r[which(Im(.psi.r) == 0 & Re(.psi.r) > 
            0)]))
        .varu <- function(prob) {
            .x.initial <- 4 * (-log(prob)/.adjcoef)
            .difffun <- function(.reserve, .prob) {
                .psi(.reserve) - .prob
            }
            .res <- mapply(FUN = uniroot, upper = .x.initial, 
                .prob = prob, MoreArgs = list(f = .difffun, lower = 0))
            return(unname(unlist(.res["root", ])))
        }
    }
    return(.varu)
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
