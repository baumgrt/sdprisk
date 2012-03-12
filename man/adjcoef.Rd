\name{adjcoef}
\alias{adjcoef}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
adjcoef(process)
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
    if ("adjcoef" \%in\% names(process)) {
        .adjcoef <- get("adjcoef", process)
    }
    else {
        .adjcoef <- NULL
    }
    if (!is.null(.adjcoef)) {
        return(.adjcoef)
    }
    else {
        if (is.hypoexp(process)) {
            .r <- attr(ruinprob(process, method = "hypoexp"), 
                "diagnostics")$r
            .adjcoef <- min(Re(.r[which(Im(.r) == 0 & Re(.r) > 
                0)]))
        }
        else {
            .freq <- get("freq", process)
            .premium <- get("premium", process)
            .variance <- get("variance", process)
            .claims <- get("claims", process)
            .mgfMaxAggregateLoss <- function(.x) {
                .freq * .claims$mgf(.x) + 0.5 * .variance * .x^2 - 
                  .premium * .x - .freq
            }
            try({
                .adjcoef <- max(rootSolve::uniroot.all(f = .mgfMaxAggregateLoss, 
                  lower = .Machine$double.eps^(1/4), upper = 1e+08, 
                  ))
                .adjcoef <- min(rootSolve::uniroot.all(f = .mgfMaxAggregateLoss, 
                  lower = .Machine$double.eps^(1/4), upper = .adjcoef + 
                    1, n = 1e+05))
            }, silent = TRUE)
            if (is.null(.adjcoef)) {
                stop("The adjustment coefficient could not be computed.")
            }
        }
        .process <- process
        .process$adjcoef <- .adjcoef
        assign(deparse(substitute(process)), .process, pos = globalenv())
        return(.adjcoef)
    }
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
