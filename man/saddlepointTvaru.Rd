\name{saddlepointTvaru}
\alias{saddlepointTvaru}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
saddlepointTvaru(process, type = c("tail", "density"), ...)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{process}{
%%     ~~Describe \code{process} here~~
}
  \item{type}{
%%     ~~Describe \code{type} here~~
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
function (process, type = c("tail", "density"), ...) 
{
    type <- match.arg(type)
    .q <- get("q", process)
    .p <- get("p", process)
    .zeta <- get("zeta", process)
    .KL.d1 <- get("KL.d1", process)
    .KL.d2 <- get("KL.d2", process)
    .psi <- attr(saddlepointRuinprob(process, ...), "diagnostics")
    .adjcoef <- adjcoef(process)
    .varu <- saddlepointVaru(process, type = 2)
    .tvaru <- switch(type, tail = function(prob) {
        .quant <- .varu(prob, n = 4)
        .intmin <- attr(.quant, "saddlepoint")
        .quant <- as.vector(.quant)
        .aux <- lower.tri(x = matrix(1, .temp <- length(prob), 
            .temp), diag = TRUE)
        drop(int.multi(f = function(.v) {
            .psi$psi.v(.v) * .KL.d2(.v)
        }, nodes = c(.intmin, .adjcoef)) \%*\% .aux)/prob + .quant
    }, density = function(prob) {
        .quant <- .varu(prob, n = 4)
        .intmin <- attr(.quant, "saddlepoint")
        .quant <- as.vector(.quant)
        .aux <- lower.tri(x = matrix(1, .temp <- length(prob), 
            .temp), diag = TRUE)
        drop(int.multi(f = function(.v) {
            .psi$psi.1.v(.v) * .KL.d1(.v) * .KL.d2(.v)
        }, nodes = c(.intmin, .adjcoef)) \%*\% .aux * .p * .zeta)/prob
    })
    return(.tvaru)
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
