\name{saddlepointVaru}
\alias{saddlepointVaru}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
saddlepointVaru(process, type = 2)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{process}{
%%     ~~Describe \code{process} here~~
}
  \item{type}{
%%     ~~Describe \code{type} here~~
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
function (process, type = 2) 
{
    .adjcoef <- adjcoef(process)
    .KL.d1 <- get("KL.d1", process)
    .KL.d2 <- get("KL.d2", process)
    .zv <- get("zv", process)
    .vx <- get("vx", process)
    switch(type, {
        .phi <- function(x, prob, i) {
            if (i == 0) {
                return(stats::qexp(p = prob, rate = .adjcoef, 
                  lower.tail = FALSE))
            } else {
                v <- .vx(x, vmax = .adjcoef - .Machine$double.eps^(2/3))
                return(x + (stats::qnorm(prob)^2 - .zv(v)^2)/(2 * 
                  v))
            }
        }
        .varu <- function(prob, n = 4) {
            for (i in 0:n) {
                x <- .phi(x, prob, i)
            }
            return(x)
        }
    }, {
        .phi <- function(x, prob, i) {
            if (i == 0) {
                return(.adjcoef * (1 + 1/log(prob)))
            } else {
                if (i == 1) {
                  .div <- 2 * stats::qexp(p = prob, rate = .adjcoef, 
                    lower.tail = FALSE)
                } else {
                  .div <- 2 * x * .KL.d2(x)
                }
                return(x + (stats::qnorm(prob)^2 - .zv(x)^2)/.div)
            }
        }
        .varu <- function(prob, n = 4) {
            for (i in 0:n) {
                x <- .phi(x, prob, i)
            }
            return(structure(.KL.d1(x), saddlepoint = x))
        }
    })
    return(.varu)
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
