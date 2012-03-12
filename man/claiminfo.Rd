\name{claiminfo}
\alias{claiminfo}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
claiminfo(...)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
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
function (...) 
{
    arglist <- list(...)
    if ("hypoexp" \%in\% names(arglist) && is.numeric(arglist$hypoexp$rates)) {
        arglist <- within(arglist, {
            mu <- sum(1/arglist$hypoexp$rates)
            hypoexp$coef <- ratetoalpha(arglist$hypoexp$rates)
            mgf <- function(x) {
                mgfhypoexp(x, rate = arglist$hypoexp$rates, difforder = 0)
            }
            mgf.d1 <- function(x) {
                mgfhypoexp(x, rate = arglist$hypoexp$rates, difforder = 1)
            }
            mgf.d2 <- function(x) {
                mgfhypoexp(x, rate = arglist$hypoexp$rates, difforder = 2)
            }
            cdf <- function(x) {
                phypoexp(x, rate = arglist$hypoexp$rates)
            }
            cdf.tailarea <- function(x) {
                phypoexp(x, rate = arglist$hypoexp$rates, tailarea = TRUE)
            }
            pdf <- function(x) {
                dhypoexp(x, rate = arglist$hypoexp$rates)
            }
        })
    }
    return(structure(arglist, class = c("claiminfo", "list")))
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
