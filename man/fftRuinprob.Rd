\name{fftRuinprob}
\alias{fftRuinprob}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
fftRuinprob(process, interval, maxreserve, use.splines = FALSE)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{process}{
%%     ~~Describe \code{process} here~~
}
  \item{interval}{
%%     ~~Describe \code{interval} here~~
}
  \item{maxreserve}{
%%     ~~Describe \code{maxreserve} here~~
}
  \item{use.splines}{
%%     ~~Describe \code{use.splines} here~~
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
function (process, interval, maxreserve, use.splines = FALSE) 
{
    stopifnot(is.numeric(interval), is.numeric(maxreserve), is.logical(use.splines))
    .p <- get("p", process)
    .q <- get("q", process)
    .zeta <- get("zeta", process)
    .claims <- get("claims", process)
    .n <- nextn(maxreserve/interval + 1)
    .x <- seq(0, by = interval, length.out = .n + 1)
    a <- diff(pexp(q = .x, rate = .zeta))
    b <- diff(sapply(.x, .claims$cdf.tailarea))
    a.fft <- fft(a)
    w <- Re(fft(.p * a.fft/(1 - .q * a.fft * fft(b)), inverse = TRUE)/.n)
    .x <- .x[1:.n]
    if (use.splines) {
        psi <- splinefun(.x, rev(cumsum(rev(w))))
        psi.1 <- splinefun(.x, w/(.zeta * .p * interval))
    }
    else {
        psi <- approxfun(.x, rev(cumsum(rev(w))), method = "linear", 
            rule = 2)
        psi.1 <- approxfun(.x, w/(.zeta * .p * interval), method = "linear", 
            rule = 2)
    }
    return(structure(list(psi = psi, psi.1 = psi.1, psi.2 = function(x) {
        psi(x) - psi.1(x)
    }), compmethod = "fft", riskproc = process, parameters = list(interval = interval, 
        maxreserve = maxreserve), diagnostics = list(reserve = .n * 
        interval, w = w, n = .n)))
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
