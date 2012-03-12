\name{saddlepointRuinprob}
\alias{saddlepointRuinprob}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
saddlepointRuinprob(process, jensen.formula = FALSE, normalize = FALSE)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{process}{
%%     ~~Describe \code{process} here~~
}
  \item{jensen.formula}{
%%     ~~Describe \code{jensen.formula} here~~
}
  \item{normalize}{
%%     ~~Describe \code{normalize} here~~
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
function (process, jensen.formula = FALSE, normalize = FALSE) 
{
    stopifnot(is.logical(jensen.formula), is.logical(normalize))
    .p <- get("p", process)
    .q <- get("q", process)
    .zeta <- get("zeta", process)
    .claims <- get("claims", process)
    .mu <- mean(.claims)
    .adjcoef <- adjcoef(process)
    .KL <- get("KL", process)
    .KL.d1 <- get("KL.d1", process)
    .KL.d2 <- get("KL.d2", process)
    .vx <- get("vx", process)
    .rv <- get("rv", process)
    .sv <- get("sv", process)
    .zv <- get("zv", process)
    .epsilon <- .Machine$double.eps^(2/3)
    if (!jensen.formula && normalize) {
        .corrconst <- integrate(f = function(.v) {
            dnorm(.rv(.v)) * sqrt(.KL.d2(.v))
        }, lower = -Inf, upper = .adjcoef - .epsilon)$value
    }
    else {
        .corrconst <- 1
    }
    if (jensen.formula) {
        .psi.v <- function(v) {
            return(pnorm(.zv(v), lower.tail = FALSE))
        }
        .psi.1.v <- function(v) {
            .rv.v <- .rv(v)
            .zv.v <- .zv(v)
            return(pnorm(.zv.v - log(1 - v/.zeta/.p)/.rv.v) - 
                pnorm(.zv.v))
        }
        .psi.2.v <- function(v) {
            .rv.v <- .rv(v)
            .sv.v <- .sv(v)
            .zv.v <- .zv(v)
            return(pnorm(.zv.v - log(1 - v/.zeta/.p)/.rv.v, lower.tail = FALSE))
        }
    }
    else {
        .psi.v <- function(v) {
            .rv.v <- .rv(v)
            return(pnorm(.rv.v, lower.tail = FALSE) - dnorm(.rv.v) * 
                (1/.rv.v - 1/.sv(v)))
        }
        .psi.1.v <- function(v) {
            return(dnorm(.rv(v)) * v/(.sv(v) * .p * .zeta * .corrconst))
        }
        .psi.2.v <- function(v) {
            .rv.v <- .rv(v)
            return(pnorm(.rv.v, lower.tail = FALSE) - dnorm(.rv.v) * 
                (1/.rv.v - 1/.sv(v) * (1 - v/(.p * .zeta * .corrconst))))
        }
    }
    .psi <- function(x) {
        ok <- which(x > .epsilon)
        .v <- .vx(x[ok], vmax = .adjcoef - .epsilon)
        res <- rep.int(1, length(x))
        res[ok] <- .psi.v(.v)
        return(res)
    }
    .psi.1 <- function(x) {
        ok <- which(x > .epsilon)
        .v <- .vx(x[ok], vmax = .adjcoef - .epsilon)
        if (jensen.formula) {
            res <- rep.int(0, length(x))
        }
        else {
            res <- rep.int(1, length(x))
        }
        res[ok] <- .psi.1.v(.v)
        return(res)
    }
    .psi.2 <- function(x) {
        ok <- which(x > .epsilon)
        .v <- .vx(x[ok], vmax = .adjcoef - .epsilon)
        if (jensen.formula) {
            res <- rep.int(1, length(x))
        }
        else {
            res <- rep.int(0, length(x))
        }
        res[ok] <- .psi.2.v(.v)
        return(res)
    }
    return(structure(list(psi = .psi, psi.1 = .psi.1, psi.2 = .psi.2), 
        compmethod = "saddlepoint", riskproc = process, parameters = list(jensen.formula = jensen.formula, 
            normalize = normalize), diagnostics = list(psi.v = .psi.v, 
            psi.1.v = .psi.1.v, psi.2.v = .psi.2.v, corrconst = .corrconst)))
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
