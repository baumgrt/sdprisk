\name{riskproc}
\alias{riskproc}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
%%  ~~function to do ... ~~
}
\description{
%%  ~~ A concise (1-5 lines) description of what the function does. ~~
}
\usage{
riskproc(claims, premium, freq, variance)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{claims}{
%%     ~~Describe \code{claims} here~~
}
  \item{premium}{
%%     ~~Describe \code{premium} here~~
}
  \item{freq}{
%%     ~~Describe \code{freq} here~~
}
  \item{variance}{
%%     ~~Describe \code{variance} here~~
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
function (claims, premium, freq, variance) 
{
    stopifnot(is.numeric(premium), premium > 0, is.numeric(freq), 
        freq > 0, is.numeric(variance), variance >= 0, "mu" \%in\% 
            names(claims), is.claiminfo(claims))
    .mu <- mean(claims)
    .p <- 1 - freq * .mu/premium
    .q <- freq * .mu/premium
    .beta <- premium/(freq * .mu) - 1
    .zeta <- 2 * premium/variance
    try({
        mgf <- claims$mgf
        mgf.d1 <- claims$mgf.d1
        mgf.d2 <- claims$mgf.d2
    }, silent = TRUE)
    if (all(exists("mgf") && is.function(mgf), exists("mgf.d1") && 
        is.function(mgf.d1), exists("mgf.d2") && is.function(mgf.d2))) {
        KL <- function(x) {
            val <- .p * x/(x - x^2/.zeta + .q/.mu * (1 - mgf(x)))
            val[which(x == 0)] <- 1
            return(log(val))
        }
        KL.d1 <- function(x) {
            mgf.x <- mgf(x)
            mgf.d1.x <- mgf.d1(x)
            res <- (x^2 * .mu + .q * .zeta - .q * .zeta * mgf.x + 
                x * mgf.d1.x * .q * .zeta)/(x * .zeta * .mu - 
                x^2 * .mu + .q * .zeta - .q * .zeta * mgf.x)/x
            mynan <- which(is.infinite(res))
            res[mynan] <- sapply(x[mynan], numDeriv::grad, func = KL)
            return(unlist(res))
        }
        KL.d2 <- function(x) {
            mgf.x <- mgf(x)
            mgf.d1.x <- mgf.d1(x)
            mgf.d2.x <- mgf.d2(x)
            return(-(-2 * x * .zeta^2 * .mu * .q * mgf.x + 2 * 
                x^2 * .zeta^2 * .mu * mgf.d1.x * .q + 4 * x^2 * 
                .mu * .q * .zeta * mgf.x - 4 * x^3 * .mu * mgf.d1.x * 
                .q * .zeta - 2 * .q^2 * .zeta^2 * mgf.x + .q^2 * 
                .zeta^2 * mgf.x^2 - mgf.d2.x * .q * .zeta^2 * 
                x^3 * .mu + mgf.d2.x * .q * .zeta * x^4 * .mu + 
                x^2 * mgf.d2.x * .q^2 * .zeta^2 * mgf.x + 2 * 
                x * .zeta^2 * .mu * .q - 4 * x^2 * .mu * .q * 
                .zeta - x^2 * mgf.d1.x^2 * .q^2 * .zeta^2 - x^2 * 
                mgf.d2.x * .q^2 * .zeta^2 - x^4 * .mu^2 + .q^2 * 
                .zeta^2)/(-x * .zeta * .mu + x^2 * .mu - .q * 
                .zeta + .q * .zeta * mgf.x)^2/x^2)
        }
    }
    else {
        KL <- NULL
        KL.d1 <- NULL
        KL.d2 <- NULL
    }
    if (!(is.null(KL) | is.null(KL.d1) | is.null(KL.d2))) {
        vx <- function(x, vmin = -1e+64, vmax) {
            sapply(x, function(.x) {
                stats::uniroot(function(.y) {
                  KL.d1(.y) - .x
                }, interval = c(vmin, vmax))$root
            })
        }
        rv <- function(v) {
            return(sign(v) * sqrt(2 * (v * KL.d1(v) - KL(v))))
        }
        sv <- function(v) {
            return(v * sqrt(KL.d2(v)))
        }
        zv <- function(v) {
            rv.v <- rv(v)
            return(rv.v + log(sv(v)/rv.v)/rv.v)
        }
    }
    structure(list(premium = premium, freq = freq, variance = variance, 
        diffusion = (variance != 0), p = .p, q = .q, beta = .beta, 
        zeta = .zeta, KL = KL, KL.d1 = KL.d1, KL.d2 = KL.d2, 
        vx = vx, rv = rv, sv = sv, zv = zv, claims = claims), 
        class = c("riskproc", "list"))
  }
}
% Add one or more standard keywords, see file 'KEYWORDS' in the
% R documentation directory.
\keyword{ ~kwd1 }
\keyword{ ~kwd2 }% __ONLY ONE__ keyword per line
