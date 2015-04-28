#' p-quantile from the hypo-exponential distribution
#' 
#' The p-quantile from the hypo-exponential distribution is computed implicitly by
#' computing the root of H(x) = F(x) - p, where F is the distribution function of the
#' hypo-exponential distribution
#' 
#' @param p vector of probabilities
#' @param rate vector of (unique) rates 
#' @param interval search interval in which \code{uniroot} searches for the quantile
#' @return p-quantile from the hypo-exponential distribution
#' @author Sebastian Szugat \email{szugat@@statistik.tu-dortmund.de}

qhypoexp <- Vectorize(function(p, rate, interval = c(0.0, 1.0e+10)) {
    stopifnot(all(p >= 0.0), all(p <= 1.0), all(is.finite(rate)))

    H <- function(x, p) {
        phypoexp(q = x, rate = rate) - p
    }

    uniroot(f         = H,
            interval  = interval,
            p         = p,
            extendInt = 'upX',
            tol       = .Machine$double.eps^0.5)$root

}, vectorize.args = 'p')
