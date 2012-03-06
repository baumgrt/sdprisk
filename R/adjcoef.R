adjcoef <- function(riskproc) {
    if (is.hypoexp(riskproc)) {
        r <- attr(ruinprob(riskproc, method = 'hypoexp'), 'r')
        return(min(Re(r[which(Im(r) == 0 & Re(r) > 0)])))
    } else {
        NULL
    }
}
