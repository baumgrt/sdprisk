rhypoexp <- function(n = 1L, rate = 1.0) {
    nlen <- length(n)
    if (nlen > 1L) {
        n <- nlen
    }
    rowSums(cbind(sapply(X   = rate,
                         FUN = stats::rexp,
                         n   = n)))
}
