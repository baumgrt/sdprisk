rhypoexp <- function(n = 1, rate = 1) {
    rowSums(cbind(sapply(rate, stats::rexp, n = n)))
}
