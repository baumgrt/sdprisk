dhypoexp <- function(x, rate, log = FALSE){
    res <- drop(outer(x, rate, stats::dexp) %*% ratetoalpha(rate))
    if (log) {
        return(log(res))
    } else {
        return(res)
    }
}
