dhypoexp <- function(x, rate, log = FALSE){
    res <- drop(
        outer(
            X = x,
            Y = rate,
            FUN = stats::dexp
        ) %*% ratetoalpha(rate)
    )
    if(log){
        return(log(res))
    } else {
        return(res)
    }
}
