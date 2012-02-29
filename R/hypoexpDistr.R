#------------------------------------------------------------------------------+
# FILE: hypoexpDistr.R                                                         |
# DATE: 2012-02-20, 13:31:09                                                   |
#------------------------------------------------------------------------------;

ratetoalpha <- function(rate){
    sapply(
        X = 1:length(rate),
        FUN = function(i){
            prod(
                rate[-i] / (rate[-i] - rate[i])
            )
        }
    )
}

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

phypoexp <- function(q, rate, lower.tail = TRUE, log.p = FALSE, tailarea = FALSE){
    mycoef <- ratetoalpha(rate)
    if(tailarea){
        mycoef <- mycoef / (rate * sum(1 / rate))
    }
    res <- drop(
        outer(
            X = q,
            Y = rate,
            FUN = stats::pexp,
            lower.tail = lower.tail,
            log.p = FALSE
        ) %*% mycoef
    )
    if(log.p){
        return(log(res))
    } else {
        return(res)
    }
}

rhypoexp <- function(n = 1, rate = 1){
    rowSums(cbind(sapply(rate, stats::rexp, n = n)))
}

mgfhypoexp <- function(x, rate, difforder = 0){
    foo <- 1 / outer(rate, x, '-')
    prod(rate) * apply(foo, 2, prod) * switch(difforder + 1,
        1,
        colSums(foo),
        colSums(foo)^2 + colSums(foo^2)
    )
}
