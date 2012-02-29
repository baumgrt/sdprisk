#------------------------------------------------------------------------------+
# FILE: boundsRuinprob.R                                                       |
# DATE: 2012-02-25, 16:36:11                                                   |
#------------------------------------------------------------------------------;

require(conv)

boundsRuinprob <- function(riskproc, interval, maxreserve){

    myp <- riskproc$p
    myq <- riskproc$q
    recordcdf <- riskproc$claims$cdf.tailarea

    reserve <- maxreserve + 2 * interval
    n <- reserve / interval + 1

    h1l <- diff(sapply(seq(0, reserve, interval), pexp, rate = riskproc$zeta))
    h2l <- diff(sapply(seq(0, reserve, interval), recordcdf))

    h1u <- c(0, h1l[-n])
    h2u <- c(0, h2l[-n])

    hl <- conv(h1l, h2l)[1:n]
    hu <- c(0, 0, hl[1:(n-2)])

    fl <- numeric(n)
    fu <- numeric(n)

    fl[1] <- h1l[1] * myp / (1 - myq * h1l[1] * h2l[1])
    fu[1] <- 0

    fac.l <- myq / (1 - myq * h1l[1] * h2l[1])
    sum.l <- h1l * myp / (1 - myq * h1l[1] * h2l[1])
    sum.u <- h1u * myp

    for(i in 2:n){
        fl[i] <- sum.l[i] + fac.l * hl[i:2] %*% fl[1:(i-1)]
        fu[i] <- sum.u[i] + myq * hu[i:2] %*% fu[1:(i-1)]
    }

    lowerbound <- 1 - c(0, cumsum(fl[-n]))
    upperbound <- 1 - c(cumsum(fu))

    return(
        structure(
            data.frame(
                x     = seq(0, reserve, interval),
                lower = lowerbound,
                upper = upperbound
            ),
            interval = interval,
            reserve  = reserve
        )
    )
}

ruinprob.dg.pert.mean <- function(object){
    stopifnot(is(object, "ruinprob.approx.bounds"))
    object <- head(object, -2)
    return(
        data.frame(
            u = object[, 1],
            mean = rowMeans(object[, 2:3])
        )
    )
}

ruinprob.dg.pert.osc <- function(object, type = c("standard", "richardson")){
    stopifnot(is(object, "ruinprob.approx.bounds"))
    type <- match.arg(type)

    n <- nrow(myruin.approx)
    p <- attributes(object)$p
    zeta <- attributes(object)$zeta
    interval <- attributes(object)$interval

    mid <- data.frame(
        u = object[2:n, 1] - interval / 2,
        prob = rowMeans(cbind(object[2:n, 2], object[1:(n-1), 3]))
    )

    diff1 <- apply(mid, 2, diff, lag = 1)
    diff1 <- transform(diff1, deriv = -prob / u)$deriv
    diff1 <- diff1 / (zeta * myp)
    diff1 <- c(1, diff1[1:(n-3)])

    if(type == "richardson"){
        diff3 <- apply(mid, 2, diff, lag = 3)
        diff3 <- transform(diff3, deriv = -prob / u)$deriv
        diff3 <- diff3 / (zeta * p)
        diff3 <- c(0, 0, diff3)
        weights <- cbind(
            diff1 = c(1, 1, rep(9/8, n-4)),
            diff3 = c(0, 0, rep(-1/8, n-4))
        )
        diff1 <- cbind(diff1, diff3)
        diff1 <- rowSums(diff1 * weights)
    }

    return(
        data.frame(
            u = myruin.approx[1:(n-2), 1],
            psi = diff1
        )
    )
}
