boundsRuinprob <- function(riskproc, interval, maxreserve, type = c("richardson", "standard"), use.splines = FALSE){
    type <- match.arg(type)

    myp <- riskproc$p
    myq <- riskproc$q
    myzeta <- riskproc$zeta
    recordcdf <- riskproc$claims$cdf.tailarea

    reserve <- maxreserve + 2 * interval
    n <- reserve / interval + 1

    h1l <- diff(sapply(seq(0, reserve, interval), pexp, rate = myzeta))
    h2l <- diff(sapply(seq(0, reserve, interval), recordcdf))

    hl <- conv(h1l, h2l)[1:n]
    hu <- c(0, 0, hl[1:(n-2)])

#     .C(
#         'rplimits',
#         h1l = as.double(h1l),
#         hl = as.double(hl),
#         q = as.double(myq),
#         n = as.integer(n),
#         rp = double(n)
#     )$rp

    fl <- numeric(n)
    fu <- numeric(n)

    fl[1] <- h1l[1] * myp / (1 - myq * hl[1])
    fu[1] <- 0

    fac.l <- myq / (1 - myq * hl[1])
    sum.l <- h1l * myp / (1 - myq * hl[1])
    sum.u <- c(0, h1l[-n]) * myp

    for(i in 2:n){
        fl[i] <- sum.l[i] + fac.l * hl[i:2] %*% fl[1:(i-1)]
        fu[i] <- sum.u[i] +   myq * hu[i:2] %*% fu[1:(i-1)]
    }

    lowerbound <- c(1, 1 - cumsum(fl[-n]))
    upperbound <- 1 - cumsum(fu)

    x <- seq(0, reserve, interval)

    psi.lower <- stepfun(x, c(lowerbound, 0), right = TRUE)
    psi.upper <- stepfun(x, c(1, upperbound), right = FALSE)
    if(use.splines){
        psi <- splinefun(x = x, y = (lowerbound + upperbound) / 2)
    } else {
        psi <- function(x) (psi.lower(x) + psi.upper(x)) / 2
    }

    psi.x <- psi(x)

    diff1 <- -diff(psi.x) / (interval * myzeta * myp)

    if(type == 'richardson'){
        diff3 <- -diff(psi.x, lag = 3) / (3 * interval * myzeta * myp)
        diff1 <- rowSums(cbind(
            c(1, rep.int(9/8, n-3)) * diff1[-(n-1)],
            c(0, rep.int(-1/8, n-3)) * c(0, diff3)
        ))
    }

    x.1 <- c(0, x[1:(n-3)] + interval / 2)
    if(use.splines){
        psi.1 <- splinefun(x = x.1, y = c(1, diff1[1:(n-3)]))
    } else {
        psi.1 <- approxfun(x = x.1, y = c(1, diff1[1:(n-3)]), method = 'linear', rule = 2)
    }

    return(
        structure(
            list(
                psi = psi,
                psi.1 = psi.1,
                psi.lower = psi.lower,
                psi.upper = psi.upper
            ),
            interval = interval,
            reserve  = reserve
        )
    )
}
