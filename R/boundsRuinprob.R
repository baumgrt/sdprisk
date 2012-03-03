boundsRuinprob <- function(riskproc, interval, maxreserve, type = c("richardson", "standard"), use.splines = FALSE){
    type <- match.arg(type)

#     myp <- riskproc$p
#     myq <- riskproc$q
#     myzeta <- riskproc$zeta
    myp <- get('p', eval(substitute(riskproc)))
    myq <- get('q', eval(substitute(riskproc)))
    myzeta <- get('zeta', eval(substitute(riskproc)))
    myclaims <- get('claims', eval(substitute(riskproc)))

    reserve <- maxreserve + 2 * interval
    n <- reserve / interval + 1

    h1l <- diff(sapply(seq(0, by = interval, length.out = n + 1), pexp, rate = myzeta))
    h2l <- diff(sapply(seq(0, by = interval, length.out = n + 1), myclaims$cdf.tailarea))

#     hl <- conv(h1l, h2l)[1:n]
#     hu <- c(0, 0, hl[1:(n-2)])

rp <- .C(
    'rplimits',
    h1l = as.double(h1l),
    h1u = as.double(c(0, h1l)),
    h2l = as.double(h2l),
    h2u = as.double(c(0, h2l)),
    q = as.double(myq),
    n = as.integer(n),
    fl = double(n),
    fu = double(n),
    lowerbound = double(n),
    upperbound = double(n)
)

#     fl <- numeric(n)
#     fu <- numeric(n)

#     fl[1] <- h1l[1] * myp / (1 - myq * hl[1])
#     fu[1] <- 0

#     fac.l <- myq / (1 - myq * hl[1])
#     sum.l <- h1l * myp / (1 - myq * hl[1])
#     sum.u <- c(0, h1l[-n]) * myp

#     for(i in 2:n){
#         fl[i] <- sum.l[i] + fac.l * hl[i:2] %*% fl[1:(i-1)]
#         fu[i] <- sum.u[i] +   myq * hu[i:2] %*% fu[1:(i-1)]
#     }
# 
#     fl <- c(0, fl[-n])
#     lowerbound <- 1 - cumsum(fl)
#     upperbound <- 1 - cumsum(fu)

    lowerbound <- rp$lowerbound
    upperbound <- rp$upperbound

    x <- seq(0, reserve, interval)

    psi.lower <- stepfun(x, c(lowerbound, 0), right = TRUE)
    psi.upper <- stepfun(x, c(1, upperbound), right = FALSE)
    if(use.splines){
        psi <- splinefun(x = x, y = (lowerbound + upperbound) / 2)
    } else {
#         psi <- function(x) (psi.lower(x) + psi.upper(x)) / 2
        psi <- approxfun(x = x, y = (lowerbound + upperbound) / 2, method = 'linear', rule = 2)
    }

#     psi.x <- psi(x)
    psi.x <- (lowerbound + upperbound) / 2

    diff1 <- -diff(psi.x) / (interval * myzeta * myp)

    if(type == 'richardson'){
        diff3 <- -diff(psi.x, lag = 3) / (3 * interval * myzeta * myp)
        diff1 <- rowSums(cbind(
            c(1, rep.int(9/8, n-3)) * diff1[-(n-1)],
            c(0, rep.int(-1/8, n-3)) * c(0, diff3)
        ))
    }

#     diff.alt <- c(rp$fu[1:(n-2)] + c(0, rp$fl[1:(n-3)])) / (2 * interval * myzeta * myp)

    x.1 <- c(0, x[1:(n-3)] + interval / 2)
    if(use.splines){
        psi.1 <- splinefun(x = x.1, y = c(1, diff1[1:(n-3)]))
#         psi.1.alt <- splinefun(x = x.1, y = diff.alt)
    } else {
        psi.1 <- approxfun(x = x.1, y = c(1, diff1[1:(n-3)]), method = 'linear', rule = 2)
#         psi.1.alt <- approxfun(x = x.1, y = diff.alt, method = 'linear', rule = 1:2)
    }

    return(
        structure(
            list(
                 psi = psi, psi.1 = psi.1, psi.2 = function(x){psi(x) - psi.1(x)},
                 psi.lower = psi.lower, psi.upper = psi.upper
            ),
            compmethod  = 'bounds',
            riskproc    = eval(substitute(riskproc)),
            parameters  = list(interval = interval, maxreserve = maxreserve),
            diagnostics = list(rp = rp)
        )
    )
}
