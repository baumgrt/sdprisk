#------------------------------------------------------------------------------+
# FILE: fftRuinprob.R                                                          |
# DATE: 2012-02-25, 16:35:55                                                   |
#------------------------------------------------------------------------------;

fftRuinprob <- function(riskproc, interval, maxreserve){

    myq <- riskproc$q
    myp <- riskproc$p
    recordcdf <- riskproc$claims$cdf.tailarea

    n <- nextn(maxreserve / interval + 2)
    umax <- n * interval

    a <- diff(sapply(seq(0, umax, length = n + 1), pexp, rate = riskproc$zeta))
    b <- diff(sapply(seq(0, umax, length = n + 1), recordcdf))

    a.fft <- fft(a)

    w <- Re(fft(myp * a.fft / (1 - myq * a.fft * fft(b)), inverse = TRUE) / n)

    return(
        structure(
            data.frame(
                x = seq(0, by = interval, length = n),
                psi = rev(cumsum(rev(w))),
                psi.osc = w / (riskproc$zeta * myp * interval)
            ),
            interval = interval,
            reserve = umax
        )
    )
}
