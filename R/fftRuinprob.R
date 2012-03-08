fftRuinprob <- function(process, interval, maxreserve, use.splines = FALSE) {
    myp <- get('p', process)
    myq <- get('q', process)
    myzeta <- get('zeta', process)
    myclaims <- get('claims', process)

    n <- nextn(maxreserve / interval + 1)
    xi <- n * interval

    myseq <- seq(0, by = interval, length.out = n + 1)

    a <- diff(pexp(q = myseq, rate = myzeta))
    b <- diff(sapply(myseq, myclaims$cdf.tailarea))

    a.fft <- fft(a)
    w <- Re(fft(myp * a.fft / (1 - myq * a.fft * fft(b)), inverse = TRUE) / n)

    myseq <- myseq[1:n]

    if (use.splines) {
        psi   <- splinefun(myseq, rev(cumsum(rev(w))))
        psi.1 <- splinefun(myseq, w / (myzeta * myp * interval))
    } else {
        psi   <- approxfun(myseq, rev(cumsum(rev(w))), method = 'linear', rule = 2)
        psi.1 <- approxfun(myseq, w / (myzeta * myp * interval), method = 'linear', rule = 2)
    }

    return(
        structure(
            list(psi = psi, psi.1 = psi.1, psi.2 = function(x) { psi(x) - psi.1(x) }),
            compmethod  = 'fft',
            riskproc    = process,
            parameters  = list(interval = interval, maxreserve = maxreserve),
            diagnostics = list(reserve = xi, w = w, n = n)
        )
    )
}
