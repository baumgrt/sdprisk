fftRuinprob <- function(process, interval, maxreserve, use.splines = FALSE) {
    stopifnot(is.numeric(interval), is.numeric(maxreserve), is.logical(use.splines))

    .p <- get('p', process)
    .q <- get('q', process)
    .zeta <- get('zeta', process)
    .claims <- get('claims', process)

    .n <- nextn(maxreserve / interval + 1)

    .x <- seq(0, by = interval, length.out = .n + 1)

    a <- diff(pexp(q = .x, rate = .zeta))
    b <- diff(sapply(.x, .claims$cdf.tailarea))

    a.fft <- fft(a)
    w <- Re(fft(.p * a.fft / (1 - .q * a.fft * fft(b)), inverse = TRUE) / .n)

    .x <- .x[1:.n]

    if (use.splines) {
        psi   <- splinefun(.x, rev(cumsum(rev(w))))
        psi.1 <- splinefun(.x, w / (.zeta * .p * interval))
    } else {
        psi   <- approxfun(.x, rev(cumsum(rev(w))), method = 'linear', rule = 2)
        psi.1 <- approxfun(.x, w / (.zeta * .p * interval), method = 'linear', rule = 2)
    }

    return(
        structure(
            list(psi = psi, psi.1 = psi.1, psi.2 = function(x) { psi(x) - psi.1(x) }),
            compmethod  = 'fft',
            riskproc    = process,
            parameters  = list(interval    = interval,
                               maxreserve  = maxreserve,
                               use.splines = use.splines),
            diagnostics = list(reserve = .n * interval, w = w, n = .n)
        )
    )
}
