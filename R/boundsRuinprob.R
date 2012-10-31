boundsRuinprob <- function(process, interval, maxreserve, richardson = TRUE, use.splines = FALSE) {
    stopifnot(is.riskproc(process),
              is.numeric(interval),
              is.numeric(maxreserve),
              is.logical(richardson),
              is.logical(use.splines))

    .p      <- get('p',      process)
    .q      <- get('q',      process)
    .zeta   <- get('zeta',   process)
    .claims <- get('claims', process)

    .n      <- floor(maxreserve / interval) + 3L

    try({
            .mytailarea <- get('cdf.tailarea', .claims)  
        },
        silent = TRUE)

    if (exists('.mytailarea')) {
        h2l <- diff(sapply(X   = seq.int(from       = 0.0,
                                         by         = interval,
                                         length.out = .n + 1L),
                           FUN = .mytailarea))
    } else {
        warning('Integrated tail area distribution function not supplied.\n',
                'Trying to use a rough approximation based on the CDF.\n',
                immediate. = TRUE,
                call.      = FALSE)

        .mu <- mean(.claims)

        try({
                mycdf <- get('cdf', .claims)
            },
            silent = TRUE)

        if (is.finite(.mu) & exists('mycdf')) {
            h2l <- sapply(X   = seq.int(from       = interval,
                                        by         = interval,
                                        length.out = .n),
                          FUN = function(.y) {
                              1.0 - mycdf(.y)
                          }) * interval / .mu
        } else {
            stop('Claim CDF or mean claim size not available. Please refer to the help.',
                 call. = FALSE)
        }
    }

    if (is.finite(.zeta)) {
        h1l <- diff(pexp(q    = seq.int(from       = 0.0,
                                        by         = interval,
                                        length.out = .n + 1L),
                         rate = .zeta))
    } else {
        h1l <- c(1.0, rep.int(0.0, .n))
    }

    rp <- .C('rpbounds',
             h1l        = as.double(h1l),
             h1u        = as.double(c(0.0, h1l)),
             h2l        = as.double(h2l),
             h2u        = as.double(c(0.0, h2l)),
             q          = as.double(.q),
             n          = as.integer(.n),
             fl         = double(.n),
             fu         = double(.n),
             lowerbound = double(.n),
             upperbound = double(.n))

    .x <- seq.int(from       = 0.0,
                  by         = interval,
                  along.with = rp$lowerbound)

    psi.lower <- stepfun(x     = .x,
                         y     = c(rp$lowerbound, 0.0),
                         right = TRUE)

    psi.upper <- stepfun(x     = .x,
                         y     = c(1.0, rp$upperbound),
                         right = FALSE)

    if (use.splines) {
        psi <- splinefun(x = .x,
                         y = 0.5 * (rp$lowerbound + rp$upperbound))
    } else {
        psi <- approxfun(x      = .x,
                         y      = 0.5 * (rp$lowerbound + rp$upperbound),
                         method = 'linear',
                         rule   = 2L)
    }

    psi.x <- 0.5 * (rp$lowerbound + rp$upperbound)
    diff1 <- -diff(psi.x) / (interval * .zeta * .p)

    if (richardson) {
        diff3 <- -diff(psi.x, lag = 3L) / (3.0 * interval * .zeta * .p)
        diff1 <- rowSums(cbind(
            c(1.0, rep.int( 1.125, .n - 3L)) * diff1[1L - .n],  #  9 / 8
            c(0.0, rep.int(-0.125, .n - 3L)) * c(0.0, diff3)    # -1 / 8
        ))
    }

    .x.1 <- c(0.0, .x[1L:(.n - 3L)] + 0.5 * interval)

    if (use.splines) {
        psi.1 <- splinefun(x = .x.1,
                           y = c(1.0, diff1[1L:(.n - 3L)]))
    } else {
        psi.1 <- approxfun(x      = .x.1,
                           y      = c(1.0, diff1[1L:(.n - 3L)]),
                           method = 'linear',
                           rule   = 2L)
    }

    return(structure(list(psi       = psi,
                          psi.1     = psi.1,
                          psi.2     = function(x) { psi(x) - psi.1(x) },
                          psi.lower = psi.lower,
                          psi.upper = psi.upper),
                     compmethod  = 'bounds',
                     riskproc    = process,
                     parameters  = list(interval   = interval,
                                        maxreserve = maxreserve),
                     diagnostics = list(rp = rp)))
}
