ruinprob <- function(process, method = c('saddlepoint', 'fft', 'bounds', 'hypoexp', 'lundberg'), ...) {
    stopifnot(is.riskproc(process))
    method <- match.arg(method)

    switch(method,
        `saddlepoint` = saddlepointRuinprob(process = process, ...),
        `fft`         = fftRuinprob(process = process, ...),
        `bounds`      = boundsRuinprob(process = process, ...),
        `hypoexp`     = hypoexpRuinprob(process = process),
        `lundberg`    = lundbergRuinprob(process = process, ...)
    )
}
