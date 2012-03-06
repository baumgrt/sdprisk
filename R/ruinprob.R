ruinprob <- function(riskproc, method = c('saddlepoint', 'fft', 'bounds', 'hypoexp'), ...) {
    stopifnot(is.riskproc(eval(substitute(riskproc))))
    method <- match.arg(method)

    switch(method,
        `saddlepoint` = saddlepointRuinprob(riskproc = riskproc, ...),
        `fft`         = fftRuinprob(riskproc = riskproc, ...),
        `bounds`      = boundsRuinprob(riskproc = riskproc, ...),
        `hypoexp`     = hypoexpRuinprob(riskproc = riskproc, ...)
    )
}
