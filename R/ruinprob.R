ruinprob <- function(riskproc, method = c('saddlepoint', 'fft', 'bounds', 'hypoexp'), ...){
    stopifnot(is(riskproc, 'riskproc'))
    method <- match.arg(method)

    switch(method,
        saddlepoint = saddlepointRuinprob(riskproc, ...),
        fft = fftRuinprob(riskproc, ...),
        bounds = boundsRuinprob(riskproc, ...),
        hypoexp = hypoexpRuinprob(riskproc, ...)
    )
}
