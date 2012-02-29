#------------------------------------------------------------------------------+
# FILE: ruinprob.R                                                             |
# DATE: 2012-02-24, 16:20:34                                                   |
#------------------------------------------------------------------------------;

ruinprob <- function(riskproc, method = c('saddlepoint', 'fft', 'bounds', 'hypoexp'), ...){
    stopifnot(is(riskproc, 'riskproc'), exists(riskproc$claims$mu))
    method <- match.arg(method)

    switch(method,
        saddlepoint = rp.saddlepoint(riskproc, ...),
        fft = rp.fft(riskproc, ...),
        bounds = rp.bounds(riskproc, ...),
        hypoexp = rp.hypoexp(riskproc, ...)
    )
}
