tvaru <- function(riskproc, method = c('saddlepoint', 'hypoexp'), ...) {
    stopifnot(is.riskproc(eval(substitute(riskproc))))
    method <- match.arg(method)

    switch(method,
        `saddlepoint` = saddlepointTvaru(riskproc = riskproc, ...),
        `hypoexp`     = hypoexpTvaru(riskproc = riskproc, ...)
    )
}
