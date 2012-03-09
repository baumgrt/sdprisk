tvaru <- function(process, method = c('saddlepoint', 'hypoexp'), ...) {
    stopifnot(is.riskproc(process))
    method <- match.arg(method)

    switch(method,
        `saddlepoint` = saddlepointTvaru(process, ...),
        `hypoexp`     = hypoexpTvaru(process, ...)
    )
}
