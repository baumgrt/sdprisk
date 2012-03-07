sensitivity <- function(measure, riskproc, method = c('saddlepoint', 'hypoexp'), ...) {
    stopifnot(is.riskproc(eval(substitute(riskproc))))
    method <- match.arg(method)

    switch(method,
        `saddlepoint` = saddlepointSensitivity(measure, riskproc = riskproc, ...),
        `hypoexp`     = hypoexpSensitivity(measure, riskproc = riskproc, ...)
    )
}
