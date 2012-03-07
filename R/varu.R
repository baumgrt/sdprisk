varu <- function(riskproc, method = c('saddlepoint', 'hypoexp'), ...) {
    stopifnot(is.riskproc(eval(substitute(riskproc))))
    method <- match.arg(method)

    switch(method,
        `saddlepoint` = saddlepointVaru(riskproc = riskproc, ...),
        `hypoexp`     = hypoexpVaru(riskproc = riskproc, ...)
    )
}
