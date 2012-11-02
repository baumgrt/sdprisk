adjcoef <- function(process) {
    stopifnot(is.riskproc(process))
    tryCatch(expr  = get('adjcoef', process),
             error = function(.err) NA_real_)
}
