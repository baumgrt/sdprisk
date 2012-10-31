mean.claiminfo <- function(x, ...) {
    tryCatch(expr  = get('mu', x),
             error = function(.err) NA_real_)
}
