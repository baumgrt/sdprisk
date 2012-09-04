is.hypoexp <- function(x) {
    UseMethod('is.hypoexp')
}

is.hypoexp.default <- function(x) {
    'hypoexp' %in% names(as.list(x))
}

is.hypoexp.claiminfo <- function(x) {
    'hypoexp' %in% names(x)
}

is.hypoexp.riskproc <- function(x) {
    is.hypoexp(get('claims', x))
}
