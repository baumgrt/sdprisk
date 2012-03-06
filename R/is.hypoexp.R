is.hypoexp <- function(x) {
    if (is.riskproc(x)) {
        Recall(get('claims', x))
    } else {
        stopifnot(is.claiminfo(x))
        return('hypoexp' %in% names(x))
    }
}
