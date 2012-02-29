is.hypoexp <- function(claims){
    stopifnot(inherits(claims, 'claiminfo'))
    return('hypoexp' %in% names(claims))
}
