is.hypoexp <- function(x){
    if(inherits(x, 'riskproc')){
        Recall(get('claims', x))
    } else {
        stopifnot(inherits(x, 'claiminfo'))
        return('hypoexp' %in% names(x))
    }
}
