conv <- function(...){
    x <- list(...)
    if(is.list(x)[[1]] && length(x) == 1){
        x <- x[[1]]
    }
    if(!all(sapply(x, is.numeric))){
        stop("Only numeric variables or a single list containing numeric variables are allowed as arguments.")
    }
    narg <- length(x)
    nmax <- sum(sapply(x, length)) - narg + 1
    n <- nextn(nmax)
    x <- sapply(x, function(entry){c(entry, rep.int(0, n - length(entry)))})
    cv <- Re(fft(apply(mvfft(x), 1, prod), inverse = TRUE)) / n
    return(cv[1:nmax])
}
