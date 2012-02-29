convpow <- function(x, power){
    nx <- length(x)
    nmax <- power * (nx - 1) + 1
    n <- nextn(nmax)
    x <- c(x, rep.int(0, n - nx))
    cv <- Re(fft(fft(x)^power, inverse = TRUE)) / n
    return(cv[1:nmax])
}

