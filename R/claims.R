claims <- function(...){
    arglist <- list(...)
    if("hypoexp" %in% names(arglist) && is.numeric(arglist$hypoexp$rates)){
        arglist$mgf          <- function(x) mgfhypoexp(x, rate = arglist$hypoexp$rates, difforder = 0)
        arglist$mgf.d1       <- function(x) mgfhypoexp(x, rate = arglist$hypoexp$rates, difforder = 1)
        arglist$mgf.d2       <- function(x) mgfhypoexp(x, rate = arglist$hypoexp$rates, difforder = 2)
        arglist$mu           <- sum(1 / arglist$hypoexp$rates)
        arglist$cdf          <- function(x) phypoexp(x, rate = arglist$hypoexp$rates)
        arglist$cdf.tailarea <- function(x) phypoexp(x, rate = arglist$hypoexp$rates, tailarea = TRUE)
        arglist$hypoexp$coef <- ratetoalpha(arglist$hypoexp$rates)
    }
    structure(
        arglist,
        class   = c('claiminfo', 'list')
    )
}
